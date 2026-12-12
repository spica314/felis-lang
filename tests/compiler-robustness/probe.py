#!/usr/bin/env python3
"""Deterministic, bounded source compiler regression; no third-party modules."""
import argparse
import dataclasses
import hashlib
from fractions import Fraction
import json
from math import isqrt
import os
from pathlib import Path
import selectors
import shutil
import signal
import subprocess
import tempfile
import time

SEED = 0x5EEDC0DE
MAX_CHILDREN = 2496
MASK = (1 << 32) - 1
OPS = ('add', 'sub', 'mul', 'xor', 'div', 'mod', 'shl', 'shr')
CMPS = ('eq', 'lt', 'lte', 'gt', 'gte')
BUILTINS = ('IO', 'StandardDescriptor', 'i32', 'bool', 'true', 'false',
            'bool_and', 'bool_or', 'bool_not') + tuple('i32_' + x for x in OPS + CMPS)
PRELUDE = ''.join(f'#bind_builtin "{name}" #as {name};\n' for name in BUILTINS)
# Observe all 32 bits, rather than just the process exit code's low byte. The
# serializer uses signed comparison and wrapping multiply, not xor/div/shifts.
OUTPUT = '''
#fn output : (value : i32) -> () #with IO {
    #let stdout : StandardDescriptor <- IO::stdout;
    #loop (left : i32 = 32i32) (value : i32 = value) {
        #if i32_eq left 0i32 { #break; };
        #if i32_lt value 0i32 {
            #let _ : i32 <- IO::sys_write stdout "1" 1i32; ()
        } #else {
            #let _ : i32 <- IO::sys_write stdout "0" 1i32; ()
        };
        #continue (i32_sub left 1i32) (i32_mul value 2i32);
    };
    ()
}
'''


# Separate full-width serializer: its i32 counter/IO lengths stay i32, while
# comparison/multiplication observe the i64 word without narrowing through i32.
WIDE_OUTPUT = OUTPUT.replace('(value : i32)', '(value : i64)').replace(
    '(value : i32 = value)', '(value : i64 = value)').replace(
    'i32_lt value 0i32', 'i64_lt value 0i64').replace(
    'i32_mul value 2i32', 'i64_mul value 2i64').replace('left : i32 = 32i32', 'left : i32 = 64i32')
WIDE_BUILTINS = ('i64', 'u8') + tuple('i64_' + op for op in OPS + CMPS) + (
    'i32_from_i64', 'i32_from_u8', 'i64_from_i32', 'i64_from_u8',
    'u8_from_i32', 'u8_from_i64')
WIDE_PRELUDE = PRELUDE + ''.join(f'#bind_builtin "{name}" #as {name};\n' for name in WIDE_BUILTINS)


def signed_word(value, bits):
    value &= (1 << bits) - 1
    return value if value < (1 << (bits - 1)) else value - (1 << bits)


def i32(value):
    return signed_word(value, 32)


# Small expression tree interpreter. It never calls the compiler or its IR.
# Each arithmetic step retains the chosen 32/64-bit width. Division truncates toward zero;
# remainder has the dividend's sign. Zero and MIN/-1 divisors are excluded.
# i32 shifts use 0..31 only; i64 masks counts with 63. Both shift right logically.
def evaluate(expr, env, bits=32):
    op, *args = expr
    if op == 'lit':
        return args[0]
    if op == 'var':
        return env[args[0]]
    if op == 'let':
        name, value, body = args
        local = dict(env)
        local[name] = evaluate(value, env, bits)
        return evaluate(body, local, bits)
    if op == 'if':
        return evaluate(args[1] if evaluate(args[0], env, bits) else args[2], env, bits)
    if op in CONVERSIONS:
        assert bits == 64
        value = evaluate(args[0], env, bits)
        # Each intermediate narrowing is observable before widening back to
        # i64. All six directed pairs among i32/i64/u8 occur in these paths.
        for target in CONVERSIONS[op]:
            value = value & 255 if target == 'u8' else signed_word(value, int(target[1:]))
        return value
    values = [evaluate(arg, env, bits) for arg in args]
    if op == 'not':
        return not values[0]
    a, b = values
    if op == 'and':
        return a and b
    if op == 'or':
        return a or b
    if op in CMPS:
        return {'eq': a == b, 'lt': a < b, 'lte': a <= b,
                'gt': a > b, 'gte': a >= b}[op]
    if op in ('div', 'mod'):
        assert b != 0 and not (a == -(1 << (bits - 1)) and b == -1)
        quotient = (abs(a) // abs(b)) * (-1 if (a < 0) != (b < 0) else 1)
        return quotient if op == 'div' else a - quotient * b
    if op in ('shl', 'shr'):
        if bits == 32:
            assert 0 <= b <= 31
        else:
            b &= 63
        return signed_word(a << b if op == 'shl' else (a & ((1 << bits) - 1)) >> b, bits)
    return signed_word({'add': lambda: a + b, 'sub': lambda: a - b,
                        'mul': lambda: a * b, 'xor': lambda: a ^ b}[op](), bits)


CONVERSIONS = {
    'via_i32': ('i32', 'i64'),
    'via_u8': ('u8', 'i64'),
    'via_i32_u8': ('i32', 'u8', 'i64'),
    'via_u8_i32': ('u8', 'i32', 'i64'),
}


def render(expr, bits=32):
    op, *args = expr
    if op == 'lit':
        if isinstance(args[0], bool):
            return 'true' if args[0] else 'false'
        return f'{args[0]}i{bits}'
    if op == 'var':
        return args[0]
    if op == 'let':
        name, value, body = args
        return f'({{ #let {name} = {render(value, bits)}; {render(body, bits)} }})'
    if op == 'if':
        condition, yes, no = (render(arg, bits) for arg in args)
        return f'(#if {condition} {{ {yes} }} #else {{ {no} }})'
    if op in CONVERSIONS:
        assert bits == 64
        value, origin = render(args[0], bits), 'i64'
        for target in CONVERSIONS[op]:
            value = f'({target}_from_{origin} {value})'
            origin = target
        return value
    name = 'bool_' + op if op in ('and', 'or', 'not') else f'i{bits}_' + op
    return '(' + name + ' ' + ' '.join(render(arg, bits) for arg in args) + ')'


class Rng:
    """Specified 32-bit LCG; corpus does not depend on Python random versions."""
    def __init__(self, seed):
        self.state = seed & MASK

    def next(self):
        self.state = (1664525 * self.state + 1013904223) & MASK
        return self.state

    def pick(self, values):
        return values[self.next() % len(values)]


LITERALS = (0, 1, -1, 2, -7, 255, 256, 65537, 2147483647, -2147483648)


def expression(rng, depth):
    if not depth:
        return rng.pick([('var', 'a'), ('var', 'b'), ('var', 'i'),
                         ('lit', rng.pick(LITERALS))])
    op = rng.pick(OPS + ('if',))
    lhs = expression(rng, depth - 1)
    if op == 'if':
        return (op, condition(rng, depth - 1), lhs, expression(rng, depth - 1))
    if op in ('div', 'mod'):
        rhs = ('lit', rng.pick((2, -3, 7, -11, 97)))
    elif op in ('shl', 'shr'):
        rhs = ('lit', rng.pick((0, 1, 7, 16, 31)))
    else:
        rhs = expression(rng, depth - 1)
    return (op, lhs, rhs)


def condition(rng, depth):
    if depth and rng.next() % 3 == 0:
        return (rng.pick(('and', 'or')), condition(rng, depth - 1),
                ('not', condition(rng, depth - 1)))
    return (rng.pick(CMPS), expression(rng, 0), expression(rng, 0))


@dataclasses.dataclass
class Program:
    a: int
    b: int
    iterations: int
    update_a: tuple
    update_b: tuple
    result: tuple
    bits: int = 32

    def expected(self):
        env = {'a': self.a, 'b': self.b, 'i': 0}
        for index in range(self.iterations):
            assert env['i'] == index
            # Parallel loop state updates evaluate in the old environment.
            a = evaluate(self.update_a, env, self.bits)
            b = evaluate(self.update_b, env, self.bits)
            env = {'a': a, 'b': b, 'i': index + 1}
        return evaluate(self.result, env, self.bits)

    def source(self):
        ty = f'i{self.bits}'
        output = OUTPUT if self.bits == 32 else WIDE_OUTPUT
        prelude = PRELUDE if self.bits == 32 else WIDE_PRELUDE
        return prelude + output + f'''
#fn compute : (a : {ty}) -> (b : {ty}) -> {ty} {{
    #loop (i : {ty} = 0{ty}) (a : {ty} = a) (b : {ty} = b) {{
        #if {ty}_eq i {self.iterations}{ty} {{ #break {render(self.result, self.bits)}; }};
        #continue ({ty}_add i 1{ty}) {render(self.update_a, self.bits)} {render(self.update_b, self.bits)};
    }}
}}
#entrypoint main;
#fn main : () #with IO {{
    #let _ : () <- output (compute {self.a}{ty} {self.b}{ty});
    ()
}}
'''


def programs(seed, count):
    rng = Rng(seed)
    # Fixed full-word observations also validate the serializer on edges.
    for value in LITERALS:
        yield Program(value, 0, 0, ('var', 'a'), ('var', 'b'), ('var', 'a'))
    # Force every arithmetic operation and comparison into executed source,
    # independently of the random distribution. Include high-bit-only changes.
    for op in OPS:
        rhs = 7 if op in ('div', 'mod') else 16 if op in ('shl', 'shr') else 65537
        yield Program(-2147483648, rhs, 1, (op, ('var', 'a'), ('var', 'b')),
                      ('var', 'a'), ('var', 'a'))
    for cmp in CMPS:
        for a, b in ((-7, 2), (2, 2), (7, 2)):
            yield Program(a, b, 1, ('if', (cmp, ('var', 'a'), ('var', 'b')),
                                        ('lit', 65537), ('lit', -7)),
                          ('var', 'b'), ('var', 'a'))
    for iterations in (3, 4):
        yield Program(17, 65537, iterations, ('var', 'b'), ('var', 'a'), ('var', 'a'))
    for op in ('and', 'or'):
        for a, b in ((7, 2), (2, 7), (2, 2)):
            boolean = (op, ('gt', ('var', 'a'), ('var', 'b')),
                       ('not', ('eq', ('var', 'a'), ('var', 'b'))))
            yield Program(a, b, 1, ('if', boolean, ('lit', 65537), ('lit', -2147483648)),
                          ('var', 'b'), ('var', 'a'))
    for index in range(count):
        # Iteration 0, both parity states, branch-valued expressions, live
        # function parameters, and simultaneous loop-edge copies are retained.
        yield Program(rng.pick(LITERALS), rng.pick(LITERALS), index % 9,
                      ('if', condition(rng, 1), expression(rng, 2), expression(rng, 2)),
                      ('var', 'a') if index % 4 == 0 else expression(rng, 2),
                      ('xor', ('var', 'a'), ('var', 'b')))


WIDE_LITERALS = (0, 1, -1, 2147483648, 4294967296, 4294967297,
                 281474976776193, -4294967297, 9223372036854775807,
                 -9223372036854775808)
WIDE_SHIFTS = (0, 31, 32, 63, 64, 128, -1)


def wide_expression(rng, depth):
    if not depth:
        return rng.pick([('var', 'a'), ('var', 'b'), ('var', 'i'),
                         ('lit', rng.pick(WIDE_LITERALS))])
    op = rng.pick(OPS + ('if',) + tuple(CONVERSIONS))
    lhs = wide_expression(rng, depth - 1)
    if op in CONVERSIONS:
        return (op, lhs)
    if op == 'if':
        return (op, (rng.pick(CMPS), ('var', 'a'), ('var', 'b')),
                lhs, wide_expression(rng, depth - 1))
    if op in ('div', 'mod'):
        rhs = ('lit', rng.pick((2, -3, 7, -11, 97)))
    elif op in ('shl', 'shr'):
        rhs = ('lit', rng.pick(WIDE_SHIFTS))
    else:
        rhs = wide_expression(rng, depth - 1)
    return (op, lhs, rhs)


def wide_programs(seed, count):
    a, b = ('var', 'a'), ('var', 'b')

    def program(x, y, result, trips=0, update_a=a, update_b=b):
        return Program(x, y, trips, update_a, update_b, result, bits=64)

    # High words and sign bits validate the 64-bit observation path itself.
    for value in WIDE_LITERALS:
        yield program(value, 0, a)
    for op, x, y in (
        ('add', 9223372036854775807, 1),
        ('sub', -9223372036854775808, 1),
        ('mul', 4294967297, 4294967297),
        ('xor', -1, 4294967295),
        ('div', -9223372036854775808, 2),
        ('mod', -281474976776193, 97),
        ('shl', 1, 32),
        ('shr', -1, 32),
    ):
        yield program(x, y, (op, a, b))
    # Unequal values with identical low32 words catch truncated comparisons.
    for cmp in CMPS:
        for x, y in ((-4294967296, 0), (4294967296, 4294967296),
                     (4294967296, 0)):
            yield program(x, y, ('if', (cmp, a, b), ('lit', 281474976776193),
                                ('lit', -4294967297)))
    for op in ('shl', 'shr'):
        for shift in WIDE_SHIFTS:
            yield program(-4294967297, shift, (op, a, b))
    for op in CONVERSIONS:
        for value in (-4294967297, 4294967551, 2147483648):
            yield program(value, 0, (op, a))
    # Intermediate narrowing has to precede the outer operation, rather than
    # being delayed until the final result or canceled with a later widening.
    yield program(4294967551, 3, ('div', ('via_u8', a), b))
    yield program(2147483648, 4294967296, ('add', ('via_i32', a), b))
    for op in ('div', 'mod'):
        for x, y in ((-281474976776193, 97), (281474976776193, -97)):
            yield program(x, y, (op, a, b))
    for trips in (3, 4):
        yield program(4294967297, -281474976776193, ('sub', a, b), trips, b, a)
    rng = Rng(seed ^ 0x57494445)
    for index in range(count):
        yield program(rng.pick(WIDE_LITERALS), rng.pick(WIDE_LITERALS),
                      ('xor', a, b), index % 5,
                      wide_expression(rng, 2), wide_expression(rng, 2))


# Unsigned/u8 expressions carry explicit conversion input types. This evaluator
# is independent of both source rendering and the compiler's numeric routines.
INTEGER_TYPES = ('i32', 'i64', 'u8', 'u32', 'u64')
UNSIGNED_TYPES = ('u32', 'u64', 'u8')


def type_bits(ty):
    return int(ty[1:])


def integer_word(value, ty):
    return signed_word(value, type_bits(ty)) if ty.startswith('i') else value & ((1 << type_bits(ty)) - 1)


def unsigned_evaluate(expr, env, ty):
    op, *args = expr
    if op == 'lit':
        return args[0]
    if op == 'var':
        return env[args[0]]
    if op == 'cast':
        origin, value = args
        return integer_word(unsigned_evaluate(value, env, origin), ty)
    if op == 'if':
        return unsigned_evaluate(args[1] if unsigned_evaluate(args[0], env, ty) else args[2], env, ty)
    a, b = (unsigned_evaluate(arg, env, ty) for arg in args)
    if op in CMPS:
        return {'eq': a == b, 'lt': a < b, 'lte': a <= b, 'gt': a > b, 'gte': a >= b}[op]
    if op in ('div', 'mod'):
        assert b != 0
        # Conversion subexpressions may use signed types. No exceptional signed
        # arithmetic is generated, but preserve truncation toward zero here.
        assert not (ty.startswith('i') and a == -(1 << (type_bits(ty) - 1)) and b == -1)
        q = abs(a) // abs(b) * (-1 if (a < 0) != (b < 0) else 1)
        return integer_word(q if op == 'div' else a - q * b, ty)
    if op in ('shl', 'shr'):
        assert ty in ('u32', 'u64')
        shift = b & (type_bits(ty) - 1)
        return integer_word(a << shift if op == 'shl' else a >> shift, ty)
    return integer_word({'add': lambda: a + b, 'sub': lambda: a - b,
                         'mul': lambda: a * b, 'xor': lambda: a ^ b}[op](), ty)


def unsigned_render(expr, ty):
    op, *args = expr
    if op == 'lit':
        return str(args[0]) + ty
    if op == 'var':
        return args[0]
    if op == 'cast':
        origin, value = args
        return f'({ty}_from_{origin} {unsigned_render(value, origin)})'
    if op == 'if':
        cond, yes, no = (unsigned_render(arg, ty) for arg in args)
        return f'(#if {cond} {{ {yes} }} #else {{ {no} }})'
    return f'({ty}_{op} ' + ' '.join(unsigned_render(arg, ty) for arg in args) + ')'


@dataclasses.dataclass
class UnsignedProgram:
    ty: str
    a: int
    b: int
    iterations: int
    update_a: tuple
    update_b: tuple
    result: tuple

    def expected(self):
        env = dict(a=self.a, b=self.b, i=0)
        for index in range(self.iterations):
            env = dict(a=unsigned_evaluate(self.update_a, env, self.ty),
                       b=unsigned_evaluate(self.update_b, env, self.ty), i=index + 1)
        return unsigned_evaluate(self.result, env, self.ty)

    def source(self):
        ty, bits = self.ty, type_bits(self.ty)
        names = set(BUILTINS) | set(INTEGER_TYPES)
        for kind in INTEGER_TYPES:
            ops = ('add', 'sub', 'mul', 'div', 'mod') + CMPS if kind == 'u8' else OPS + CMPS
            names.update(kind + '_' + op for op in ops)
        names.update(target + '_from_' + origin for target in INTEGER_TYPES
                     for origin in INTEGER_TYPES if target != origin)
        prelude = ''.join(f'#bind_builtin "{name}" #as {name};\n' for name in sorted(names))
        # Observe each word directly, without narrowing to a signed type or
        # embedding expected results. u8 has no xor/shift builtins; addition
        # doubles and wraps at every serialization step, for every width.
        output = OUTPUT.replace('(value : i32)', f'(value : {ty})').replace(
            '(value : i32 = value)', f'(value : {ty} = value)').replace(
            'i32_lt value 0i32', f'{ty}_gt value {(1 << (bits - 1)) - 1}{ty}').replace(
            'i32_mul value 2i32', f'{ty}_add value value').replace(
            'left : i32 = 32i32', f'left : i32 = {bits}i32')
        r = lambda expr: unsigned_render(expr, ty)
        return prelude + output + f'''
#fn compute : (a : {ty}) -> (b : {ty}) -> {ty} {{
    #loop (i : {ty} = 0{ty}) (a : {ty} = a) (b : {ty} = b) {{
        #if {ty}_eq i {self.iterations}{ty} {{ #break {r(self.result)}; }};
        #continue ({ty}_add i 1{ty}) {r(self.update_a)} {r(self.update_b)};
    }}
}}
#entrypoint main;
#fn main : () #with IO {{
    #let _ : () <- output (compute {self.a}{ty} {self.b}{ty}); ()
}}
'''


def unsigned_literals(ty):
    bits = type_bits(ty)
    return (0, 1, 2, (1 << (bits - 1)) - 1, 1 << (bits - 1), (1 << bits) - 1,
            129 if bits == 8 else (1 << (bits - 8)) + 1)


def unsigned_expression(rng, depth, ty):
    if not depth:
        return rng.pick([('var', 'a'), ('var', 'b'), ('var', 'i'),
                         ('lit', rng.pick(unsigned_literals(ty)))])
    ops = ('add', 'sub', 'mul', 'div', 'mod') if ty == 'u8' else OPS
    op = rng.pick(ops + ('if', 'cast'))
    lhs = unsigned_expression(rng, depth - 1, ty)
    if op == 'cast':
        narrow = 'u32' if ty == 'u64' else 'u8' if ty == 'u32' else 'i32'
        return ('cast', narrow, ('cast', ty, lhs))
    if op == 'if':
        return (op, (rng.pick(CMPS), ('var', 'a'), ('var', 'b')),
                lhs, unsigned_expression(rng, depth - 1, ty))
    if op in ('div', 'mod'):
        rhs = ('lit', rng.pick((2, 3, 7, 97)))
    elif op in ('shl', 'shr'):
        rhs = ('lit', rng.pick((0, 1, type_bits(ty) - 1, type_bits(ty), 128)))
    else:
        rhs = unsigned_expression(rng, depth - 1, ty)
    return (op, lhs, rhs)


def unsigned_programs(seed, count):
    a, b = ('var', 'a'), ('var', 'b')
    for ty in UNSIGNED_TYPES:
        bits = type_bits(ty)
        mask, high = (1 << bits) - 1, 1 << (bits - 1)
        def program(x, y, result, trips=0, ua=a, ub=b):
            return UnsignedProgram(ty, x, y, trips, ua, ub, result)
        for value in unsigned_literals(ty):
            yield program(value, 0, a)
        ops = ('add', 'sub', 'mul', 'div', 'mod') if ty == 'u8' else OPS
        for op in ops:
            x = 0 if op == 'sub' else mask
            y = 1 if op in ('add', 'sub') else 7 if op in ('div', 'mod') else 3
            yield program(x, y, (op, a, b))
        for cmp in CMPS:
            # Cross the sign bit, and for u64 hold low32 equal, so signed or
            # low32-only comparison cannot masquerade as unsigned comparison.
            low = 0 if ty == 'u64' else 1
            for x, y in ((low, high), (high, high), (high, low)):
                yield program(x, y, ('if', (cmp, a, b), ('lit', mask), ('lit', 1)))
        if ty != 'u8':
            for op in ('shl', 'shr'):
                for shift in (0, bits - 1, bits, bits + 1, mask):
                    yield program(high + 1, shift, (op, a, b))
        for trips in (0, 1, 3, 4):
            yield program(high + 1, mask, ('sub', a, b), trips, b, a)
        rng = Rng(seed ^ bits ^ (0x553800 if ty == 'u8' else 0x554e5347))
        for index in range(count):
            yield program(rng.pick(unsigned_literals(ty)), rng.pick(unsigned_literals(ty)),
                          ('sub', a, b), index % 5,
                          unsigned_expression(rng, 2, ty), unsigned_expression(rng, 2, ty))
    # All fourteen directed integer conversion pairs involving u32/u64.
    # Feed signed negative / unsigned sign-bit values and then observe all bits
    # of the destination, widening signed destinations to u64 after conversion.
    for origin in INTEGER_TYPES:
        for target in INTEGER_TYPES:
            if origin == target or not ({origin, target} & {'u32', 'u64'}):
                continue
            values = (-1, -(1 << (type_bits(origin) - 1))) if origin.startswith('i') else (
                (1 << type_bits(origin)) - 1, 1 << (type_bits(origin) - 1))
            for value in values:
                expr = ('cast', origin, ('lit', value))
                root = target
                if target.startswith('i'):
                    expr, root = ('cast', target, expr), 'u64'
                yield UnsignedProgram(root, 0, 0, 0, a, b, expr)
    # Narrow before the next arithmetic step, then re-widen: order matters.
    for ty, value, narrow in (('u64', 4294967551, 'u32'), ('u32', 511, 'u8')):
        yield UnsignedProgram(ty, value, 3, 1, a, b,
                              ('div', ('cast', narrow, ('cast', ty, a)), b))


@dataclasses.dataclass
class NestedProgram:
    """Two finite loops, tuple exits/branches and parallel scalar state edges."""
    a: int
    b: int
    outer_iterations: int
    inner_iterations: int
    update_a: tuple
    update_b: tuple
    early: tuple

    def expected(self):
        a, b = self.a, self.b
        for outer in range(self.outer_iterations):
            for index in range(self.inner_iterations):
                env = {'a': a, 'b': b, 'i': index, 'outer': outer}
                if index > 0 and evaluate(self.early, env):
                    a, b = b, a
                    break
                # Both operands use the pre-edge environment, including the
                # captured outer counter. No rendering/compiler code is used.
                a, b = evaluate(self.update_a, env), evaluate(self.update_b, env)
            if outer == 1:
                a, b = b, a
        return i32(a - b)

    def source(self):
        return PRELUDE + OUTPUT + f'''
#fn compute : (a : i32) -> (b : i32) -> i32 {{
    #loop (outer : i32 = 0i32) (a : i32 = a) (b : i32 = b) {{
        #if i32_eq outer {self.outer_iterations}i32 {{ #break (i32_sub a b); }};
        #let (next_a, next_b) = #loop (i : i32 = 0i32) (a : i32 = a) (b : i32 = b) {{
            #if i32_eq i {self.inner_iterations}i32 {{ #break (a, b); }};
            #if bool_and (i32_gt i 0i32) {render(self.early)} {{ #break (b, a); }};
            #continue (i32_add i 1i32) {render(self.update_a)} {render(self.update_b)};
        }};
        #let (a, b) = #if i32_eq outer 1i32 {{ (next_b, next_a) }} #else {{ (next_a, next_b) }};
        #continue (i32_add outer 1i32) a b;
    }}
}}
#entrypoint main;
#fn main : () #with IO {{
    #let _ : () <- output (compute {self.a}i32 {self.b}i32);
    ()
}}
'''


def nested_programs(seed, count):
    # Fixed zero/one/multiple trip counts do not depend on random coverage.
    for outer in (0, 1, 3):
        for inner in (0, 1, 4):
            yield NestedProgram(65537, -7, outer, inner,
                                ('add', ('var', 'b'), ('var', 'outer')),
                                ('xor', ('var', 'a'), ('var', 'i')),
                                ('lt', ('var', 'a'), ('var', 'b')))
    rng = Rng(seed ^ 0x53545255)
    for index in range(count):
        yield NestedProgram(rng.pick(LITERALS), rng.pick(LITERALS),
                            index % 5, (index // 5 + index) % 5,
                            ('xor', expression(rng, 2), ('var', 'outer')),
                            expression(rng, 2), condition(rng, 1))


# The binary32 oracle uses integer ratios, never host floating-point arithmetic.
# The normal corpus retains its normal/zero arithmetic domain. The gradual and
# exceptional corpora enable separate parts of the CPU startup profile.
FLOAT_OPS = ('add', 'sub', 'mul', 'div')
F32_SIGN = 0x80000000
F32_INFINITY = 0x7f800000
F32_QUIET_NAN = 0x7fc00000
FLOAT_BITS = (0, 0x80000000, 0x3f800000, 0xbf800000, 0x3f000000,
              0x3fc00000, 0x3f800001, 0x4b800000, 0x4b800001,
              0x33800000, 0x40400000, 0xc0200000)


def float_ratio(word):
    sign, exponent, fraction = word >> 31, (word >> 23) & 255, word & 0x7fffff
    assert exponent != 255, 'nonfinite float outside oracle scope'
    significand = fraction if exponent == 0 else (1 << 23) + fraction
    power = -149 if exponent == 0 else exponent - 150
    value = Fraction(significand << power) if power >= 0 else Fraction(significand, 1 << -power)
    return -value if sign else value


def ratio_exponent(value):
    """Return floor(log2(value)) for a strictly positive exact ratio."""
    n, d = value.numerator, value.denominator
    exponent = n.bit_length() - d.bit_length()
    if value < (Fraction(1 << exponent) if exponent >= 0 else Fraction(1, 1 << -exponent)):
        exponent -= 1
    return exponent


def round_binary32(value, negative_zero=False, *, overflow=False):
    """Round an exact rational to binary32, ties to even."""
    value = Fraction(value)
    sign = int(value < 0 or (value == 0 and negative_zero))
    value = abs(value)
    if not value:
        return sign << 31
    exponent = ratio_exponent(value)
    # Normal significands have 24 bits; subnormals use the fixed 2^-149 grid.
    step = max(exponent - 23, -149)
    scaled = value / (Fraction(1 << step) if step >= 0 else Fraction(1, 1 << -step))
    q, r = divmod(scaled.numerator, scaled.denominator)
    q += int(2 * r > scaled.denominator or (2 * r == scaled.denominator and q % 2))
    if q == 1 << 24:
        q >>= 1
        exponent += 1
    if exponent > 127:
        assert overflow, 'float overflow outside oracle scope'
        return (sign << 31) | F32_INFINITY
    if exponent < -126:
        return (sign << 31) | q
    return (sign << 31) | ((exponent + 127) << 23) | (q - (1 << 23))


def float_sqrt(word, *, gradual=False, exceptional=False):
    """Correctly round sqrt using integer midpoint comparisons, no host sqrt."""
    magnitude = word & (F32_SIGN - 1)
    assert gradual or magnitude == 0 or magnitude >= 0x00800000, 'subnormal sqrt input outside scope'
    if exceptional and magnitude:
        if magnitude > F32_INFINITY or word & F32_SIGN:
            return F32_QUIET_NAN
        if magnitude == F32_INFINITY:
            return word
    value = float_ratio(word)
    assert value >= 0, 'negative sqrt outside oracle scope'
    if not value:
        return word  # sqrt(-0) is -0.
    # The input exponent is floor(log2(value)); sqrt halves it, rounding down.
    exponent = ratio_exponent(value) // 2
    step = exponent - 23
    squared = value / (Fraction(1 << (2 * step)) if step >= 0 else Fraction(1, 1 << (-2 * step)))
    n, d = squared.numerator, squared.denominator
    q = isqrt(n // d)
    # Compare sqrt(n/d) to q+1/2 by squaring both nonnegative sides.
    midpoint = d * (2 * q + 1) ** 2
    q += int(4 * n > midpoint or (4 * n == midpoint and q % 2))
    if q == 1 << 24:
        q >>= 1
        exponent += 1
    return ((exponent + 127) << 23) | (q - (1 << 23))


def float_compare(op, x, y):
    return {'eq': x == y, 'lt': x < y, 'lte': x <= y, 'gt': x > y, 'gte': x >= y}[op]


def exceptional_float_result(op, a, b):
    """Handle CPU startup exceptions before evaluating finite ratios."""
    ma, mb = a & (F32_SIGN - 1), b & (F32_SIGN - 1)
    if ma > F32_INFINITY or mb > F32_INFINITY:
        # Masked invalid operations let signaling NaNs yield an unordered
        # comparison or a quiet NaN without trapping.
        return op in ('eq', 'lt', 'lte') if op in CMPS else F32_QUIET_NAN

    a_inf, b_inf = ma == F32_INFINITY, mb == F32_INFINITY
    sign = (a ^ b) & F32_SIGN
    if op == 'div':
        if (ma == 0 and mb == 0) or (a_inf and b_inf):
            return F32_QUIET_NAN
        if mb == 0 or a_inf:
            return sign | F32_INFINITY
        if b_inf:
            return sign
    if not (a_inf or b_inf):
        return None
    if op in CMPS:
        # With at least one infinity, finite values lie strictly between ranks.
        rank = {F32_INFINITY: 1, F32_SIGN | F32_INFINITY: -1}
        return float_compare(op, rank.get(a, 0), rank.get(b, 0))
    if op == 'mul':
        return F32_QUIET_NAN if ma == 0 or mb == 0 else sign | F32_INFINITY
    if op == 'sub':
        b ^= F32_SIGN
    if a_inf and b_inf and a != b:
        return F32_QUIET_NAN
    return a if a_inf else b


def float_evaluate(expr, env, *, gradual=False, exceptional=False):
    op, *args = expr
    if op == 'bits':
        return args[0]
    if op == 'decimal':
        return round_binary32(Fraction(args[0]), args[0].startswith('-'))
    if op == 'var':
        return env[args[0]]
    if op == 'from_int':
        return round_binary32(args[1])

    def evaluate(arg):
        return float_evaluate(arg, env, gradual=gradual, exceptional=exceptional)

    if op == 'sqrt':
        return float_sqrt(evaluate(args[0]), gradual=gradual, exceptional=exceptional)
    if op == 'via_int':
        ty, expr = args
        value = int(float_ratio(evaluate(expr)))
        width = 64 if ty == 'i64' else 32
        assert -(1 << (width - 1)) <= value < 1 << (width - 1)
        return round_binary32(value & 255 if ty == 'u8' else value)
    if op == 'if':
        return evaluate(args[1] if evaluate(args[0]) else args[2])
    a, b = map(evaluate, args)
    if op not in CMPS:
        assert gradual or all(word & 0x7fffffff == 0 or (word >> 23) & 255 for word in (a, b)), 'subnormal arithmetic input outside scope'
    if exceptional and op in FLOAT_OPS + CMPS:
        result = exceptional_float_result(op, a, b)
        if result is not None:
            return result
    x, y = float_ratio(a), float_ratio(b)
    if op in CMPS:
        return float_compare(op, x, y)
    # All operand arithmetic is exact until the explicit per-operation rounding.
    if op == 'sub':
        y = -y
        b ^= 1 << 31
    if op in ('add', 'sub'):
        value = x + y
        negative_zero = not value and bool(a >> 31 and b >> 31)
    elif op == 'mul':
        value = x * y
        negative_zero = bool((a ^ b) >> 31)
    elif op == 'div':
        assert y != 0, 'zero divisor outside oracle scope'
        value = x / y
        negative_zero = bool((a ^ b) >> 31)
    else:
        raise ValueError(op)
    word = round_binary32(value, negative_zero, overflow=exceptional)
    assert gradual or not value or (word >> 23) & 255, 'underflow/subnormal arithmetic outside scope'
    return word


def float_render(expr):
    op, *args = expr
    if op == 'bits':
        return f'(f32_from_bits_i32 {i32(args[0])}i32)'
    if op == 'decimal':
        return args[0] + 'f32'
    if op == 'var':
        return args[0]
    if op == 'from_int':
        return f'(f32_from_{args[0]} {args[1]}{args[0]})'
    if op == 'via_int':
        ty, value = args
        return f'(f32_from_{ty} ({ty}_from_f32 {float_render(value)}))'
    if op == 'if':
        cond, yes, no = (float_render(arg) for arg in args)
        return f'(#if {cond} {{ {yes} }} #else {{ {no} }})'
    return f'(f32_{op} ' + ' '.join(float_render(arg) for arg in args) + ')'


@dataclasses.dataclass
class FloatProgram:
    a: int
    b: int
    iterations: int
    update_a: tuple
    update_b: tuple
    result: tuple
    observation: str = 'bits'
    bits: int = 32
    gradual: bool = False
    exceptional: bool = False

    def expected(self):
        def evaluate(expr, env):
            return float_evaluate(expr, env, gradual=self.gradual, exceptional=self.exceptional)

        env = dict(a=self.a, b=self.b)
        for _ in range(self.iterations):
            env = dict(a=evaluate(self.update_a, env), b=evaluate(self.update_b, env))
        word = evaluate(self.result, env)
        if self.observation == 'quiet_nan':
            assert word == F32_QUIET_NAN, 'quiet NaN observation requires an arithmetic NaN'
            return 'qnan'
        if self.observation == 'bits':
            if self.exceptional and word & (F32_SIGN - 1) > F32_INFINITY:
                return 'nan'
            return i32(word)
        value = int(float_ratio(word))  # Fraction truncates toward zero.
        # Restrict conversion inputs to the documented signed destination range.
        width = 64 if self.observation == 'i64' else 32
        assert -(1 << (width - 1)) <= value < 1 << (width - 1)
        return value & 255 if self.observation == 'u8' else value

    def source(self):
        names = ('f32', 'f32_from_bits_i32', 'i32_bits_from_f32', 'f32_sqrt') + tuple(
            'f32_' + op for op in FLOAT_OPS + CMPS) + tuple(
            target + '_from_' + origin for target, origin in (
                ('f32', 'i32'), ('f32', 'i64'), ('f32', 'u8'),
                ('i32', 'f32'), ('i64', 'f32'), ('u8', 'f32')))
        prelude = WIDE_PRELUDE + ''.join(f'#bind_builtin "{name}" #as {name};\n' for name in names)
        result = float_render(self.result)
        if self.observation in ('bits', 'quiet_nan'):
            observed = f'(i32_bits_from_f32 {result})'
        else:
            observed = f'({self.observation}_from_f32 {result})'
        if self.observation == 'u8':
            observed = f'(i32_from_u8 {observed})'
        ty = 'i64' if self.observation == 'i64' else 'i32'
        output = WIDE_OUTPUT if ty == 'i64' else OUTPUT
        return prelude + output + f'''
#fn compute : (a : f32) -> (b : f32) -> {ty} {{
    #loop (i : i32 = 0i32) (a : f32 = a) (b : f32 = b) {{
        #if i32_eq i {self.iterations}i32 {{ #break {observed}; }};
        #continue (i32_add i 1i32) {float_render(self.update_a)} {float_render(self.update_b)};
    }}
}}
#entrypoint main;
#fn main : () #with IO {{
    #let _ : () <- output (compute {float_render(('bits', self.a))} {float_render(('bits', self.b))}); ()
}}
'''


FLOAT_GENERATED_BITS = (0, 0x80000000, 0x3f800000, 0xbf800000, 0x3f000000,
                        0x3fc00000, 0x40400000, 0xc0200000)


def float_expression(rng, depth):
    if not depth:
        return rng.pick([('var', 'a'), ('var', 'b'), ('bits', rng.pick(FLOAT_GENERATED_BITS))])
    op = rng.pick(FLOAT_OPS + ('if', 'via_int'))
    lhs = float_expression(rng, depth - 1)
    if op == 'via_int':
        return (op, rng.pick(('i32', 'i64', 'u8')), lhs)
    if op == 'if':
        return (op, (rng.pick(CMPS), ('var', 'a'), ('var', 'b')), lhs,
                float_expression(rng, depth - 1))
    rhs = ('bits', rng.pick((0x3f000000, 0x40400000, 0xc0200000))) if op == 'div' else float_expression(rng, depth - 1)
    return (op, lhs, rhs)


def float_programs(seed, count):
    a, b = ('var', 'a'), ('var', 'b')
    def program(x, y, result, trips=0, ua=a, ub=b, observation='bits'):
        return FloatProgram(x, y, trips, ua, ub, result, observation,
                            64 if observation == 'i64' else 32)
    # Bit transport observes signs and low mantissa bits, including subnormals;
    # these additional transport-only words never enter generated arithmetic.
    for word in FLOAT_BITS + (1, 0x80000001, 0x007fffff, 0x00800000, 0x7f7fffff):
        yield program(word, 0, a)
    for word in (0, 0x80000000, 0x3f800000, 0x40000000, 0x40800000,
                 0x41100000, 0x3f800001, 0x3f7fffff, 0x00800000, 0x7f7fffff):
        yield program(word, 0, ('sqrt', a))
    for text in ('0.1', '-0.1', '1.000000059604644775390625',
                 '1.000000178813934326171875', '-0.0'):
        yield program(0, 0, ('decimal', text))
    for op in FLOAT_OPS:
        for x, y in ((0x3f800001, 0x40400000), (0xc0200000, 0x3fc00000),
                     (0x80000000, 0x3f000000)):
            yield program(x, y, (op, a, b))
    # Half-ULP ties, cancellation and both signs of exact zero.
    for op, x, y in (('add', 0x3f800000, 0x33800000),
                     ('add', 0x3f800001, 0x33800000),
                     ('sub', 0x3f800001, 0x3f800000),
                     ('add', 0x80000000, 0x80000000),
                     ('sub', 0x80000000, 0), ('sub', 0x80000000, 0x80000000)):
        yield program(x, y, (op, a, b))
    for cmp in CMPS:
        for x, y in ((0xc0200000, 0x3fc00000), (0x80000000, 0),
                     (0x3f800001, 0x3f800000)):
            yield program(x, y, ('if', (cmp, a, b), ('bits', 0x3f800001), ('bits', 0xc0200000)))
    # Rounding at each operation is visible: reassociation/fusion changes bits.
    yield program(0x4b800000, 0x3f800000, ('sub', ('add', a, b), a))
    yield program(0x3f800001, 0x3f7ffffe, ('sub', ('mul', a, b), ('bits', 0x3f800000)))
    for trips in (0, 1, 3, 4):
        yield program(0x3f800001, 0xc0200000, a, trips, b, a)
    for ty, values in (('i32', (-2147483648, 16777217, 16777219)),
                       ('i64', (-9223372036854775808, 4294967553, 9223372036854775807)),
                       ('u8', (0, 129, 255))):
        for value in values:
            yield program(0, 0, ('from_int', ty, value))
    for ty, words in (('i32', (0xc22b0000, 0x422b0000, 0x80000000)),
                      ('i64', (0x4f800001, 0xcf800001, 0x422b0000)),
                      ('u8', (0x4380e000, 0xc380e000, 0x437fe000))):
        for word in words:
            yield program(word, 0, a, observation=ty)
    # The integer truncation/narrowing happens before later float arithmetic.
    for ty in ('i32', 'i64', 'u8'):
        for word in (0x422b0000, 0xc22b0000, 0x4380e000):
            yield program(word, 0, ('add', ('via_int', ty, a), ('bits', 0x3f000000)))
    rng = Rng(seed ^ 0x463332)
    for index in range(count):
        yield program(rng.pick(FLOAT_GENERATED_BITS), rng.pick(FLOAT_GENERATED_BITS), ('sub', a, b), index % 3,
                      float_expression(rng, 2), float_expression(rng, 2))



def subnormal_programs(seed):
    """CPU startup with gradual underflow and round-to-nearest-even."""
    a, b = ('var', 'a'), ('var', 'b')
    sign = 1 << 31
    min_normal = 0x00800000
    half, one, two = 0x3f000000, 0x3f800000, 0x40000000

    for sign_bit in (0, sign):
        for x, y, result in (
                (0x007fffff, 1, ('add', a, b)),     # subnormal to normal
                (min_normal, 0x007fffff, ('sub', a, b)),  # exact cancellation gap
                (min_normal, half, ('mul', a, b)),  # normal inputs, exact underflow
                (0x007fffff, half, ('mul', a, b)),  # round odd tie up
                (5, two, ('div', a, b)),           # round even tie down
                (1, two, ('div', a, b)),           # half a quantum, signed zero
                (min_normal, 0x3f7fffff, ('mul', a, b)),  # tie to min normal
                (1, 0x4b000000, ('mul', a, b)),   # smallest subnormal to normal
                (1, one, ('if', ('lt', a, ('bits', 0)), a, b)),
                (3, half, ('mul', ('mul', a, b), ('bits', two))),
        ):
            # For add/sub both operands carry the same sign. Other cases
            # keep the scale factors and branch result positive.
            signed_y = y | sign_bit if result[0] in ('add', 'sub') else y
            yield FloatProgram(x | sign_bit, signed_y, 0, a, b, result, gradual=True)

    for word in (1, 2, 4, 0x007fffff):
        yield FloatProgram(word, 0, 0, a, b, ('sqrt', a), gradual=True)

    rng = Rng(seed ^ 0x47524144)
    # Alternate signs, and sample odd subnormals so the first halvings
    # exercise ties in both directions. Observe state after 1..3 updates.
    for index in range(8):
        word = ((rng.next() & 0x007fffff) | 1) | (sign if index % 2 else 0)
        yield FloatProgram(word, half, 1 + index % 3, ('mul', a, b), b, a, gradual=True)


def subnormal_mutations():
    source = next(subnormal_programs(SEED)).source()
    for name, old, new in (
            ('add-operand', '(f32_add a b)', '(f32_add a 1i32)'),
            ('sqrt-operand', '(f32_add a b)', '(f32_sqrt 1i32)'),
            ('bitcast-result', '(i32_bits_from_f32 (f32_add a b))', '(f32_add a b)'),
            ('bitcast-input', '(f32_from_bits_i32 1i32)', '(f32_from_bits_i32 1f32)'),
    ):
        yield Case('subnormal-' + name, {'main.fe': source.replace(old, new, 1)})


def exceptional_programs():
    """Fixed binary32 arithmetic and comparison in the Linux x86-64 startup profile."""
    a, b = ('var', 'a'), ('var', 'b')
    largest = 0x7f7fffff
    half_ulp = 0x73000000  # 2^103, halfway from largest finite to 2^128.
    half, one, two = 0x3f000000, 0x3f800000, 0x40000000
    inf, neg_inf = F32_INFINITY, F32_SIGN | F32_INFINITY
    qnan, neg_qnan = 0x7fc12345, 0xffc23456

    def binary(x, y, op):
        return FloatProgram(x, y, 0, a, b, (op, a, b), exceptional=True)

    for polarity, sign in (('pos', 0), ('neg', F32_SIGN)):
        for label, word in (('below', half_ulp - 1), ('tie', half_ulp), ('above', half_ulp + 1)):
            yield f'add-{polarity}-{label}', binary(largest | sign, word | sign, 'add')
        yield f'sub-{polarity}-tie', binary(largest | sign, half_ulp | (sign ^ F32_SIGN), 'sub')
        yield f'mul-{polarity}-overflow', binary(largest | sign, two, 'mul')
        yield f'div-{polarity}-overflow', binary(largest | sign, half, 'div')

    for left, x_sign in (('pos', 0), ('neg', F32_SIGN)):
        for right, y_sign in (('pos', 0), ('neg', F32_SIGN)):
            yield f'finite-over-zero-{left}-{right}', binary(one | x_sign, y_sign, 'div')
            yield f'zero-over-zero-{left}-{right}', binary(x_sign, y_sign, 'div')

    # The reciprocal distinguishes overflow at the loop edge from a finite
    # intermediate, whose reciprocal would still be nonzero.
    yield 'inf-from-loop', FloatProgram(largest, two, 1, ('mul', a, b), b,
                                        ('div', ('bits', one), a), exceptional=True)
    for label, op, x, y in (
        ('inf-add-same', 'add', inf, inf),
        ('inf-add-opposite', 'add', inf, neg_inf),
        ('inf-sub-same', 'sub', neg_inf, neg_inf),
        ('inf-sub-opposite', 'sub', neg_inf, inf),
        ('inf-mul-finite', 'mul', inf, one | F32_SIGN),
        ('inf-mul-zero', 'mul', F32_SIGN, inf),
        ('inf-div-inf', 'div', inf, neg_inf),
        ('inf-div-finite', 'div', neg_inf, one | F32_SIGN),
        ('inf-div-zero', 'div', inf, F32_SIGN),
        ('inf-divisor', 'div', one | F32_SIGN, inf),
        ('inf-divisor-zero', 'div', F32_SIGN, neg_inf),
        ('nan-add', 'add', qnan, one),
        ('nan-sub', 'sub', one, neg_qnan),
        ('nan-mul', 'mul', neg_qnan, inf),
        ('nan-div', 'div', one, qnan),
    ):
        yield label, binary(x, y, op)

    def comparison(x, y, op):
        result = ('if', (op, a, b), ('bits', one), ('bits', one | F32_SIGN))
        return FloatProgram(x, y, 0, a, b, result, exceptional=True)

    for index, op in enumerate(CMPS):
        operands = (('left', qnan, one), ('right', one, neg_qnan))
        for side, x, y in reversed(operands) if index % 2 else operands:
            yield f'nan-{side}-{op}', comparison(x, y, op)
    yield 'inf-order-less', comparison(neg_inf, one, 'lt')
    yield 'inf-order-greater', comparison(inf, one, 'lt')


def exceptional_mutations():
    programs = dict(exceptional_programs())
    for label, parent, old, new in (
        ('divisor-type', 'finite-over-zero-pos-pos', '(f32_div a b)', '(f32_div a 0i32)'),
        ('result-type', 'zero-over-zero-pos-pos', '(i32_bits_from_f32 (f32_div a b))', '(f32_div a b)'),
        ('loop-edge-type', 'inf-from-loop', '(i32_add i 1i32) (f32_mul a b)', '(i32_add i 1i32) i'),
        ('compare-operand-type', 'nan-left-eq', '(f32_eq a b)', '(f32_eq a 0i32)'),
    ):
        source = programs[parent].source()
        assert source.count(old) == 1
        yield Case('exceptional-' + label, {'main.fe': source.replace(old, new)})


def sqrt_programs():
    """Square roots at the CPU startup boundary, including invalid inputs."""
    a, b = ('var', 'a'), ('var', 'b')
    sqrt = ('sqrt', a)
    for name, word in (
            ('negative-min-subnormal', 0x80000001),
            ('negative-max-subnormal', 0x807fffff),
            ('negative-min-normal', 0x80800000),
            ('negative-one', 0xbf800000),
            ('negative-max-finite', 0xff7fffff),
            ('negative-infinity', 0xff800000),
            ('positive-qnan', 0x7fc12345),
            ('negative-qnan', 0xffc23456),
            ('positive-snan', 0x7f800001),
            ('negative-snan', 0xff812345),
    ):
        yield name, FloatProgram(word, 0, 0, a, b, sqrt, 'quiet_nan',
                                 gradual=True, exceptional=True)
    for name, word in (('positive-zero', 0), ('negative-zero', F32_SIGN),
                       ('positive-infinity', F32_INFINITY), ('positive-subnormal', 3)):
        yield name, FloatProgram(word, 0, 0, a, b, sqrt, gradual=True, exceptional=True)
    # Observe the result of one actual state update through a second operation.
    yield 'unordered-after-update', FloatProgram(
        0xbf800000, 0, 1, sqrt, b,
        ('if', ('eq', a, b), ('bits', 0x3f800001), ('bits', 0xbf800000)),
        exceptional=True)
    yield 'reciprocal-after-update', FloatProgram(
        F32_SIGN, 0x3f800000, 1, sqrt, b, ('div', b, a), exceptional=True)


def snan_programs():
    """Distinguish bit transport, arithmetic quieting, and unordered branches."""
    a, b = ('var', 'a'), ('var', 'b')
    pos, neg = 0x7f800001, 0xff812345
    one, minus_one = 0x3f800000, 0xbf800000
    yield 'positive-transport', FloatProgram(pos, one, 0, a, b, a)
    yield 'negative-transport', FloatProgram(neg, one, 1, b, a, b)
    for op in FLOAT_OPS:
        yield op + '-left', FloatProgram(pos, one, 0, a, b, (op, a, b),
                                         'quiet_nan', exceptional=True)
        yield op + '-right', FloatProgram(minus_one, neg, 0, a, b, (op, a, b),
                                          'quiet_nan', exceptional=True)
    for op in CMPS:
        result = ('if', (op, a, b), ('bits', one), ('bits', minus_one))
        yield op + '-left', FloatProgram(pos, one, 0, a, b, result, exceptional=True)
        yield op + '-right', FloatProgram(one, neg, 0, a, b, result, exceptional=True)
    yield 'both-operands', FloatProgram(pos, neg, 0, a, b, ('sub', a, b),
                                        'quiet_nan', exceptional=True)


def invalid_float_mutations():
    sqrt, snan = dict(sqrt_programs()), dict(snan_programs())
    for label, parent, old, new in (
        ('sqrt-operand', sqrt['negative-one'], '(f32_sqrt a)', '(f32_sqrt 1i32)'),
        ('sqrt-loop-edge', sqrt['reciprocal-after-update'],
         '(i32_add i 1i32) (f32_sqrt a)', '(i32_add i 1i32) i'),
        ('snan-arithmetic', snan['add-left'], '(f32_add a b)', '(f32_add a 1i32)'),
        ('snan-comparison', snan['eq-left'], '(f32_eq a b)', '(f32_eq a 0i32)'),
    ):
        source = parent.source()
        assert source.count(old) == 1
        yield Case(label, {'main.fe': source.replace(old, new)})


@dataclasses.dataclass
class ModuleProgram:
    """Finite import graphs; calls always point to a lower numbered node."""
    shape: str
    reverse: bool
    value: int
    salts: tuple
    generic: bool = False

    def children(self, index):
        if index == 0:
            return ()
        if self.shape == 'diamond' and index > 1:
            return (index - 1, 0)
        return (index - 1,)

    def expected(self):
        # Direct graph evaluation, independent of source parsing/name resolution.
        values = []
        for index, salt in enumerate(self.salts):
            value = i32(self.value * (2 * index + 3) + salt)
            for child in self.children(index):
                value = i32(value - (child + 2) * values[child])
            values.append(value)
        return values[-1]

    def files(self):
        order = list(range(len(self.salts)))
        if self.reverse:
            order.reverse()
        main = PRELUDE + OUTPUT
        main += ''.join(f'#pub #mod node{i};\n' for i in order)
        main += f'''#entrypoint main;
#fn main : () #with IO {{
    #let _ : () <- output (#package::node{len(order)-1}::apply {self.value}i32);
    ()
}}
'''
        files = {'main.fe': main}
        for index in order:
            children = self.children(index)
            imports = ''.join(f'#use #package::node{c}::apply #as child{c};\n' for c in children)
            # A ring in the import graph is finite because this extra imported
            # symbol is not called. No recursive runtime function is generated.
            if self.shape == 'ring':
                neighbor = (index + 1) % len(order)
                imports += f'#use #package::node{neighbor}::tag #as neighbor;\n'
            expr = f'(i32_add (i32_mul x {2*index+3}i32) {self.salts[index]}i32)'
            for child in children:
                expr = f'(i32_sub {expr} (i32_mul (child{child} x) {child+2}i32))'
            helpers = ''
            body = expr
            if self.generic:
                helpers = '#fn identity : (t : Type[0]) -> (x : t) -> t { x }\n'
                flag = 'true' if index % 2 == 0 else 'false'
                branch = ('#if flag { value } #else { 0i32 }' if index % 2 == 0
                          else '#if flag { 0i32 } #else { value }')
                body = (f'#let (value, flag) = identity (i32, bool) '
                        f'((identity i32 {expr}), (identity bool {flag})); ' + branch)
            files[f'node{index}.fe'] = PRELUDE + '#pub #use i32;\n' + imports + helpers + f'''
#pub #fn tag : i32 {{ {index}i32 }}
#pub #fn apply : (x : i32) -> i32 {{ {body} }}
'''
        return files


def module_programs(seed, count):
    for shape in ('chain', 'diamond', 'ring'):
        for reverse in (False, True):
            for generic in (False, True):
                for value in (0, 65537, -2147483648, 2147483647):
                    yield ModuleProgram(shape, reverse, value, (17, -65537, 2147483647, -7), generic)
    rng = Rng(seed ^ 0x6D6F6475)
    for index in range(count):
        size = 2 + rng.next() % 5
        yield ModuleProgram(('chain', 'diamond', 'ring')[index % 3], bool(index % 2),
                            rng.pick(LITERALS), tuple(rng.pick(LITERALS) for _ in range(size)), bool((index // 2) % 2))


def dependency_files(program):
    """Relocate the same arithmetic graph into separate workspace libraries."""
    sources = program.files()
    names = [f'lib{i}' for i in range(len(program.salts))]
    members = names + ['app']
    if program.reverse:
        members.reverse()
    files = {'neco-package.json': json.dumps({'workspace': {
        'members': members, 'default-member': 'app'}})}
    main = sources['main.fe']
    for index in range(len(names)):
        main = main.replace(f'#pub #mod node{index};\n', '')
        main = main.replace(f'#package::node{index}::', f'lib{index}::')
    files['app/main.fe'] = main
    files['app/neco-package.json'] = json.dumps({
        'name': 'app', 'felis-bin-entrypoints': ['main.fe'],
        'native-link-mode': 'kernel-start',
        'dependencies': {names[-1]: {'workspace': True}}})
    for index, name in enumerate(names):
        source = sources[f'node{index}.fe']
        for other in range(len(names)):
            source = source.replace(f'#package::node{other}::', f'lib{other}::')
        deps = list(program.children(index))
        if program.shape == 'ring':
            deps.append((index + 1) % len(names))
        if program.reverse:
            deps.reverse()
        files[f'{name}/neco-package.json'] = json.dumps({
            'name': name, 'felis-lib-entrypoint': 'lib.fe',
            'dependencies': {names[c]: {'workspace': True} for c in deps}})
        files[f'{name}/lib.fe'] = source
    return files


def dependency_mutations():
    base = dependency_files(ModuleProgram('diamond', False, 65537,
                                          (17, -65537, 2147483647, -7)))
    edits = (
        ('missing-library-source', 'lib0/lib.fe', None),
        ('missing-dependency-member', 'lib1/neco-package.json', json.dumps({
            'name': 'lib1', 'felis-lib-entrypoint': 'lib.fe',
            'dependencies': {'absent': {'workspace': True}}})),
        ('invalid-dependency-value', 'lib1/neco-package.json', json.dumps({
            'name': 'lib1', 'felis-lib-entrypoint': 'lib.fe',
            'dependencies': {'lib0': {'workspace': 17}}})),
        ('invalid-library-manifest', 'lib0/neco-package.json', '{"name":'),
        ('duplicate-package-name', 'lib0/neco-package.json', base['lib0/neco-package.json'].replace('lib0', 'lib1')),
        ('private-function', 'lib0/lib.fe', base['lib0/lib.fe'].replace('#pub #fn apply', '#fn apply')),
        ('wrong-call-input', 'lib2/lib.fe', base['lib2/lib.fe'].replace('(child0 x)', '(child0 true)')),
        ('malformed-library', 'lib0/lib.fe', base['lib0/lib.fe'] + '\n#fn broken : i32 { ] }'),
    )
    for name, path, contents in edits:
        files = dict(base)
        if contents is None:
            del files[path]
        else:
            files[path] = contents
        yield Case('dependency-' + name, files)

    generic = dependency_files(ModuleProgram('diamond', False, 65537,
                                             (17, -65537, 2147483647, -7), True))
    for name, before, after in (
            ('generic-body', '-> t { x }', '-> t { true }'),
            ('generic-input', '(identity i32 ', '(identity bool ')):
        files = dict(generic)
        files['lib2/lib.fe'] = files['lib2/lib.fe'].replace(before, after)
        yield Case('dependency-' + name, files)


def module_mutations():
    base = ModuleProgram('diamond', False, 65537, (17, -65537, 2147483647, -7)).files()
    mutations = (
        ('missing-file', 'node0.fe', None),
        ('missing-symbol', 'node1.fe', base['node1.fe'].replace('::apply #as child0', '::absent #as child0')),
        ('private-function', 'node0.fe', base['node0.fe'].replace('#pub #fn apply', '#fn apply')),
        ('wrong-call-input', 'node2.fe', base['node2.fe'].replace('(child0 x)', '(child0 true)')),
        ('wrong-result', 'node3.fe', base['node3.fe'].replace('-> i32 {', '-> bool {')),
        ('malformed-module', 'node2.fe', base['node2.fe'] + '\n#fn broken : i32 { ] }'),
        ('missing-module-declaration', 'main.fe', base['main.fe'].replace('#pub #mod node0;', '')),
        ('unresolved-import-ring', 'node0.fe', base['node0.fe'] + '\n#use #package::node3::absent #as ring;'),
    )
    for name, path, contents in mutations:
        files = dict(base)
        if contents is None:
            del files[path]
        else:
            files[path] = contents
        yield Case('module-' + name, files)

    generic = ModuleProgram('diamond', False, 65537,
                            (17, -65537, 2147483647, -7), True).files()
    for name, before, after in (
            ('generic-body', '-> t { x }', '-> t { true }'),
            ('generic-input', '(identity i32 ', '(identity bool ')):
        files = dict(generic)
        files['node2.fe'] = files['node2.fe'].replace(before, after)
        yield Case('module-' + name, files)



OWNER_PRELUDE = PRELUDE + ''.join(
    f'#bind_builtin "{name}" #as {name};\n'
    for name in ('ArrayVL', 'arrayvl_new', 'array_set', 'array_get', 'array_free'))


@dataclasses.dataclass
class FlowProgram:
    family: str
    form: str
    flag: bool
    value: int

    def expected(self):
        if self.family == 'owner':
            # Model the returned array cells and parallel owner permutation,
            # independently of the emitted owner-return helpers.
            cells = [self.value, i32(self.value + 65537)]
            if self.form == 'loop':
                for _ in range(3 if self.flag else 0):
                    cells = [cells[1], cells[0]]
            elif self.flag:
                cells.reverse()
            return i32(cells[0] - 3 * cells[1])
        if self.form == 'loop':
            result = self.value
            for _ in range(3 if self.flag else 0):
                result = i32(result * 3 + 7)
            return result
        if self.form == 'nested':
            inner = i32(self.value * 3 + (7 if self.flag else -11))
            return i32(inner * 3 + (7 if not self.flag else -11))
        return i32(self.value * 3 + (7 if self.flag else -11))

    def prefix(self):
        if self.family == 'owner':
            return 'ab' if self.form == 'effect' else ''
        if self.form == 'nested':
            return 'ab' + ('c' if self.flag else 'e') + 'b' + ('e' if self.flag else 'c') + 'd'
        if self.form == 'loop':
            return 'abc' * (3 if self.flag else 0) + 'd'
        return 'ab' + ('c' if self.flag else 'e') + 'd'

    def source(self):
        flag = 'true' if self.flag else 'false'
        if self.family == 'effect':
            helpers = '''
#fn mark : (x:i32) -> i32 #with IO {
    #let stdout <- IO::stdout;
    #let _ <- IO::sys_write stdout "b" 1i32;
    i32_mul x 3i32
}
#fn choose : (flag:bool) -> i32 #with IO {
    #let stdout <- IO::stdout;
    #if flag { #let _ <- IO::sys_write stdout "c" 1i32; 7i32 }
    #else { #let _ <- IO::sys_write stdout "e" 1i32; -11i32 }
}
#fn combine : (a:i32) -> (b:i32) -> i32 { i32_add a b }
'''
            first = f'{{ #let _ <- IO::sys_write stdout "a" 1i32; #let x <- mark {self.value}i32; x }}'
            second = f'(choose {flag})'
            if self.form == 'call':
                body = f'#let value <- combine ({first}) {second};'
            elif self.form == 'nested':
                other = 'false' if self.flag else 'true'
                body = f'#let value <- combine (mark (combine ({first}) {second})) (choose {other});'
            elif self.form == 'tuple':
                body = f'#let (a,b) <- ({first}, {second}); #let value = i32_add a b;'
            else:
                body = f'''#let value <- #loop (i:i32=0i32) (v:i32={self.value}i32) {{
                    #if i32_eq i {3 if self.flag else 0}i32 {{ #break v; }};
                    #let _ <- IO::sys_write stdout "a" 1i32;
                    #let a <- mark v;
                    #let b <- choose true;
                    #continue (i32_add i 1i32) (i32_add a b);
                }};'''
            return PRELUDE + OUTPUT + helpers + f'''
#entrypoint main;
#fn main:() #with IO {{
    #let stdout <- IO::stdout;
    {body}
    #let _ <- IO::sys_write stdout "d" 1i32;
    #let _ <- output value;
    ()
}}
'''
        helpers = '''
#fn give : (a:ArrayVL i32) -> ArrayVL i32 { a }
#fn read : (a:ArrayVL i32) -> (ArrayVL i32,i32) { array_get a 0i32 }
#fn giveio : (a:ArrayVL i32) -> (first:bool) -> ArrayVL i32 #with IO {
    #let stdout <- IO::stdout;
    #if first { #let _ <- IO::sys_write stdout "a" 1i32; () }
    #else { #let _ <- IO::sys_write stdout "b" 1i32; () };
    a
}
'''
        if self.form == 'loop':
            transfer = f'''#let (a,b) = #loop (i:i32=0i32) (a:ArrayVL i32=a) (b:ArrayVL i32=b) {{
                #if i32_eq i {3 if self.flag else 0}i32 {{ #break (a,b); }};
                #continue (i32_add i 1i32) b a;
            }};'''
        elif self.form == 'effect':
            transfer = f'''#let empty = arrayvl_new i32 0i32;
                #let empty = give empty; array_free empty;
                #let a <- giveio a true; #let b <- giveio b false;
                #let (a,b) = #if {flag} {{ (b,a) }} #else {{ (a,b) }};'''
        elif self.form == 'call':
            transfer = f'#let a = give a; #let b = give b; #let (a,b) = #if {flag} {{ (b,a) }} #else {{ (a,b) }};'
        else:
            transfer = f'#let pair = (a,b); #let (a,b) = pair; #let (a,b) = #if {flag} {{ (b,a) }} #else {{ (a,b) }};'
        return OWNER_PRELUDE + OUTPUT + helpers + f'''
#entrypoint main;
#fn main:() #with IO {{
    #let a = arrayvl_new i32 1i32;
    #let b = arrayvl_new i32 1i32;
    #let a = array_set a 0i32 {self.value}i32;
    #let b = array_set b 0i32 {i32(self.value + 65537)}i32;
    {transfer}
    #let (a,x) = read a;
    #let (b,y) = read b;
    array_free a;
    array_free b;
    #let _ <- output (i32_sub x (i32_mul 3i32 y));
    ()
}}
'''


def flow_programs(family):
    forms = ('call', 'tuple', 'loop', 'effect' if family == 'owner' else 'nested')
    for form in forms:
        for flag in (False, True):
            for value in (0, 65537, -2147483648, 2147483647):
                yield FlowProgram(family, form, flag, value)


def flow_mutations():
    owner = next(flow_programs('owner')).source()
    for name, old, new in (
        ('double-free', 'array_free a;', 'array_free a; array_free a;'),
        ('unconsumed', 'array_free b;', '();'),
        ('old-name', '#let a = give a;', '#let moved = give a;'),
        ('branch', 'array_free b;', '#if true { array_free b; } #else { (); };'),
        ('tuple-alias', '#let (a,x) = read a;', '#let pair = (a,a); #let (a,x) = read a;'),
        ('loop-capture', 'array_free a;', '#loop { array_free a; #break; };'),
    ):
        assert old in owner
        yield Case('owner-' + name, {'main.fe': owner.replace(old, new, 1)})
    effect = next(flow_programs('effect')).source()
    for name, old, new in (
        ('equals', '#let value <- combine', '#let value = combine'),
        ('missing-capability', '#fn mark : (x:i32) -> i32 #with IO', '#fn mark : (x:i32) -> i32'),
        ('argument', '(choose false)', '(choose 1i32)'),
        ('result', '#fn choose : (flag:bool) -> i32', '#fn choose : (flag:bool) -> bool'),
    ):
        assert old in effect
        yield Case('effect-' + name, {'main.fe': effect.replace(old, new, 1)})
    owner_io = next(p for p in flow_programs('owner') if p.form == 'effect').source()
    for name, old, new in (
        ('io-equals', '#let a <- giveio a true;', '#let a = giveio a true;'),
        ('empty-leak', 'array_free empty;', '();'),
        ('empty-double-free', 'array_free empty;', 'array_free empty; array_free empty;'),
        ('hidden-io', '#let a <- giveio a true;', '#let a = array_set (giveio a true) 0i32 17i32;'),
    ):
        assert old in owner_io
        yield Case('owner-' + name, {'main.fe': owner_io.replace(old, new, 1)})


@dataclasses.dataclass
class RecursionProgram:
    form: str
    depth: int
    value: int

    def expected(self):
        assert self.form in ('direct', 'mutual', 'tuple', 'owner', 'generic')
        assert 0 <= self.depth <= 8
        # Explicit stack/iterative model: never recurse through rendered source.
        value = self.value
        if self.form == 'generic':
            cells = [value, i32(value + 65537)]
            if self.depth % 2:
                cells.reverse()
            a, b = cells
            owners = [i32(value + 17), i32(value + 65566)]
            if self.depth % 2:
                owners.reverse()
            return i32(a - 3*b + (a if self.depth % 2 else -a)
                       + (17 if self.depth % 2 else -19)
                       + (29 if self.depth % 2 else -23)
                       + 5 * i32(owners[0] - 3 * owners[1]))
        if self.form == 'tuple':
            cells = [value, i32(value + 65537)]
            for level in range(self.depth, 0, -1):
                cells = [cells[1], i32(cells[0] + level)]
            return i32(cells[0] - 3 * cells[1])
        for level in range(self.depth, 0, -1):
            value = i32(value * 3 + level)
        # Each returning frame adds its own depth. Mutual odd frames subtract.
        for level in range(1, self.depth + 1):
            odd_frame = (self.depth - level) % 2 == 1
            value = i32(value - level if self.form == 'mutual' and odd_frame else value + level)
        return value

    def source(self):
        # All arguments are runtime values; depth decreases on every call edge.
        if self.form == 'tuple':
            helpers = '''
#fn recur : (n:i32) -> (a:i32) -> (b:i32) -> (i32,i32) {
    #if i32_eq n 0i32 { (a,b) } #else {
        recur (i32_sub n 1i32) b (i32_add a n)
    }
}
'''
            body = f'''#let (a,b) = recur {self.depth}i32 {self.value}i32 {i32(self.value + 65537)}i32;
                #let value = i32_sub a (i32_mul 3i32 b);'''
        elif self.form == 'owner':
            helpers = '''
#fn recur : (n:i32) -> (a:ArrayVL i32) -> ArrayVL i32 {
    #let (a,x) = array_get a 0i32;
    #if i32_eq n 0i32 { a } #else {
        #let a = array_set a 0i32 (i32_add (i32_mul x 3i32) n);
        #let a = recur (i32_sub n 1i32) a;
        #let (a,x) = array_get a 0i32;
        array_set a 0i32 (i32_add x n)
    }
}
'''
            body = f'''#let a = arrayvl_new i32 1i32;
                #let a = array_set a 0i32 {self.value}i32;
                #let a = recur {self.depth}i32 a;
                #let (a,value) = array_get a 0i32;
                array_free a;'''
        elif self.form == 'generic':
            helpers = """
#fn recur : (t:Type[0]) -> (n:i32) -> (a:t) -> (b:t) -> (t,t) {
    #if i32_eq n 0i32 { (a,b) } #else { recur t (i32_sub n 1i32) b a }
}
"""
            body = f"""#let (a,b) = recur i32 {self.depth}i32 {self.value}i32 {i32(self.value + 65537)}i32;
                #let (flag,other) = recur bool {self.depth}i32 false true;
                #let (pair,_) = recur (i32,bool) {self.depth}i32 ({self.value}i32,false) ({i32(self.value + 65537)}i32,true);
                #let (c,tag) = pair;
                #let value = i32_add (i32_sub a (i32_mul 3i32 b)) (#if flag {{ c }} #else {{ i32_sub 0i32 c }});
                #let value = i32_add value (#if tag {{ 17i32 }} #else {{ -19i32 }});
                #let value = i32_add value (#if other {{ -23i32 }} #else {{ 29i32 }});
                #let left = arrayvl_new i32 1i32;
                #let right = arrayvl_new i32 1i32;
                #let left = array_set left 0i32 {i32(self.value + 17)}i32;
                #let right = array_set right 0i32 {i32(self.value + 65566)}i32;
                #let (left,right) = recur (ArrayVL i32) {self.depth}i32 left right;
                #let (left,x) = array_get left 0i32;
                #let (right,y) = array_get right 0i32;
                array_free left; array_free right;
                #let value = i32_add value (i32_mul 5i32 (i32_sub x (i32_mul 3i32 y)));"""
        else:
            helpers = '''
#fn recur : (n:i32) -> (x:i32) -> i32 {
    #if i32_eq n 0i32 { x } #else {
        #let value = NEXT (i32_sub n 1i32) (i32_add (i32_mul x 3i32) n);
        i32_add value n
    }
}
'''.replace('NEXT', 'other' if self.form == 'mutual' else 'recur')
            if self.form == 'mutual':
                helpers += '''
#fn other : (n:i32) -> (x:i32) -> i32 {
    #if i32_eq n 0i32 { x } #else {
        #let value = recur (i32_sub n 1i32) (i32_add (i32_mul x 3i32) n);
        i32_sub value n
    }
}
'''
            body = f'#let value = recur {self.depth}i32 {self.value}i32;'
        prelude = OWNER_PRELUDE if self.form in ('owner', 'generic') else PRELUDE
        return prelude + OUTPUT + helpers + f'''
#entrypoint main;
#fn main:() #with IO {{
    {body}
    #let _ <- output value;
    ()
}}
'''


def recursion_programs(seed, count):
    for form in ('direct', 'mutual', 'tuple', 'owner', 'generic'):
        for depth in (0, 1, 2, 5):
            for value in (0, 65537, -2147483648, 2147483647):
                yield RecursionProgram(form, depth, value)
    rng = Rng(seed ^ 0x7EC0A510)
    for _ in range(count):
        yield RecursionProgram(rng.pick(('direct', 'mutual', 'tuple')),
                               rng.next() % 9, i32(rng.next()))


def recursion_mutations():
    for form, name, old, new in (
        ('direct', 'argument', 'recur (i32_sub n 1i32)', 'recur true'),
        ('direct', 'return', '#if i32_eq n 0i32 { x }', '#if i32_eq n 0i32 { true }'),
        ('mutual', 'mutual-edge', '#let value = recur (i32_sub n 1i32)', '#let value = recur false'),
        ('mutual', 'mutual-result', '#fn other : (n:i32) -> (x:i32) -> i32', '#fn other : (n:i32) -> (x:i32) -> bool'),
        ('tuple', 'tuple-edge', 'b (i32_add a n)', 'true (i32_add a n)'),
        ('tuple', 'tuple-base', '{ (a,b) }', '{ (a,true) }'),
        ('owner', 'double-move', '#let a = recur (i32_sub n 1i32) a;', '#let moved = recur (i32_sub n 1i32) a; array_free a; #let a = moved;'),
        ('owner', 'leak', 'array_free a;', '();'),
        ('generic', 'generic-input', 'recur i32 ', 'recur bool '),
        ('generic', 'generic-body', '{ (a,b) }', '{ (a,true) }'),
        ('generic', 'generic-double-move', 'array_free left;', 'array_free left; array_free left;'),
        ('generic', 'generic-leak', 'array_free right;', '();'),
    ):
        source = RecursionProgram(form, 2, 65537).source()
        assert old in source
        yield Case('recursion-' + name, {'main.fe': source.replace(old, new, 1)})


# Typed tree rewrites apply only to pure, total i32 expressions. They do not
# duplicate effects, owners, floating operations or exceptional division.
REWRITES = ('translate', 'xor', 'negate', 'branch', 'binding')


def rewrite_integer(expr, rule):
    if rule == 'translate':
        return ('sub', ('add', expr, ('lit', 2147483647)), ('lit', 2147483647))
    if rule == 'xor':
        return ('xor', ('xor', expr, ('lit', -2147418111)), ('lit', -2147418111))
    if rule == 'negate':
        return ('sub', ('lit', 0), ('sub', ('lit', 0), expr))
    if rule == 'branch':
        # Split zero/nonzero at runtime; only the selected arm evaluates.
        return ('if', ('eq', expr, ('lit', 0)), ('lit', 0), expr)
    if rule == 'binding':
        # Shadow a loop-state name inside a lexical block. Its initializer
        # must still read the old environment; the block cannot leak bindings.
        return ('let', 'a', expr, ('var', 'a'))
    raise ValueError('unknown integer rewrite: ' + rule)


def integer_paths(expr, path=()):
    """Paths to i32-valued nodes; boolean conditions are traversed, not wrapped."""
    op, *args = expr
    boolean = op in CMPS + ('and', 'or', 'not') or (op == 'lit' and isinstance(args[0], bool))
    if not boolean:
        yield path
    if op not in ('lit', 'var'):
        for index, child in enumerate(args, 1):
            yield from integer_paths(child, path + (index,))


def rewrite_at(expr, path, rule):
    if not path:
        return rewrite_integer(expr, rule)
    index, *rest = path
    children = list(expr)
    children[index] = rewrite_at(children[index], rest, rule)
    return tuple(children)


def rewrite_programs(seed):
    # Four independently seeded trees, including zero/odd/even loop trips.
    # Fixed boundary state forces high bits and wrapping into each rule.
    rng = Rng(seed ^ 0xA17E9B03)
    for index, trips in enumerate((0, 1, 3, 4)):
        base = Program((-2147483648, 2147483647, 65537, -7)[index],
                       65537, trips, expression(rng, 2), expression(rng, 2),
                       ('sub', ('var', 'a'), ('mul', ('lit', 3), ('var', 'b'))))
        for rule in REWRITES:
            fields = {}
            for field in ('update_a', 'update_b', 'result'):
                expr = getattr(base, field)
                paths = list(integer_paths(expr))
                # Mutate interior numeric operands as well as complete results.
                path = () if field == 'result' else paths[rng.next() % len(paths)]
                fields[field] = rewrite_at(expr, path, rule)
            changed = dataclasses.replace(base, **fields)
            # Compare independently interpreted trees before compiling; a bad
            # mutator must fail, rather than redefine the expected answer.
            if changed.expected() != base.expected():
                raise ValueError('integer rewrite changed oracle semantics')
            yield rule, base, changed


def rewrite_mutations():
    for rule, base, changed in list(rewrite_programs(SEED))[:len(REWRITES)]:
        source = changed.source()
        old = render(changed.result)
        # A single typed tree boundary is broken, leaving the rest intact.
        bad = render(('add', changed.result, ('lit', True)))
        assert old in source
        yield Case('rewrite-' + rule, {'main.fe': source.replace(old, bad, 1)})


@dataclasses.dataclass
class MixedProgram:
    iterations: int
    flag: bool
    value: int
    form: str = 'flat'

    def state(self):
        # Independent typed-cell machine. All right-hand sides read the old
        # state; conversions happen before the next iteration observes a cell.
        assert 0 <= self.iterations <= 8 and -(1 << 63) <= self.value < (1 << 63)
        a, b, c, flag = i32(self.value), self.value, self.value & 255, self.flag
        for index in range(self.iterations):
            if flag and index == 2:
                break
            if flag:
                a, b, c, flag = i32(b), signed_word(a + c * 4294967296, 64), (a + 17) & 255, False
            else:
                a, b, c, flag = i32(a + c), signed_word(b * 3 + a, 64), b & 255, True
        return a, b, c, flag

    def expected(self):
        a, b, c, flag = self.state()
        return signed_word((b ^ signed_word(a * 65537, 64)) + c * 281474976710656
                           + (17 if flag else -19), 64)

    def source(self):
        assert self.form in ('flat', 'tuple')
        state = '(a:i32 = a) (b:i64 = b) (c:u8 = c) (flag:bool = flag)'
        unpack = ''
        yes = '(i32_from_i64 b) (i64_add (i64_from_i32 a) (i64_mul (i64_from_u8 c) 4294967296i64)) (u8_from_i32 (i32_add a 17i32)) false'
        no = '(i32_add a (i32_from_u8 c)) (i64_add (i64_mul b 3i64) (i64_from_i32 a)) (u8_from_i64 b) true'
        if self.form == 'tuple':
            state = '(state:(i32,(i64,u8),bool) = (a,(b,c),flag))'
            unpack = '#let (a,(b,c),flag) = state;'
            yes = '((i32_from_i64 b),((i64_add (i64_from_i32 a) (i64_mul (i64_from_u8 c) 4294967296i64)),(u8_from_i32 (i32_add a 17i32))),false)'
            no = '((i32_add a (i32_from_u8 c)),((i64_add (i64_mul b 3i64) (i64_from_i32 a)),(u8_from_i64 b)),true)'
        return WIDE_PRELUDE + WIDE_OUTPUT + f'''
#fn compute : (a:i32) -> (b:i64) -> (c:u8) -> (flag:bool) -> i64 {{
    #let (a,b,c,flag) = #loop (i:i32 = 0i32) {state} {{
        {unpack}
        #if i32_eq i {self.iterations}i32 {{ #break (a,b,c,flag); }};
        #if bool_and flag (i32_eq i 2i32) {{ #break (a,b,c,flag); }};
        #if flag {{
            #continue (i32_add i 1i32) {yes};
        }} #else {{
            #continue (i32_add i 1i32) {no};
        }};
    }};
    i64_add (i64_add (i64_xor b (i64_mul (i64_from_i32 a) 65537i64))
        (i64_mul (i64_from_u8 c) 281474976710656i64)) (#if flag {{ 17i64 }} #else {{ -19i64 }})
}}
#entrypoint main;
#fn main:() #with IO {{
    #let value = compute {i32(self.value)}i32 {self.value}i64 {self.value & 255}u8 {'true' if self.flag else 'false'};
    #let _ <- output value;
    ()
}}
'''


def mixed_programs(seed, count):
    for form in ('flat', 'tuple'):
        for iterations in (0, 1, 3, 4):
            for flag in (False, True):
                for value in (4294967551, -4294967297, -9223372036854775808, 9223372036854775807):
                    yield MixedProgram(iterations, flag, value, form)
    rng = Rng(seed ^ 0xA17ED640)
    for index in range(count):
        # Take flag/trips after the two full-word draws on a dedicated stream.
        value = signed_word((rng.next() << 32) | rng.next(), 64)
        yield MixedProgram(rng.next() % 9, bool(rng.next() & 0x10000), value,
                           'flat' if index % 2 == 0 else 'tuple')


def mixed_mutations():
    source = MixedProgram(4, True, 4294967551).source()
    for name, old, new in (
        ('break-wide', '#break (a,b,c,flag)', '#break (a,a,c,flag)'),
        ('break-byte', '#break (a,b,c,flag)', '#break (a,b,a,flag)'),
        ('break-flag', '#if bool_and flag (i32_eq i 2i32) { #break (a,b,c,flag)',
         '#if bool_and flag (i32_eq i 2i32) { #break (a,b,c,a)'),
        ('edge-narrow', '(i32_from_i64 b)', 'b'),
        ('edge-wide', '(i64_add (i64_mul b 3i64) (i64_from_i32 a))', 'a'),
        ('edge-byte', '(u8_from_i64 b) true', 'b true'),
        ('edge-flag', '(i32_add a 17i32)) false', '(i32_add a 17i32)) 0i32'),
        ('condition', '#if flag {', '#if c {'),
    ):
        assert old in source
        yield Case('mixed-flat-' + name, {'main.fe': source.replace(old, new, 1)})
    source = MixedProgram(4, False, 4294967551, 'tuple').source()
    for name, old, new in (
        ('tuple-initial', '= (a,(b,c),flag)', '= (a,(c,b),flag)'),
        ('tuple-shape', '#let (a,(b,c),flag) = state', '#let (a,b,c,flag) = state'),
        ('tuple-wide', '((i64_add (i64_mul b 3i64) (i64_from_i32 a)),(u8_from_i64 b))',
         '((u8_from_i64 b),(i64_add (i64_mul b 3i64) (i64_from_i32 a)))'),
        ('tuple-flag', '(u8_from_i32 (i32_add a 17i32))),false)',
         '(u8_from_i32 (i32_add a 17i32))),0i32)'),
    ):
        assert old in source
        yield Case('mixed-' + name, {'main.fe': source.replace(old, new, 1)})


def source_files(source):
    return {'main.fe': source} if isinstance(source, str) else source


def positive_cases(seed, count, structures=12, wide=8, unsigned=4, floats=8, modules=8, dependencies=8, recursion=8, mixed=8):
    for index, program in enumerate(programs(seed, count)):
        yield (f'valid-{index:03}', program.source(), program.expected(),
               dataclasses.asdict(program))
    for index, program in enumerate(nested_programs(seed, structures)):
        yield (f'structure-{index:03}', program.source(), program.expected(),
               dataclasses.asdict(program))
    for index, program in enumerate(wide_programs(seed, wide)):
        yield (f'wide-{index:03}', program.source(), program.expected(),
               dataclasses.asdict(program))
    for index, program in enumerate(unsigned_programs(seed, unsigned)):
        ast = dataclasses.asdict(program)
        ast['bits'] = type_bits(program.ty)
        yield (f'unsigned-{program.ty}-{index:03}', program.source(), program.expected(), ast)
    for index, program in enumerate(float_programs(seed, floats)):
        yield (f'float-{index:03}', program.source(), program.expected(), dataclasses.asdict(program))
    for family in ('owner', 'effect'):
        for index, program in enumerate(flow_programs(family)):
            ast = dataclasses.asdict(program)
            ast['stdout_prefix'] = program.prefix()
            yield (f'{family}-{index:03}', program.source(), program.expected(), ast)
    for index, program in enumerate(recursion_programs(seed, recursion)):
        ast = dataclasses.asdict(program)
        yield (f'recursion-{index:03}', program.source(), program.expected(), ast)
    for index, program in enumerate(mixed_programs(seed, mixed)):
        ast = dataclasses.asdict(program)
        ast['bits'] = 64
        yield (f'mixed-{program.form}-{index:03}', program.source(), program.expected(), ast)
    for index, (rule, base, changed) in enumerate(rewrite_programs(seed)):
        ast = dataclasses.asdict(changed)
        ast.update(rewrite=rule, original=dataclasses.asdict(base))
        yield (f'rewrite-{index:03}', changed.source(), base.expected(), ast)
    # Accepted controls prevent shallow negative-only coverage from implying a
    # source size/depth language limit. These are samples, not limit claims.
    name = 'identifier_' + 'x' * 8192
    pair_type, pair_value = 'i32', '42i32'
    for _ in range(48):
        pair_type = '(i32, ' + pair_type + ')'
        pair_value = '(1i32, ' + pair_value + ')'
    controls = {
        'deep-parentheses': '#let value = ' + '(' * 96 + '42i32' + ')' * 96 + ';',
        'deep-tuple-type-value': f'#let pair : {pair_type} = {pair_value}; #let value = 42i32;',
        'long-defined-identifier': f'#let {name} = 42i32; #let value = {name};',
        'unicode-escaped-string': '#let stdout : StandardDescriptor <- IO::stdout; '
                                  '#let _ : i32 <- IO::sys_write stdout "猫\\n" 4i32; #let value = 42i32;',
        'self-module': '#let value = 42i32;',
    }
    for label, body in controls.items():
        source = PRELUDE + OUTPUT + ('#mod main;\n' if label == 'self-module' else '')
        source += '#entrypoint main; #fn main : () #with IO { ' + body
        source += ' #let _ : () <- output value; () }\n'
        yield (label, source, 42, None)

    for index, program in enumerate(module_programs(seed, modules)):
        yield (f'module-{index:03}', program.files(), program.expected(), dataclasses.asdict(program))

    for index, program in enumerate(module_programs(seed ^ 0x64657073, dependencies)):
        yield (f'dependency-{index:03}', dependency_files(program), program.expected(), dataclasses.asdict(program))

    for index, program in enumerate(subnormal_programs(seed)):
        yield (f'subnormal-{index:03}', program.source(), program.expected(), dataclasses.asdict(program))

    for name, program in exceptional_programs():
        yield ('exceptional-' + name, program.source(), program.expected(), dataclasses.asdict(program))

    for family, programs_for_family in (('sqrt', sqrt_programs()), ('snan', snan_programs())):
        for name, program in programs_for_family:
            yield (family + '-' + name, program.source(), program.expected(), dataclasses.asdict(program))

@dataclasses.dataclass
class Result:
    kind: str
    returncode: int
    stdout: bytes
    stderr: bytes
    seconds: float


class Budget:
    def __init__(self, processes=512, seconds=180):
        self.remaining = processes
        self.deadline = time.monotonic() + seconds
        self.used = 0

    def run(self, argv, cwd, timeout=10, output_limit=65536):
        """Drain both pipes without unbounded buffering; kill the entire session.

        Always wait for the direct child, including exceptions and timeouts.
        Descendants retaining pipes after the leader exits are also bounded.
        """
        if self.remaining <= 0 or time.monotonic() >= self.deadline:
            raise RuntimeError('total subprocess budget exhausted')
        self.remaining -= 1
        self.used += 1
        started = time.monotonic()
        deadline = min(self.deadline, started + timeout)
        streams = [bytearray(), bytearray()]
        reason = 'exit'
        with subprocess.Popen(argv, cwd=cwd, stdin=subprocess.DEVNULL,
                              stdout=subprocess.PIPE, stderr=subprocess.PIPE,
                              start_new_session=True) as child:
            try:
                with selectors.DefaultSelector() as selector:
                    selector.register(child.stdout, selectors.EVENT_READ, 0)
                    selector.register(child.stderr, selectors.EVENT_READ, 1)
                    while selector.get_map():
                        remaining = deadline - time.monotonic()
                        if remaining <= 0:
                            reason = 'timeout'
                            break
                        for key, _ in selector.select(min(remaining, 0.05)):
                            chunk = os.read(key.fileobj.fileno(), 8192)
                            if not chunk:
                                selector.unregister(key.fileobj)
                                continue
                            room = output_limit - sum(map(len, streams))
                            streams[key.data].extend(chunk[:room])
                            if len(chunk) > room:
                                reason = 'output-limit'
                                break
                        if reason != 'exit':
                            break
                    if reason == 'exit':
                        # Observe exit without reaping the group leader. Its
                        # reserved PID prevents process-group ID reuse before
                        # the finally block kills any surviving descendants.
                        while os.waitid(os.P_PID, child.pid,
                                        os.WEXITED | os.WNOHANG | os.WNOWAIT) is None:
                            remaining = deadline - time.monotonic()
                            if remaining <= 0:
                                reason = 'timeout'
                                break
                            time.sleep(min(remaining, 0.01))
            finally:
                # Also clean up descendants after normal leader exit. Never
                # reuse a process group owned by another invocation.
                try:
                    os.killpg(child.pid, signal.SIGKILL)
                except ProcessLookupError:
                    pass
                child.wait()
        return Result(reason, child.returncode, bytes(streams[0]), bytes(streams[1]),
                      time.monotonic() - started)


def classify(result, phase):
    if result.kind != 'exit':
        return phase + '-' + result.kind
    if result.returncode < 0 or b'panicked at' in result.stderr or b'stack overflow' in result.stderr:
        return 'compiler-abnormal' if phase == 'compile' else 'runtime-fault'
    if phase == 'compile':
        if result.returncode == 0:
            return 'accepted'
        return 'rejected' if result.returncode == 1 else 'compiler-abnormal'
    return 'executed' if result.returncode == 0 else 'runtime-fault'


@dataclasses.dataclass
class Case:
    name: str
    files: dict
    manifest: str | None = None


SIMPLE = '#entrypoint main; #fn main : () { () }\n'


def malformed_cases(seed, count):
    yield from flow_mutations()
    yield from recursion_mutations()
    yield from rewrite_mutations()
    yield from mixed_mutations()
    yield from subnormal_mutations()
    yield from module_mutations()
    yield from dependency_mutations()
    fixed = {
        'empty-expression': '#entrypoint main; #fn main : () { #let x = ; () }',
        'delimiter': SIMPLE.replace('{ () }', '{ (] }'),
        'unclosed-comment': SIMPLE + '/* unterminated',
        'bad-escape': SIMPLE.replace('{ () }', '{ #let x = "\\q"; () }'),
        'unclosed-string': SIMPLE.replace('{ () }', '{ #let x = "猫'),
        'unicode-token': SIMPLE + '\n💥',
        'nul-token': SIMPLE + '\x00',
        'invalid-utf8': SIMPLE.encode() + b'\xff',
        'long-unresolved-name': SIMPLE.replace('{ () }', '{ ' + 'x' * 8192 + '; () }'),
        'deep-expression': SIMPLE.replace('{ () }', '{ #let x = ' + '(' * 96 + ']' + ')' * 96 + '; () }'),
        'deep-tuple': SIMPLE.replace('{ () }', '{ #let x = ' + '(1i32, ' * 48 + ']' + ')' * 48 + '; () }'),
        'deep-type': '#entrypoint main; #fn main : () { #let x : ' + '(' * 64 + ']' + ')' * 64 + ' = (); () }',
        'missing-module': '#mod missing; ' + SIMPLE,
        'wrong-type': '#bind_builtin "u8" #as u8; ' + SIMPLE.replace('{ () }', '{ #let x : u8 = 1i32; () }'),
        'undefined-value': SIMPLE.replace('{ () }', '{ missing; () }'),
    }
    for name, source in fixed.items():
        yield Case(name, {'main.fe': source})
    # Mutate a type-correct structural template at one semantic boundary.
    # Rejection/publication checks are the same as for malformed syntax.
    structural = next(nested_programs(seed, 0)).source()
    for name, old, new in (
        ('tuple-break', '#break (a, b);', '#break a;'),
        ('inner-edge-arity', '#continue (i32_add i 1i32) (i32_add b outer) (i32_xor a i);',
         '#continue (i32_add i 1i32) a;'),
        ('tuple-branch', '#else { (next_a, next_b) }', '#else { next_a }'),
        ('outer-capture', '(i32_add b outer)', '(i32_add b missing_outer)'),
    ):
        assert structural.count(old) == 1
        yield Case('structure-' + name, {'main.fe': structural.replace(old, new)})
    # Mutate independently type-correct wide source, exercising typed numeric
    # boundaries rather than merely adding more delimiter failures.
    wide_source = next(wide_programs(seed, 0)).source()
    for name, old, new in (
        ('argument-width', 'compute 0i64 0i64', 'compute 0i32 0i64'),
        ('return-width', '#break a;', '#break 0i32;'),
        ('edge-width', '(i64_add i 1i64) a b', '(i64_add i 1i64) 0u8 b'),
        ('shift-width', '#break a;', '#break (i64_shr a 1i32);'),
        ('conversion-input', '#break a;', '#break (i64_from_u8 a);'),
        ('comparison-width', '#break a;', '#break (#if i64_lt a 0i32 { a } #else { b });'),
        ('literal-overflow', 'compute 0i64 0i64', 'compute 9223372036854775808i64 0i64'),
        ('literal-underflow', 'compute 0i64 0i64', 'compute -9223372036854775809i64 0i64'),
    ):
        assert wide_source.count(old) == 1
        yield Case('wide-' + name, {'main.fe': wide_source.replace(old, new)})
    for ty in UNSIGNED_TYPES:
        template = next(p for p in unsigned_programs(seed, 0) if p.ty == ty).source()
        bits = type_bits(ty)
        for name, old, new in (
            ('argument-type', f'compute 0{ty} 0{ty}', f'compute 0i32 0{ty}'),
            ('return-type', '#break a;', '#break 0i32;'),
            ('edge-type', f'({ty}_add i 1{ty}) a b', f'({ty}_add i 1{ty}) 0i32 b'),
            ('comparison-type', '#break a;', f'#break (#if {ty}_lt a 0i32 {{ a }} #else {{ b }});'),
            ('conversion-input', '#break a;', f'#break ({ty}_from_i32 a);'),
            ('literal-overflow', f'compute 0{ty} 0{ty}', f'compute {1 << bits}{ty} 0{ty}'),
        ):
            assert template.count(old) == 1
            yield Case(f'unsigned-{ty}-' + name, {'main.fe': template.replace(old, new)})
        if ty != 'u8':
            old, new = '#break a;', f'#break ({ty}_shr a 1i32);'
            yield Case(f'unsigned-{ty}-shift-type', {'main.fe': template.replace(old, new)})
    template = next(float_programs(seed, 0)).source()
    for name, old, new in (
        ('argument-type', 'compute (f32_from_bits_i32 0i32)', 'compute 0i32'),
        ('return-type', '#break (i32_bits_from_f32 a);', '#break a;'),
        ('edge-type', '(i32_add i 1i32) a b', '(i32_add i 1i32) 0i32 b'),
        ('arithmetic-type', '#break (i32_bits_from_f32 a);', '#break (i32_bits_from_f32 (f32_add a 1i32));'),
        ('comparison-type', '#break (i32_bits_from_f32 a);', '#break (#if f32_lt a 0i32 { 0i32 } #else { 1i32 });'),
        ('sqrt-type', '#break (i32_bits_from_f32 a);', '#break (i32_bits_from_f32 (f32_sqrt 0i32));'),
        ('conversion-input', '#break (i32_bits_from_f32 a);', '#break (i32_from_f32 0i32);'),
        ('bitcast-input', '#break (i32_bits_from_f32 a);', '#break (i32_bits_from_f32 0i32);'),
        ('bitcast-width', 'compute (f32_from_bits_i32 0i32)', 'compute (f32_from_bits_i32 0i64)'),
    ):
        assert template.count(old) == 1
        yield Case('float-' + name, {'main.fe': template.replace(old, new)})
    for name, manifest in (
        ('manifest-truncated', '{"name":'),
        ('manifest-wrong-entrypoints', '{"name":"probe","felis-bin-entrypoints":17}'),
        ('manifest-missing-source', '{"name":"probe","felis-bin-entrypoints":["absent.fe"]}'),
    ):
        yield Case(name, {'main.fe': SIMPLE}, manifest=manifest)
    rng = Rng(seed)
    # Truncate a valid seed within its required function body, or splice an
    # unmatched closer. Every mutation is guaranteed syntactically invalid;
    # no accidental valid program is counted as an expected rejection.
    body_start = SIMPLE.index('{') + 1
    for index in range(count):
        if index % 2:
            point = body_start + rng.next() % (len(SIMPLE.rstrip()) - body_start)
            source = SIMPLE[:point]
        else:
            point = rng.next() % len(SIMPLE)
            source = SIMPLE[:point] + ' ] ] ] ' + SIMPLE[point:]
        yield Case(f'mutation-{index:03}', {'main.fe': source})
    yield from exceptional_mutations()
    yield from invalid_float_mutations()


def write_case(directory, case, native=False):
    directory.mkdir()
    manifest = case.manifest if case.manifest is not None else json.dumps({
        'name': 'robustness', 'felis-bin-entrypoints': ['main.fe'],
        'native-link-mode': 'libc-start' if native else 'kernel-start',
    })
    (directory / 'neco-package.json').write_text(manifest)
    for name, source in case.files.items():
        path = directory / name
        path.parent.mkdir(parents=True, exist_ok=True)
        if name.endswith('/neco-package.json'):
            try:
                member = json.loads(source)
            except (ValueError, TypeError):
                pass  # Preserve intentionally malformed manifest bytes.
            else:
                if isinstance(member, dict) and 'native-link-mode' in member:
                    member['native-link-mode'] = 'libc-start' if native else 'kernel-start'
                    source = json.dumps(member)
        path.write_bytes(source if isinstance(source, bytes) else source.encode())


def result_json(result):
    return dict(kind=result.kind, returncode=result.returncode, seconds=result.seconds,
                stdout=result.stdout.decode(errors='backslashreplace'),
                stderr=result.stderr.decode(errors='backslashreplace'))


def hash_file(path):
    digest = hashlib.sha256()
    with path.open('rb') as source:
        for chunk in iter(lambda: source.read(65536), b''):
            digest.update(chunk)
    return digest.hexdigest()


def owner_resource_result(result, expected_stdout, allocations, injected=0):
    """Observe the existing ptrace runner; never infer cleanup from exit alone."""
    if classify(result, 'run') != 'executed' or result.stderr:
        raise ValueError('owner observer failed: ' + classify(result, 'run'))
    prefix = b'' if injected else expected_stdout
    if not result.stdout.startswith(prefix):
        raise ValueError('owner observer stdout mismatch')
    observed = json.loads(result.stdout[len(prefix):])
    expected = (dict(signal=signal.SIGILL, allocations=injected - 1, frees=0,
                     live=injected - 1, attempts=injected) if injected else
                dict(exit=0, allocations=allocations, frees=allocations, live=0,
                     attempts=allocations))
    if observed != expected:
        raise ValueError(f'owner resource mismatch: expected {expected}, got {observed}')
    return observed


def matches_nan_stdout(stdout, *, quiet=False):
    if len(stdout) != 32 or stdout.strip(b'01'):
        return False
    magnitude = int(stdout, 2) & (F32_SIGN - 1)
    return magnitude >= F32_QUIET_NAN if quiet else magnitude > F32_INFINITY


def run(compiler, seed, generated, mutations, keep, compiler_id, structures=12, wide=8, unsigned=4, floats=8, modules=8, dependencies=8, trace_owners=False, recursion=8, mixed=8):
    compiler = compiler.resolve(strict=True)
    compiler_hash = hash_file(compiler)
    work = Path(tempfile.mkdtemp(prefix='felis-robustness-'))
    # Bound the complete invocation, not just each individual compiler child.
    budget = Budget(processes=MAX_CHILDREN, seconds=180)
    positives = list(positive_cases(seed, generated, structures, wide, unsigned, floats, modules, dependencies, recursion, mixed))
    negatives = list(malformed_cases(seed, mutations))
    corpus_hash = hashlib.sha256()
    for label, source, _, _ in positives:
        corpus_hash.update(label.encode() + b'\0')
        for name, body in sorted(source_files(source).items()):
            corpus_hash.update(name.encode() + b'\0' + body.encode() + b'\0')
    for case in negatives:
        corpus_hash.update(case.name.encode() + b'\0' + (case.manifest or '').encode())
        for name, source in sorted(case.files.items()):
            corpus_hash.update(name.encode() + b'\0' + (source if isinstance(source, bytes) else source.encode()) + b'\0')
    report = dict(seeded_mixed=mixed, mixed_generated=0, mixed_accepted=0, mixed_executed=0,
                  mixed_compared=0, mixed_reject_attempts=0, mixed_rejected=0, rewrite_generated=0, rewrite_accepted=0, rewrite_executed=0,
                  rewrite_compared=0, rewrite_reject_attempts=0, rewrite_rejected=0, seeded_recursion=recursion, recursion_generated=0, recursion_accepted=0,
                  recursion_executed=0, recursion_compared=0, recursion_reject_attempts=0, recursion_rejected=0,
                  recursion_resource_checks=0, recursion_injection_checks=0, recursion_observer_negative_checks=0, trace_owners=trace_owners, owner_resource_checks=0, owner_injection_checks=0,
                  owner_observer_negative_checks=0, seed=seed, compiler=str(compiler), compiler_id=compiler_id,
                  corpus_sha256=corpus_hash.hexdigest(), seeded_programs=generated,
                  seeded_mutations=mutations, seeded_structures=structures, seeded_wide=wide, seeded_unsigned=unsigned, seeded_floats=floats, seeded_modules=modules, seeded_dependencies=dependencies,
                  owner_generated=0, owner_accepted=0, owner_executed=0, owner_compared=0,
                  owner_reject_attempts=0, owner_rejected=0,
                  effect_generated=0, effect_accepted=0, effect_executed=0, effect_compared=0,
                  effect_reject_attempts=0, effect_rejected=0,
                  dependency_generated=0, dependency_accepted=0, dependency_executed=0, dependency_compared=0,
                  dependency_reject_attempts=0, dependency_rejected=0,
                  module_generated=0, module_accepted=0, module_executed=0, module_compared=0,
                  module_reject_attempts=0, module_rejected=0,
                  float_generated=0, float_accepted=0, float_executed=0, float_compared=0,
                  float_reject_attempts=0, float_rejected=0,
                  unsigned_generated=0, unsigned_accepted=0, unsigned_executed=0, unsigned_compared=0,
                  unsigned_reject_attempts=0, unsigned_rejected=0,
                  wide_generated=0, wide_accepted=0, wide_executed=0, wide_compared=0,
                  wide_reject_attempts=0, wide_rejected=0,
                  structure_generated=0, structure_accepted=0,
                  structure_executed=0, structure_compared=0,
                  structure_reject_attempts=0, structure_rejected=0,
                  kernel_accepted=0, libc_accepted=0,
                  compiler_sha256=compiler_hash, generated=0, accepted=0,
                  executed=0, compared=0, rejected=0, reject_attempts=0,
                  compile_seconds=0.0, cases=[], failures=[])
    for family in ('subnormal', 'exceptional', 'sqrt', 'snan'):
        for event in ('generated', 'accepted', 'executed', 'compared', 'reject_attempts', 'rejected'):
            report[family + '_' + event] = 0
    families = ('structure', 'wide', 'unsigned', 'float', 'module', 'dependency',
                'owner', 'effect', 'recursion', 'rewrite', 'mixed', 'subnormal', 'exceptional',
                'sqrt', 'snan')
    for ty in UNSIGNED_TYPES:
        report[ty] = dict(generated=0, accepted=0, executed=0, compared=0,
                          reject_attempts=0, rejected=0)
    for form in ('flat', 'tuple'):
        report['mixed_' + form] = dict(generated=0, accepted=0, executed=0, compared=0,
                                        reject_attempts=0, rejected=0)
    started = time.monotonic()

    def count_family(family, event, label):
        report[family + '_' + event] += 1
        if family == 'unsigned':
            ty = next(ty for ty in UNSIGNED_TYPES if f'unsigned-{ty}-' in label)
            report[ty][event] += 1
        if family == 'mixed':
            form = 'tuple' if 'mixed-tuple-' in label else 'flat'
            report['mixed_' + form][event] += 1

    def compile_case(directory, artifact):
        argv = [str(compiler), 'build', str(directory), '-o', str(artifact)]
        result = budget.run(argv, work)
        report['compile_seconds'] += result.seconds
        return argv, result

    def fail(case, reason):
        report['failures'].append(dict(case=case, reason=reason))

    try:
        for index, (label, source, expected_value, ast) in enumerate(positives):
            report['generated'] += 1
            family = label.split('-', 1)[0]
            if family not in families:
                family = None
            if family:
                count_family(family, 'generated', label)
            directory = work / label
            write_case(directory, Case(label, source_files(source)), native=index % 2 == 1)
            artifact = directory / 'program'
            # No preexisting artifact can be mistaken for a successful build.
            assert not artifact.exists()
            argv, compiled = compile_case(directory, artifact)
            record = dict(case=label, command=argv, compile=result_json(compiled),
                          oracle=expected_value, ast=ast)
            report['cases'].append(record)
            if classify(compiled, 'compile') != 'accepted':
                fail(label, classify(compiled, 'compile'))
                continue
            report['accepted'] += 1
            if family:
                count_family(family, 'accepted', label)
            report['libc_accepted' if index % 2 else 'kernel_accepted'] += 1
            if not artifact.is_file() or not artifact.read_bytes().startswith(b'\x7fELF'):
                fail(label, 'accepted-without-new-ELF')
                continue
            runtime = budget.run([str(artifact)], work, timeout=2, output_limit=128)
            record['run'] = result_json(runtime)
            if classify(runtime, 'run') != 'executed':
                fail(label, classify(runtime, 'run'))
                continue
            report['executed'] += 1
            if family:
                count_family(family, 'executed', label)
            bits = ast.get('bits', 32) if ast else 32
            record['word_bits'] = bits
            expected = None
            if expected_value in ('nan', 'qnan'):
                record['expected_class'] = expected_value
                matches = matches_nan_stdout(runtime.stdout, quiet=expected_value == 'qnan')
            else:
                expected = f'{expected_value & ((1 << bits) - 1):0{bits}b}'.encode()
                if ast and ast.get('stdout_prefix'):
                    expected = ast['stdout_prefix'].encode() + expected
                if label == 'unicode-escaped-string':
                    expected = '猫\n'.encode() + expected
                record['expected_stdout'] = expected.decode()
                matches = runtime.stdout == expected
            report['compared'] += 1
            if family:
                count_family(family, 'compared', label)
            if not matches or runtime.stderr:
                fail(label, 'oracle-mismatch')
            if trace_owners and (family == 'owner' or (family == 'recursion' and ast['form'] in ('owner', 'generic'))):
                tracer = Path(__file__).resolve().parents[1] / 'testcases/owned-memory/trace.py'
                def observe(site=0, live=0):
                    command = ['python3', '-B', str(tracer), str(artifact), str(site), str(live), '--program-only']
                    observation = budget.run(command, work, timeout=10)
                    record.setdefault('resources', []).append(
                        dict(command=command, observation=result_json(observation)))
                    return observation
                allocations = (1 if ast['form'] == 'owner' else 2) if family == 'recursion' else 3 if ast['form'] == 'effect' else 2
                try:
                    owner_resource_result(observe(), expected, allocations)
                    report['recursion_resource_checks' if family == 'recursion' else 'owner_resource_checks'] += 1
                    # Both startup modes and every allocation of the empty-owner
                    # path are represented, without unbounded fault exploration.
                    sites = range(1, allocations + 1) if label in ('owner-000', 'owner-025', 'recursion-048', 'recursion-061', 'recursion-064', 'recursion-077') else ()
                    for site in sites:
                        owner_resource_result(observe(site), expected, allocations, site)
                        report['recursion_injection_checks' if family == 'recursion' else 'owner_injection_checks'] += 1
                    if label in ('owner-000', 'recursion-048', 'recursion-064'):
                        negative = observe(live=1)
                        if (negative.kind != 'exit' or negative.returncode != 1 or
                                b'unexpected live allocations on normal exit' not in negative.stderr):
                            raise ValueError('owner observer accepted incorrect live expectation')
                        report['recursion_observer_negative_checks' if family == 'recursion' else 'owner_observer_negative_checks'] += 1
                except (ValueError, json.JSONDecodeError) as error:
                    fail(label, 'owner-resource: ' + str(error))

        for index, case in enumerate(negatives):
            label = f'invalid-{index:03}-{case.name}'
            directory = work / label
            write_case(directory, case)
            for existing in (False, True):
                artifact = directory / 'program'
                sentinel = b'old artifact: must not execute or change\n'
                if existing:
                    artifact.write_bytes(sentinel)
                assert artifact.exists() == existing
                report['reject_attempts'] += 1
                family = case.name.split('-', 1)[0]
                if family in families:
                    count_family(family, 'reject_attempts', label)
                argv, compiled = compile_case(directory, artifact)
                record = dict(case=label, existing=existing, command=argv,
                              compile=result_json(compiled))
                report['cases'].append(record)
                kind = classify(compiled, 'compile')
                if kind != 'rejected' or compiled.returncode != 1 or not compiled.stderr:
                    fail(label, 'expected-reject-got-' + kind)
                else:
                    report['rejected'] += 1
                    if family in families:
                        count_family(family, 'rejected', label)
                if artifact.exists() != existing or (existing and artifact.read_bytes() != sentinel):
                    fail(label, 'rejected-artifact-publication')
                # Also detect unexpected successful side outputs in the case.
                if any(p.suffix in ('.elf', '.ptx') for p in directory.rglob('*')):
                    fail(label, 'rejected-side-artifact')
                if artifact.exists():
                    artifact.unlink()
    except Exception as error:
        fail('harness', f'{type(error).__name__}: {error}')
    if hash_file(compiler) != compiler_hash:
        fail('compiler', 'binary-changed-during-run')
    report['processes'] = budget.used
    report['seconds'] = time.monotonic() - started
    # Never report a vacuous pass after an all-reject generator or early budget stop.
    expected_count = 810 + mixed + recursion + generated + structures + wide + 3 * unsigned + floats + modules + dependencies
    if any(report[key] != expected_count for key in ('generated', 'accepted', 'executed', 'compared')):
        fail('coverage', f'expected {expected_count} generated/accepted/executed/compared')
    for ty, fixed, rejects in (('u32', 53, 14), ('u64', 61, 14), ('u8', 35, 12)):
        if any(report[ty][event] != fixed + unsigned
               for event in ('generated', 'accepted', 'executed', 'compared')):
            fail('coverage', f'{ty}: expected {fixed + unsigned} generated/accepted/executed/compared')
        if any(report[ty][event] != rejects for event in ('reject_attempts', 'rejected')):
            fail('coverage', f'{ty}: expected {rejects} rejection attempts and rejections')
    if any(report['float_' + event] != 98 + floats
           for event in ('generated', 'accepted', 'executed', 'compared')):
        fail('coverage', f'float: expected {98 + floats} generated/accepted/executed/compared')
    if any(report['float_' + event] != 18 for event in ('reject_attempts', 'rejected')):
        fail('coverage', 'float: expected 18 rejection attempts and rejections')
    for family, count in (('module', modules), ('dependency', dependencies)):
        if any(report[family + '_' + event] != 48 + count
               for event in ('generated', 'accepted', 'executed', 'compared')):
            fail('coverage', f'{family}: expected {48 + count} generated/accepted/executed/compared')
        if any(report[family + '_' + event] != 20 for event in ('reject_attempts', 'rejected')):
            fail('coverage', f'{family}: expected 20 rejection attempts and rejections')
    for family, rejects, count in (('owner', 20, 32), ('effect', 8, 32), ('rewrite', 10, 20),
                                   ('mixed', 24, 64 + mixed), ('subnormal', 8, 32), ('exceptional', 8, 48),
                                   ('sqrt', 4, 16), ('snan', 4, 21)):
        if any(report[family + '_' + event] != count
               for event in ('generated', 'accepted', 'executed', 'compared')):
            fail('coverage', f'{family}: expected {count} generated/accepted/executed/compared')
        if any(report[family + '_' + event] != rejects for event in ('reject_attempts', 'rejected')):
            fail('coverage', f'{family}: expected {rejects} rejection attempts and rejections')
    for form, seeded, rejects in (('flat', (mixed + 1) // 2, 16), ('tuple', mixed // 2, 8)):
        if any(report['mixed_' + form][event] != 32 + seeded
               for event in ('generated', 'accepted', 'executed', 'compared')):
            fail('coverage', f'mixed {form}: expected {32 + seeded} generated/accepted/executed/compared')
        if any(report['mixed_' + form][event] != rejects for event in ('reject_attempts', 'rejected')):
            fail('coverage', f'mixed {form}: expected {rejects} rejection attempts and rejections')
    if any(report['recursion_' + event] != 80 + recursion
           for event in ('generated', 'accepted', 'executed', 'compared')):
        fail('coverage', f'recursion: expected {80 + recursion} generated/accepted/executed/compared')
    if any(report['recursion_' + event] != 24 for event in ('reject_attempts', 'rejected')):
        fail('coverage', 'recursion: expected 24 rejection attempts and rejections')
    if trace_owners and (report['recursion_resource_checks'], report['recursion_injection_checks'],
                         report['recursion_observer_negative_checks']) != (32, 6, 2):
        fail('coverage', 'recursion: expected 32 owner traces, 6 ENOMEM injections and 2 negative controls')
    if trace_owners and (report['owner_resource_checks'], report['owner_injection_checks'],
                         report['owner_observer_negative_checks']) != (32, 5, 1):
        fail('coverage', 'expected 32 owner traces, 5 ENOMEM injections and 1 observer negative control')
    expected_rejects = 268 + 2 * mutations
    if report['rejected'] != expected_rejects or report['reject_attempts'] != expected_rejects:
        fail('coverage', f'expected {expected_rejects} rejection attempts and rejections')
    (work / 'report.json').write_text(json.dumps(report, indent=2) + '\n')
    summary = {key: value for key, value in report.items() if key != 'cases'}
    if keep or report['failures']:
        summary['evidence'] = str(work)
    else:
        shutil.rmtree(work)
    print(json.dumps(summary, sort_keys=True), flush=True)
    return 1 if report['failures'] else 0


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument('--compiler', required=True, type=Path)
    parser.add_argument('--compiler-id', default='unspecified (see binary SHA-256)')
    parser.add_argument('--seed', type=lambda x: int(x, 0), default=SEED)
    parser.add_argument('--generated', type=int, default=24)
    parser.add_argument('--mutations', type=int, default=24)
    parser.add_argument('--structures', type=int, default=12)
    parser.add_argument('--wide', type=int, default=8)
    parser.add_argument('--unsigned', type=int, default=4)
    parser.add_argument('--floats', type=int, default=8)
    parser.add_argument('--modules', type=int, default=8)
    parser.add_argument('--dependencies', type=int, default=8)
    parser.add_argument('--recursion', type=int, default=8)
    parser.add_argument('--mixed', type=int, default=8)
    parser.add_argument('--trace-owners', action='store_true',
                        help='run existing ptrace observer on owner cases (requires ptrace permission)')
    parser.add_argument('--keep', action='store_true')
    args = parser.parse_args()
    # Explicit larger searches remain finite and fit the total child budget.
    if (not 0 <= args.generated <= 64 or not 0 <= args.mutations <= 48
            or not 0 <= args.structures <= 24 or not 0 <= args.wide <= 16
            or not 0 <= args.unsigned <= 8 or not 0 <= args.floats <= 16
            or not 0 <= args.modules <= 16 or not 0 <= args.dependencies <= 16 or not 0 <= args.recursion <= 16 or not 0 <= args.mixed <= 16):
        parser.error('--generated must be 0..64, --mutations 0..48 and --structures 0..24, --wide 0..16, --unsigned 0..8, --floats 0..16, --modules 0..16, --dependencies 0..16, --recursion 0..16, --mixed 0..16')
    return run(args.compiler, args.seed, args.generated, args.mutations,
               args.keep, args.compiler_id, args.structures, args.wide, args.unsigned, args.floats, args.modules, args.dependencies, args.trace_owners, args.recursion, args.mixed)


if __name__ == '__main__':
    raise SystemExit(main())
