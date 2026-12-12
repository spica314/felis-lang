"""Regression tests for the probe's observation and containment boundaries."""
import importlib.util
import contextlib
import io
import json
import os
from pathlib import Path
import sys
import tempfile
import unittest
from unittest.mock import patch

spec = importlib.util.spec_from_file_location('probe', Path(__file__).with_name('probe.py'))
probe = importlib.util.module_from_spec(spec)
sys.modules[spec.name] = probe
spec.loader.exec_module(probe)


class OracleTests(unittest.TestCase):
    later_families = ('unsigned-', 'float-', 'module-', 'dependency-', 'owner-',
                      'effect-', 'recursion-', 'rewrite-', 'mixed-', 'subnormal-',
                      'exceptional-', 'sqrt-', 'snan-')

    def expr(self, op, a, b):
        return probe.evaluate((op, ('lit', a), ('lit', b)), {})

    def test_signed_word_semantics(self):
        # Independent numeric examples include sign, overflow and high bits.
        cases = [('add', 2147483647, 1, -2147483648),
                 ('sub', -2147483648, 1, 2147483647),
                 ('mul', 65537, 65537, 131073),
                 ('xor', -1, 65535, -65536),
                 ('div', -17, 3, -5), ('div', 17, -3, -5),
                 ('mod', -17, 3, -2), ('mod', 17, -3, 2),
                 ('shr', -1, 31, 1), ('shl', 1, 31, -2147483648)]
        for op, a, b, expected in cases:
            with self.subTest(op=op, a=a, b=b):
                self.assertEqual(self.expr(op, a, b), expected)
        for a, b in ((1, 0), (-2147483648, -1)):
            with self.assertRaises(AssertionError):
                self.expr('div', a, b)
        with self.assertRaises(AssertionError):
            self.expr('shr', 1, 32)

    def test_i64_arithmetic_and_masked_shift_oracle(self):
        cases = [
            ('add', 9223372036854775807, 1, -9223372036854775808),
            ('sub', -9223372036854775808, 1, 9223372036854775807),
            ('mul', 4294967297, 4294967297, 8589934593),
            ('xor', -1, 4294967295, -4294967296),
            ('div', -9223372036854775808, 2, -4611686018427387904),
            ('div', -281474976776193, 97, -2901803884290),
            ('div', 281474976776193, -97, -2901803884290),
            ('mod', -281474976776193, 97, -63),
            ('mod', 281474976776193, -97, 63),
            ('shl', 1, 32, 4294967296),
            ('shl', 1, 63, -9223372036854775808),
            ('shl', 1, -1, -9223372036854775808),
            ('shl', -4294967297, 64, -4294967297),
            ('shr', -1, 32, 4294967295),
            ('shr', -1, 63, 1),
            ('shr', -1, -1, 1),
            ('shr', -4294967297, 128, -4294967297),
        ]
        for op, a, b, expected in cases:
            with self.subTest(op=op, a=a, b=b):
                self.assertEqual(probe.evaluate((op, ('lit', a), ('lit', b)), {}, 64), expected)
        for a, b in ((1, 0), (-9223372036854775808, -1)):
            for op in ('div', 'mod'):
                with self.assertRaises(AssertionError):
                    probe.evaluate((op, ('lit', a), ('lit', b)), {}, 64)

    def test_narrowing_and_signed_unsigned_widening_oracle(self):
        cases = [
            ('via_i32', -4294967297, -1),
            ('via_i32', 4294967551, 255),
            ('via_i32', 2147483648, -2147483648),
            ('via_u8', -4294967297, 255),
            ('via_u8', 4294967551, 255),
            ('via_u8', 2147483648, 0),
            ('via_i32_u8', -4294967297, 255),
            ('via_i32_u8', 2147483648, 0),
            ('via_u8_i32', -4294967297, 255),
            ('via_u8_i32', 2147483648, 0),
        ]
        for op, value, expected in cases:
            with self.subTest(op=op, value=value):
                self.assertEqual(probe.evaluate((op, ('lit', value)), {}, 64), expected)
        # Narrowing must occur at the inner expression, before a later i64
        # division or addition. 4294967551 / 3 narrowed afterwards is different.
        expr = ('div', ('via_u8', ('lit', 4294967551)), ('lit', 3))
        self.assertEqual(probe.evaluate(expr, {}, 64), 85)
        expr = ('add', ('via_i32', ('lit', 2147483648)), ('lit', 4294967296))
        self.assertEqual(probe.evaluate(expr, {}, 64), 2147483648)

    def test_wide_branch_and_parallel_state_oracle(self):
        trap = ('div', ('lit', 1), ('lit', 0))
        expr = ('if', ('lit', False), trap, ('lit', 4294967297))
        self.assertEqual(probe.evaluate(expr, {}, 64), 4294967297)
        for trips, expected in ((0, 4294967297), (3, -281474976776193), (4, 4294967297)):
            program = probe.Program(4294967297, -281474976776193, trips,
                                    ('var', 'b'), ('var', 'a'), ('var', 'a'), bits=64)
            self.assertEqual(program.expected(), expected)

    def test_wide_corpus_coverage_determinism_and_budget(self):
        fixed = list(probe.wide_programs(probe.SEED, 0))
        self.assertEqual(len(fixed), 67)
        first = list(probe.wide_programs(probe.SEED, 8))
        self.assertEqual(first, list(probe.wide_programs(probe.SEED, 8)))
        self.assertNotEqual(first, list(probe.wide_programs(probe.SEED + 1, 8)))
        self.assertEqual(len(first), 75)
        sources = [p.source() for p in fixed]
        for op in probe.OPS + probe.CMPS:
            self.assertTrue(any('(i64_' + op + ' ' in source for source in sources), op)
        comparison_programs = [p for p in fixed if p.result[0] == 'if']
        self.assertEqual(len(comparison_programs), 15)
        for cmp in probe.CMPS:
            operands = {(p.a, p.b) for p in comparison_programs if p.result[1][0] == cmp}
            self.assertEqual(operands, {(-4294967296, 0), (4294967296, 4294967296),
                                       (4294967296, 0)})
        for origin, target in (('i32', 'i64'), ('i64', 'i32'), ('i32', 'u8'),
                               ('i64', 'u8'), ('u8', 'i32'), ('u8', 'i64')):
            self.assertTrue(any(f'({target}_from_{origin} ' in source for source in sources))
        maximum_positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, unsigned=0))
        maximum_negatives = list(probe.malformed_cases(probe.SEED, 48))
        launches = 2 * (sum(not c[0].startswith(self.later_families) for c in maximum_positives)
                        + sum(not c.name.startswith(self.later_families) for c in maximum_negatives))
        self.assertEqual(launches, 608)
        self.assertLessEqual(launches, 1024)
        negatives = [case for case in maximum_negatives if case.name.startswith('wide-')]
        self.assertEqual(len(negatives), 8)
        self.assertEqual(len({c.files['main.fe'] for c in negatives}), 8)

    def test_lazy_branch_and_parallel_loop_state(self):
        trap = ('div', ('lit', 1), ('lit', 0))
        self.assertEqual(probe.evaluate(('if', ('lit', False), trap, ('lit', 17)), {}), 17)
        program = probe.Program(17, 29, 3, ('var', 'b'), ('var', 'a'), ('var', 'a'))
        self.assertEqual(program.expected(), 29)
        program.iterations = 4
        self.assertEqual(program.expected(), 17)

    def test_corpus_is_deterministic_and_nonvacuous(self):
        first = [p.source() for p in probe.programs(probe.SEED, 24)]
        self.assertEqual(first, [p.source() for p in probe.programs(probe.SEED, 24)])
        self.assertNotEqual(first, [p.source() for p in probe.programs(probe.SEED + 1, 24)])
        self.assertEqual(len(first), 65)
        self.assertEqual(len(list(probe.malformed_cases(probe.SEED, 24))), 158)
        self.assertTrue(any('8i32' in p for p in first))
        for op in probe.OPS:
            self.assertTrue(any('i32_' + op + ' ' in p for p in first), op)

    def test_nested_loop_tuple_and_capture_oracle(self):
        a, b = ('var', 'a'), ('var', 'b')
        add = lambda x, n: ('add', x, ('lit', n))
        # Independently worked examples: zero trips, parallel swaps, tuple
        # branch reversal, early tuple exit, captured outer counter, wrap.
        cases = [
            (probe.NestedProgram(17, 29, 0, 4, b, a, ('lit', False)), -12),
            (probe.NestedProgram(17, 29, 1, 1, b, a, ('lit', False)), 12),
            (probe.NestedProgram(17, 29, 1, 2, b, a, ('lit', False)), -12),
            (probe.NestedProgram(17, 29, 2, 0, b, a, ('lit', False)), 12),
            (probe.NestedProgram(17, 29, 1, 4, add(a, 1), add(b, 2), ('lit', True)), 13),
            (probe.NestedProgram(17, 29, 1, 4, add(a, 1), add(b, 2), ('lit', False)), -16),
            (probe.NestedProgram(17, 29, 3, 1, ('add', a, ('var', 'outer')), b,
                                 ('lit', False)), 13),
            (probe.NestedProgram(2147483647, -1, 1, 1, add(a, 1), b,
                                 ('lit', False)), -2147483647),
        ]
        for program, expected in cases:
            with self.subTest(program=program):
                self.assertEqual(program.expected(), expected)

    def test_structural_corpus_has_fixed_trip_counts_and_seeded_diversity(self):
        fixed = list(probe.nested_programs(probe.SEED, 0))
        self.assertEqual({(p.outer_iterations, p.inner_iterations) for p in fixed},
                         {(o, i) for o in (0, 1, 3) for i in (0, 1, 4)})
        first = list(probe.nested_programs(probe.SEED, 12))
        self.assertEqual(first, list(probe.nested_programs(probe.SEED, 12)))
        self.assertNotEqual(first, list(probe.nested_programs(probe.SEED + 1, 12)))
        self.assertEqual(len(first), 21)
        self.assertEqual(sum(not c[0].startswith(self.later_families)
                             for c in probe.positive_cases(probe.SEED, 24, 12)), 166)
        self.assertEqual(2 * sum(not c.name.startswith(self.later_families)
                                 for c in probe.malformed_cases(probe.SEED, 24)), 108)
        negatives = [c for c in probe.malformed_cases(probe.SEED, 0)
                     if c.name.startswith('structure-')]
        self.assertEqual(len(negatives), 4)
        self.assertEqual(len({c.files['main.fe'] for c in negatives}), 4)


class UnsignedOracleTests(unittest.TestCase):
    def test_hand_worked_width_arithmetic_and_shifts(self):
        cases = [
            ('u8', 'add', 255, 1, 0), ('u8', 'sub', 0, 1, 255),
            ('u8', 'mul', 129, 3, 131), ('u8', 'div', 255, 7, 36),
            ('u8', 'mod', 255, 7, 3),
            ('u32', 'add', 4294967295, 1, 0),
            ('u32', 'mul', 65537, 65537, 131073),
            ('u32', 'xor', 4294967295, 65535, 4294901760),
            ('u32', 'div', 4294967295, 7, 613566756),
            ('u32', 'mod', 4294967295, 7, 3),
            ('u32', 'shr', 2147483649, 32, 2147483649),
            ('u32', 'shl', 1, 4294967295, 2147483648),
            ('u64', 'sub', 0, 1, 18446744073709551615),
            ('u64', 'mul', 4294967297, 4294967297, 8589934593),
            ('u64', 'div', 18446744073709551615, 7, 2635249153387078802),
            ('u64', 'mod', 18446744073709551615, 7, 1),
            ('u64', 'xor', 18446744073709551615, 4294967295, 18446744069414584320),
            ('u64', 'shr', 9223372036854775809, 64, 9223372036854775809),
            ('u64', 'shr', 9223372036854775809, 18446744073709551615, 1),
            ('u64', 'shl', 9223372036854775809, 65, 2),
        ]
        for ty, op, a, b, expected in cases:
            with self.subTest(ty=ty, op=op):
                self.assertEqual(probe.unsigned_evaluate((op, ('lit', a), ('lit', b)), {}, ty), expected)
        for ty in probe.UNSIGNED_TYPES:
            with self.assertRaises(AssertionError):
                probe.unsigned_evaluate(('div', ('lit', 1), ('lit', 0)), {}, ty)

    def test_conversion_sign_extension_bit_patterns_and_order(self):
        cases = [
            ('u64', 'i32', -1, 18446744073709551615),
            ('u64', 'i32', -2147483648, 18446744071562067968),
            ('u64', 'u32', 4294967295, 4294967295),
            ('u32', 'i64', -4294967297, 4294967295),
            ('i32', 'u64', 4294967295, -1),
            ('i64', 'u64', 9223372036854775808, -9223372036854775808),
            ('u8', 'u64', 4294967551, 255),
            ('u32', 'u8', 255, 255),
        ]
        for target, origin, value, expected in cases:
            with self.subTest(target=target, origin=origin):
                self.assertEqual(probe.unsigned_evaluate(('cast', origin, ('lit', value)), {}, target), expected)
        expr = ('div', ('cast', 'u8', ('cast', 'u32', ('lit', 511))), ('lit', 3))
        self.assertEqual(probe.unsigned_evaluate(expr, {}, 'u32'), 85)
        expr = ('div', ('cast', 'u32', ('cast', 'u64', ('lit', 4294967551))), ('lit', 3))
        self.assertEqual(probe.unsigned_evaluate(expr, {}, 'u64'), 85)

    def test_branch_laziness_unsigned_comparison_and_parallel_swap(self):
        for ty in probe.UNSIGNED_TYPES:
            high = 1 << (probe.type_bits(ty) - 1)
            cond = ('gt', ('lit', high), ('lit', 1))
            trap = ('div', ('lit', 1), ('lit', 0))
            self.assertEqual(probe.unsigned_evaluate(('if', cond, ('lit', high), trap), {}, ty), high)
            for trips, expected in ((0, high - 2), (1, (2 - high) % (2 * high)),
                                    (3, (2 - high) % (2 * high)), (4, high - 2)):
                program = probe.UnsignedProgram(ty, high + 1, 3, trips,
                                                ('var', 'b'), ('var', 'a'),
                                                ('sub', ('var', 'a'), ('var', 'b')))
                self.assertEqual(program.expected(), expected)

    def test_fixed_width_coverage_conversions_and_budget(self):
        from collections import Counter
        fixed = list(probe.unsigned_programs(probe.SEED, 0))
        self.assertEqual(Counter(p.ty for p in fixed), {'u32': 53, 'u64': 61, 'u8': 35})
        source = '\n'.join(p.source() for p in fixed)
        for origin in probe.INTEGER_TYPES:
            for target in probe.INTEGER_TYPES:
                if origin != target and ({origin, target} & {'u32', 'u64'}):
                    self.assertIn(f'({target}_from_{origin} ', source)
        for ty in probe.UNSIGNED_TYPES:
            programs = [p for p in fixed if p.ty == ty]
            sources = '\n'.join(p.source() for p in programs)
            ops = ('add', 'sub', 'mul', 'div', 'mod') if ty == 'u8' else probe.OPS
            for op in ops + probe.CMPS:
                self.assertIn(f'({ty}_{op} ', sources)
            self.assertEqual({p.iterations for p in programs}, {0, 1, 3, 4})
        first = list(probe.unsigned_programs(probe.SEED, 4))
        self.assertEqual(len(first), 161)
        self.assertEqual(first, list(probe.unsigned_programs(probe.SEED, 4)))
        self.assertNotEqual(first, list(probe.unsigned_programs(probe.SEED + 1, 4)))
        self.assertEqual(len(list(probe.positive_cases(probe.SEED, 24))), 906)
        self.assertEqual(2 * len(list(probe.malformed_cases(probe.SEED, 24))), 316)
        positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16))
        negatives = list(probe.malformed_cases(probe.SEED, 48))
        self.assertEqual(2 * (len(positives) + len(negatives)), 2336)
        new_negatives = [c for c in negatives if c.name.startswith('unsigned-')]
        self.assertEqual(len(new_negatives), 20)
        self.assertEqual(len({c.files['main.fe'] for c in new_negatives}), 20)


class FloatOracleTests(unittest.TestCase):
    def test_exact_rational_rounding_and_ties_to_even(self):
        from fractions import Fraction
        cases = [(Fraction(1, 10), 0x3dcccccd),
                 (Fraction(-1, 10), 0xbdcccccd),
                 (Fraction(1) + Fraction(1, 1 << 24), 0x3f800000),
                 (Fraction(1) + Fraction(3, 1 << 24), 0x3f800002),
                 (Fraction(16777217), 0x4b800000),
                 (Fraction(16777219), 0x4b800002),
                 (Fraction(1, 1 << 149), 1),
                 (Fraction(1, 1 << 150), 0),
                 (Fraction(3, 1 << 150), 2),
                 (Fraction(1, 1 << 126) - Fraction(1, 1 << 150), 0x00800000)]
        for ratio, bits in cases:
            with self.subTest(ratio=ratio):
                self.assertEqual(probe.round_binary32(ratio), bits)
                if ratio:
                    self.assertEqual(probe.round_binary32(-ratio), bits ^ (1 << 31))
        self.assertEqual(probe.round_binary32(0, True), 0x80000000)
        for word in probe.FLOAT_BITS + (1, 0x80000001, 0x007fffff, 0x00800000, 0x7f7fffff):
            self.assertEqual(probe.round_binary32(probe.float_ratio(word), bool(word >> 31)), word)
        with self.assertRaises(AssertionError):
            probe.float_ratio(0x7f800000)
        with self.assertRaises(AssertionError):
            probe.round_binary32(1 << 128)

    def test_arithmetic_each_operation_rounds_and_preserves_zero_sign(self):
        cases = [('add', 0x3f800000, 0x33800000, 0x3f800000),
                 ('add', 0x3f800001, 0x33800000, 0x3f800002),
                 ('sub', 0x3f800001, 0x3f800000, 0x34000000),
                 ('mul', 0x3f800001, 0x3f7ffffe, 0x3f800000),
                 ('div', 0x3f800000, 0x40400000, 0x3eaaaaab),
                 ('div', 0xbf800000, 0x40400000, 0xbeaaaaab),
                 ('add', 0x80000000, 0x80000000, 0x80000000),
                 ('add', 0x80000000, 0, 0),
                 ('sub', 0x80000000, 0, 0x80000000),
                 ('sub', 0x80000000, 0x80000000, 0),
                 ('mul', 0x80000000, 0xbf800000, 0),
                 ('div', 0, 0xbf800000, 0x80000000)]
        for op, a, b, result in cases:
            with self.subTest(op=op, a=a, b=b):
                self.assertEqual(probe.float_evaluate((op, ('bits', a), ('bits', b)), {}), result)
        # (2^24 + 1) - 2^24 rounds the inner sum first, producing +0.
        expr = ('sub', ('add', ('bits', 0x4b800000), ('bits', 0x3f800000)), ('bits', 0x4b800000))
        self.assertEqual(probe.float_evaluate(expr, {}), 0)
        # (1+2^-23)*(1-2^-23)-1 must not become a fused -2^-46.
        expr = ('sub', ('mul', ('bits', 0x3f800001), ('bits', 0x3f7ffffe)), ('bits', 0x3f800000))
        self.assertEqual(probe.float_evaluate(expr, {}), 0)
        with self.assertRaises(AssertionError):
            probe.float_evaluate(('div', ('bits', 0x3f800000), ('bits', 0)), {})
        with self.assertRaises(AssertionError):
            probe.float_evaluate(('mul', ('bits', 0x00800000), ('bits', 0x3f000000)), {})

    def test_unsupported_arithmetic_domain_is_rejected_by_oracle(self):
        for op, a, b in (('add', 1, 0x3f800000),  # subnormal input
                         ('mul', 0x00800000, 0x00800000),  # underflow to zero
                         ('mul', 0x7f7fffff, 0x40000000),  # overflow
                         ('div', 0x3f800000, 0x80000000),  # negative zero divisor
                         ('add', 0x7f800000, 0x3f800000),  # infinity
                         ('lt', 0x7fc00001, 0x3f800000)):  # NaN comparison
            with self.subTest(op=op, a=a, b=b), self.assertRaises(AssertionError):
                probe.float_evaluate((op, ('bits', a), ('bits', b)), {})

    def test_square_root_exact_and_irrational_results(self):
        # Fixed IEEE binary32 values; sqrt(2), sqrt(1+ULP), min normal,
        # max finite and signed zeros exercise midpoint rounding and exponents.
        for word, expected in ((0, 0), (0x80000000, 0x80000000),
                               (0x3f800000, 0x3f800000), (0x40800000, 0x40000000),
                               (0x41100000, 0x40400000), (0x40000000, 0x3fb504f3),
                               (0x3f800001, 0x3f800000), (0x3f7fffff, 0x3f7fffff),
                               (0x00800000, 0x20000000), (0x7f7fffff, 0x5f7fffff)):
            self.assertEqual(probe.float_sqrt(word), expected)
        with self.assertRaises(AssertionError):
            probe.float_sqrt(0xbf800000)
        with self.assertRaises(AssertionError):
            probe.float_sqrt(1)

    def test_comparison_laziness_parallel_state_and_conversions(self):
        a, b = ('var', 'a'), ('var', 'b')
        for cmp, expected in (('eq', True), ('lt', False), ('lte', True), ('gt', False), ('gte', True)):
            self.assertEqual(probe.float_evaluate((cmp, ('bits', 0x80000000), ('bits', 0)), {}), expected)
        trap = ('div', ('bits', 0x3f800000), ('bits', 0))
        expr = ('if', ('eq', ('bits', 0), ('bits', 0x80000000)), ('bits', 0x3f800001), trap)
        self.assertEqual(probe.float_evaluate(expr, {}), 0x3f800001)
        for trips, expected in ((0, 0x3f800001), (1, 0xc0200000), (3, 0xc0200000), (4, 0x3f800001)):
            p = probe.FloatProgram(0x3f800001, 0xc0200000, trips, b, a, a)
            self.assertEqual(p.expected(), probe.i32(expected))
        for ty, value, word in (('i32', 16777217, 0x4b800000),
                                ('i64', 9223372036854775807, 0x5f000000),
                                ('i64', -9223372036854775808, 0xdf000000),
                                ('u8', 255, 0x437f0000)):
            self.assertEqual(probe.float_evaluate(('from_int', ty, value), {}), word)
        for ty, word, expected in (('i32', 0x422b0000, 0x42280000),
                                   ('i64', 0xc22b0000, 0xc2280000),
                                   ('u8', 0x4380e000, 0x3f800000),
                                   ('u8', 0xc380e000, 0x437f0000)):
            self.assertEqual(probe.float_evaluate(('via_int', ty, ('bits', word)), {}), expected)
        for ty, word, value in (('i32', 0xc22b0000, -42), ('i64', 0x4f800001, 4294967808),
                                ('u8', 0x4380e000, 1), ('u8', 0xc380e000, 255)):
            self.assertEqual(probe.FloatProgram(word, 0, 0, a, b, a, ty).expected(), value)

    def test_fixed_and_generated_coverage_and_full_budget(self):
        fixed = list(probe.float_programs(probe.SEED, 0))
        self.assertEqual(len(fixed), 98)
        source = '\n'.join(p.source() for p in fixed)
        for op in probe.FLOAT_OPS + probe.CMPS + ('sqrt',):
            self.assertIn('(f32_' + op + ' ', source)
        for ty in ('i32', 'i64', 'u8'):
            self.assertIn('(f32_from_' + ty + ' ', source)
            self.assertIn('(' + ty + '_from_f32 ', source)
        first = list(probe.float_programs(probe.SEED, 16))
        self.assertEqual(first, list(probe.float_programs(probe.SEED, 16)))
        self.assertNotEqual(first, list(probe.float_programs(probe.SEED + 1, 16)))
        for seed in (probe.SEED, 0, 1, 0x9e3779b9, 0xffffffff):
            for p in probe.float_programs(seed, 16):
                p.expected()  # Unsupported arithmetic must fail, never silently skip.
        negatives = [c for c in probe.malformed_cases(probe.SEED, 0) if c.name.startswith('float-')]
        self.assertEqual(len(negatives), 9)
        self.assertEqual(len({c.files['main.fe'] for c in negatives}), 9)
        positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16))
        self.assertEqual(len(positives), 986)
        self.assertEqual(2 * (len(positives) + len(list(probe.malformed_cases(probe.SEED, 48)))), 2336)


class ModuleOracleTests(unittest.TestCase):
    def test_hand_worked_graphs_and_declaration_order(self):
        # At x=0 and salts 1/2/3/4, chain values are 1/0/3/-8;
        # the diamond shares node0 and gives 1/0/1/-2.
        for shape, expected in (('chain', -8), ('diamond', -2), ('ring', -8)):
            for reverse in (False, True):
                p = probe.ModuleProgram(shape, reverse, 0, (1, 2, 3, 4))
                self.assertEqual(p.expected(), expected)
        # The two declaration orders must not change numerical observations.
        for p in probe.module_programs(probe.SEED, 16):
            other = probe.dataclasses.replace(p, reverse=not p.reverse)
            self.assertEqual(p.expected(), other.expected())
            self.assertEqual(set(p.files()), set(other.files()))

    def test_module_corpus_diversity_mutations_and_maximum_budget(self):
        fixed = list(probe.module_programs(probe.SEED, 0))
        self.assertEqual(len(fixed), 48)
        self.assertEqual({p.shape for p in fixed}, {'chain', 'diamond', 'ring'})
        self.assertEqual({(p.shape, p.reverse, p.generic, p.value) for p in fixed},
                         {(shape, reverse, generic, value)
                          for shape in ('chain', 'diamond', 'ring')
                          for reverse in (False, True) for generic in (False, True)
                          for value in (0, 65537, -2147483648, 2147483647)})
        for p in fixed:
            other = probe.dataclasses.replace(p, generic=not p.generic)
            self.assertEqual(p.expected(), other.expected())
            self.assertEqual('identity (i32, bool)' in p.files()['node0.fe'], p.generic)
            if p.generic:
                self.assertIn('(identity bool true)', p.files()['node0.fe'])
                self.assertIn('(identity bool false)', p.files()['node1.fe'])
                self.assertIn('#if flag { 0i32 } #else { value }', p.files()['node1.fe'])
        first = list(probe.module_programs(probe.SEED, 16))
        self.assertEqual(first, list(probe.module_programs(probe.SEED, 16)))
        self.assertNotEqual(first, list(probe.module_programs(probe.SEED + 1, 16)))
        self.assertTrue(all(2 <= len(p.salts) <= 6 for p in first))
        self.assertEqual(len(list(probe.module_mutations())), 10)
        positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16, 16, 16))
        negatives = list(probe.malformed_cases(probe.SEED, 48))
        self.assertEqual(len(positives), 1002)
        self.assertEqual(2 * (len(positives) + len(negatives)), 2368)


class FlowOracleTests(unittest.TestCase):
    def test_hand_worked_values_and_trace(self):
        for form in ('call', 'tuple', 'loop'):
            self.assertEqual(probe.FlowProgram('owner', form, False, 0).expected(), -196611)
            self.assertEqual(probe.FlowProgram('owner', form, True, 0).expected(), 65537)
        self.assertEqual(probe.FlowProgram('effect', 'call', False, 65537).expected(), 196600)
        self.assertEqual(probe.FlowProgram('effect', 'tuple', True, 2147483647).expected(), -2147483644)
        self.assertEqual(probe.FlowProgram('effect', 'loop', True, 0).expected(), 91)
        self.assertEqual(probe.FlowProgram('effect', 'loop', True, 0).prefix(), 'abcabcabcd')
        self.assertEqual(probe.FlowProgram('effect', 'loop', False, 0).prefix(), 'd')
        self.assertEqual(probe.FlowProgram('effect', 'call', False, 0).prefix(), 'abed')
        self.assertEqual(probe.FlowProgram('effect', 'nested', True, 0).expected(), 10)
        self.assertEqual(probe.FlowProgram('effect', 'nested', True, 0).prefix(), 'abcbed')
        self.assertEqual(probe.FlowProgram('owner', 'effect', True, 65537).expected(), -65537)
        self.assertEqual(probe.FlowProgram('owner', 'effect', False, 0).prefix(), 'ab')

    def test_owner_observer_checks_output_counts_cleanup_and_traps(self):
        def result(report, prefix=b'bits', **kw):
            return probe.Result('exit', kw.get('code', 0), prefix + json.dumps(report).encode(),
                                kw.get('stderr', b''), 0)
        normal = dict(exit=0, allocations=2, frees=2, live=0, attempts=2)
        self.assertEqual(probe.owner_resource_result(result(normal), b'bits', 2), normal)
        for changes in ({'live': 1}, {'frees': 1}, {'allocations': 0}, {'exit': 7},
                        {'attempts': 3}, {'signal': 4}):
            with self.subTest(changes=changes), self.assertRaises(ValueError):
                probe.owner_resource_result(result(normal | changes), b'bits', 2)
        for observed in (result(normal, prefix=b'wrong'), result(normal, code=1),
                         result(normal, stderr=b'bad'), probe.Result('timeout', -9, b'', b'', 0)):
            with self.assertRaises(ValueError):
                probe.owner_resource_result(observed, b'bits', 2)
        fault = dict(signal=4, allocations=1, frees=0, live=1, attempts=2)
        self.assertEqual(probe.owner_resource_result(result(fault, prefix=b''), b'bits', 2, 2), fault)
        with self.assertRaises(ValueError):
            probe.owner_resource_result(result(fault | {'signal': 11}, prefix=b''), b'bits', 2, 2)

    def test_fixed_cross_product_and_mutation_counts(self):
        for family in ('owner', 'effect'):
            cases = list(probe.flow_programs(family))
            self.assertEqual(len(cases), 32)
            self.assertEqual(len({p.source() for p in cases}), 32)
            self.assertEqual({p.form for p in cases}, {'call', 'tuple', 'loop', 'effect' if family == 'owner' else 'nested'})
            self.assertEqual({p.flag for p in cases}, {False, True})
        cases = list(probe.flow_mutations())
        self.assertEqual(len(cases), 14)
        self.assertEqual(len({c.files['main.fe'] for c in cases}), 14)
        # Alternating stock startup selection reaches both modes per family.
        positives = list(probe.positive_cases(probe.SEED, 24))
        for family in ('owner', 'effect', 'recursion', 'rewrite', 'mixed', 'subnormal'):
            self.assertEqual({i % 2 for i, c in enumerate(positives)
                              if c[0].startswith(family + '-')}, {0, 1})


class DependencyFixtureTests(unittest.TestCase):
    def test_layout_graph_edges_order_and_startup_selection(self):
        for shape in ('chain', 'diamond', 'ring'):
            for reverse in (False, True):
                p = probe.ModuleProgram(shape, reverse, 65537, (1, 2, 3, 4))
                files = probe.dependency_files(p)
                members = json.loads(files['neco-package.json'])['workspace']['members']
                self.assertEqual(members, ['app', 'lib3', 'lib2', 'lib1', 'lib0'] if reverse
                                 else ['lib0', 'lib1', 'lib2', 'lib3', 'app'])
                for index in range(4):
                    manifest = json.loads(files[f'lib{index}/neco-package.json'])
                    expected = {f'lib{c}' for c in p.children(index)}
                    if shape == 'ring':
                        expected.add(f'lib{(index+1)%4}')
                    self.assertEqual(set(manifest['dependencies']), expected)
                self.assertNotIn('#package::node', files['app/main.fe'])
                with tempfile.TemporaryDirectory() as root:
                    for native in (False, True):
                        directory = Path(root) / str(native)
                        probe.write_case(directory, probe.Case('dependency', files), native=native)
                        manifest = json.loads((directory / 'app/neco-package.json').read_text())
                        self.assertEqual(manifest['native-link-mode'], 'libc-start' if native else 'kernel-start')
        self.assertEqual(len(list(probe.dependency_mutations())), 10)



class RecursionOracleTests(unittest.TestCase):
    def test_hand_worked_descent_return_and_specializations(self):
        cases = [
            ('direct', 0, 7, 7), ('direct', 1, 7, 23),
            ('direct', 2, 7, 73), ('direct', 5, 0, 562),
            ('mutual', 2, 7, 71), ('mutual', 3, 0, 36),
            ('direct', 1, 2147483647, 2147483647),
            ('owner', 2, 7, 73), ('owner', 0, -2147483648, -2147483648),
            ('tuple', 0, 0, -196611), ('tuple', 1, 0, 65534),
            ('tuple', 2, 0, -196612),
            ('generic', 0, 0, -1180058), ('generic', 1, 0, 458695),
            ('generic', 2, 65537, -2032039),
        ]
        for form, depth, value, expected in cases:
            with self.subTest(form=form, depth=depth, value=value):
                self.assertEqual(probe.RecursionProgram(form, depth, value).expected(), expected)
        for depth in (-1, 9):
            with self.assertRaises(AssertionError):
                probe.RecursionProgram('direct', depth, 0).expected()

    def test_fixed_cross_product_seeds_mutations_and_launch_budget(self):
        fixed = list(probe.recursion_programs(probe.SEED, 0))
        self.assertEqual(len(fixed), 80)
        self.assertEqual({(p.form, p.depth, p.value) for p in fixed},
                         {(form, depth, value)
                          for form in ('direct', 'mutual', 'tuple', 'owner', 'generic')
                          for depth in (0, 1, 2, 5)
                          for value in (0, 65537, -2147483648, 2147483647)})
        first = list(probe.recursion_programs(probe.SEED, 16))
        self.assertEqual(first, list(probe.recursion_programs(probe.SEED, 16)))
        self.assertNotEqual(first, list(probe.recursion_programs(probe.SEED + 1, 16)))
        self.assertEqual(len(first), 96)
        self.assertTrue(all(0 <= p.depth <= 8 for p in first))
        self.assertEqual(sum(p.form == 'owner' for p in first), 16)
        for p in fixed:
            if p.form == 'generic':
                for ty in ('i32', 'bool', '(i32,bool)', '(ArrayVL i32)'):
                    self.assertIn('recur ' + ty + ' ', p.source())
        mutations = list(probe.recursion_mutations())
        self.assertEqual(len(mutations), 12)
        self.assertEqual(len({c.files['main.fe'] for c in mutations}), 12)
        positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16, 16, 16, 16))
        negatives = list(probe.malformed_cases(probe.SEED, 48))
        self.assertEqual(len(positives), 1010)
        self.assertEqual(2 * (len(positives) + len(negatives)), 2384)


class SubnormalOracleTests(unittest.TestCase):
    def test_fixed_boundary_words_and_seeded_steps(self):
        first = list(probe.subnormal_programs(probe.SEED))
        second = list(probe.subnormal_programs(probe.SEED + 1))
        self.assertEqual(len(first), 32)
        self.assertEqual(first, list(probe.subnormal_programs(probe.SEED)))
        self.assertEqual(first[:24], second[:24])
        self.assertNotEqual(first[24:], second[24:])
        # In units of 2^-149: 5/2 rounds to 2 (even), 1/2 to zero,
        # (2^23-1)/2 to 2^22, and (3/2 rounded)*2 gives 4.
        expected = [0x00800000, 1, 0x00400000, 0x00400000, 2, 0,
                    0x00800000, 0x00800000, 0x3f800000, 4]
        self.assertEqual([p.expected() & 0xffffffff for p in first[:10]], expected)
        expected[8] = 1  # Negative min subnormal takes the less-than-zero branch.
        self.assertEqual([p.expected() & 0xffffffff for p in first[10:20]],
                         [word | 0x80000000 for word in expected])
        # sqrt(2^-149) is sqrt(2)*2^-75; sqrt(2^-148) is exactly 2^-74.
        self.assertEqual([p.expected() for p in first[20:23]],
                         [0x1a3504f3, 0x1a800000, 0x1ab504f3])
        self.assertEqual({p.iterations for p in first[24:]}, {1, 2, 3})
        mutations = list(probe.subnormal_mutations())
        self.assertEqual(len({c.files['main.fe'] for c in mutations}), 4)
        self.assertNotIn(first[0].source(), {c.files['main.fe'] for c in mutations})

    def test_gradual_underflow_still_rejects_out_of_scope_operations(self):
        for expr in (('div', ('bits', 1), ('bits', 0x80000000)),
                     ('sqrt', ('bits', 0x80000001)),
                     ('add', ('bits', 1), ('bits', 0x7f800000)),
                     ('mul', ('bits', 0x7f7fffff), ('bits', 0x40000000))):
            with self.subTest(expr=expr), self.assertRaises(AssertionError):
                probe.float_evaluate(expr, {}, gradual=True)


class ExceptionalFloatOracleTests(unittest.TestCase):
    def test_fixed_arithmetic_and_comparison_expectations(self):
        # Hand-derived words and classes check the oracle separately from SSE.
        cases = {
            'add-pos-below': 0x7f7fffff, 'add-pos-tie': 0x7f800000, 'add-pos-above': 0x7f800000,
            'sub-pos-tie': 0x7f800000, 'mul-pos-overflow': 0x7f800000, 'div-pos-overflow': 0x7f800000,
            'add-neg-below': 0xff7fffff, 'add-neg-tie': 0xff800000, 'add-neg-above': 0xff800000,
            'sub-neg-tie': 0xff800000, 'mul-neg-overflow': 0xff800000, 'div-neg-overflow': 0xff800000,
            'finite-over-zero-pos-pos': 0x7f800000, 'finite-over-zero-pos-neg': 0xff800000,
            'finite-over-zero-neg-pos': 0xff800000, 'finite-over-zero-neg-neg': 0x7f800000,
            'zero-over-zero-pos-pos': 'nan', 'zero-over-zero-pos-neg': 'nan',
            'zero-over-zero-neg-pos': 'nan', 'zero-over-zero-neg-neg': 'nan',
            'inf-from-loop': 0, 'inf-add-same': 0x7f800000, 'inf-add-opposite': 'nan',
            'inf-sub-same': 'nan', 'inf-sub-opposite': 0xff800000, 'inf-mul-finite': 0xff800000,
            'inf-mul-zero': 'nan', 'inf-div-inf': 'nan', 'inf-div-finite': 0x7f800000,
            'inf-div-zero': 0xff800000, 'inf-divisor': 0x80000000, 'inf-divisor-zero': 0,
            'nan-add': 'nan', 'nan-sub': 'nan', 'nan-mul': 'nan', 'nan-div': 'nan',
            'inf-order-less': 0x3f800000, 'inf-order-greater': 0xbf800000,
        }
        for side in ('left', 'right'):
            for op in ('eq', 'lt', 'lte', 'gt', 'gte'):
                cases[f'nan-{side}-{op}'] = 0x3f800000 if op in ('eq', 'lt', 'lte') else 0xbf800000
        generated = list(probe.exceptional_programs())
        self.assertEqual(len(generated), 48)
        self.assertEqual({name for name, _ in generated}, set(cases))
        for name, program in generated:
            with self.subTest(case=name):
                expected = cases[name]
                self.assertEqual(program.expected(), expected if expected == 'nan' else probe.i32(expected))

    def test_nan_observation_requires_exact_wire_format_and_class(self):
        for word in (0x7fc00000, 0xffc12345, 0x7f800001):
            with self.subTest(word=word):
                self.assertTrue(probe.matches_nan_stdout(f'{word:032b}'.encode()))
        good = b'01111111110000000000000000000000'
        for wrong in (good[1:], good + b'\n', b'+' + good[1:], good[:-1] + b'2',
                      b'0' * 32, f'{0x7f800000:032b}'.encode(), f'{0xff800000:032b}'.encode()):
            with self.subTest(wrong=wrong):
                self.assertFalse(probe.matches_nan_stdout(wrong))

    def test_scope_and_rejection_mutations(self):
        for expr in (('sqrt', ('bits', 0x80000001)),
                     ('via_int', 'i32', ('bits', 0x7f800000)),
                     ('div', ('bits', 1), ('bits', 0))):
            with self.subTest(expr=expr), self.assertRaises(AssertionError):
                probe.float_evaluate(expr, {}, exceptional=True)
        mutations = list(probe.exceptional_mutations())
        self.assertEqual(len(mutations), 4)
        self.assertEqual(len({case.files['main.fe'] for case in mutations}), 4)


class InvalidFloatOracleTests(unittest.TestCase):
    def test_sqrt_boundaries_and_chained_results(self):
        actual = {name: p.expected() for name, p in probe.sqrt_programs()}
        exact = {'positive-zero': 0, 'negative-zero': -0x80000000,
                 'positive-infinity': 0x7f800000, 'positive-subnormal': 0x1a9cc471,
                 'unordered-after-update': 0x3f800001, 'reciprocal-after-update': -0x00800000}
        self.assertEqual({k: v for k, v in actual.items() if v != 'qnan'}, exact)
        self.assertEqual({k for k, v in actual.items() if v == 'qnan'}, {
            'negative-min-subnormal', 'negative-max-subnormal', 'negative-min-normal',
            'negative-one', 'negative-max-finite', 'negative-infinity', 'positive-qnan',
            'negative-qnan', 'positive-snan', 'negative-snan',
        })

    def test_signaling_inputs_are_preserved_until_arithmetic_or_comparison(self):
        actual = {name: p.expected() for name, p in probe.snan_programs()}
        exact = {
            'positive-transport': 0x7f800001, 'negative-transport': -0x007edcbb,
        }
        for side in ('left', 'right'):
            for op in ('eq', 'lt', 'lte', 'gt', 'gte'):
                exact[op + '-' + side] = 0x3f800000 if op in ('eq', 'lt', 'lte') else -0x40800000
        self.assertEqual({k: v for k, v in actual.items() if v != 'qnan'}, exact)
        self.assertEqual({k for k, v in actual.items() if v == 'qnan'}, {
            'add-left', 'add-right', 'sub-left', 'sub-right', 'mul-left',
            'mul-right', 'div-left', 'div-right', 'both-operands',
        })
        for word in (0x7fc00000, 0xffd23456):
            self.assertTrue(probe.matches_nan_stdout(f'{word:032b}'.encode(), quiet=True))
        for word in (0x7f800001, 0xff812345, 0xff800000, 0x3f800000):
            self.assertFalse(probe.matches_nan_stdout(f'{word:032b}'.encode(), quiet=True))


class MixedOracleTests(unittest.TestCase):
    def test_hand_worked_cells_wrap_parallel_edges_and_early_exit(self):
        # These cells are hand-derived, independent of source rendering and
        # the expression oracle used by earlier homogeneous-width families.
        for trips, flag, value, state in (
            (0, False, 0, (0, 0, 0, False)),
            (1, False, 0, (0, 0, 0, True)),
            (1, True, 0, (0, 0, 17, False)),
            (2, True, 0, (17, 0, 0, True)),
            (3, True, 0, (17, 0, 0, True)),
            (4, True, 0, (17, 0, 0, True)),
            (4, False, 0, (0, 17, 34, False)),
            (1, True, -1, (-1, 1095216660479, 16, False)),
            (1, False, 9223372036854775807, (254, 9223372036854775804, 255, True)),
        ):
            with self.subTest(trips=trips, flag=flag, value=value):
                self.assertEqual(probe.MixedProgram(trips, flag, value).state(), state)
        for trips, flag, result in ((0, False, -19), (1, False, 17),
                                    (1, True, 4785074604081133),
                                    (3, True, 1114146), (4, False, 9570149208162302)):
            self.assertEqual(probe.MixedProgram(trips, flag, 0).expected(), result)

    def test_fixed_cross_product_seeded_domain_and_budget(self):
        fixed = list(probe.mixed_programs(probe.SEED, 0))
        self.assertEqual(len(fixed), 64)
        self.assertEqual({(p.iterations, p.flag, p.value) for p in fixed},
                         {(n, f, v) for n in (0, 1, 3, 4) for f in (False, True)
                          for v in (4294967551, -4294967297, -(1 << 63), (1 << 63)-1)})
        first = list(probe.mixed_programs(probe.SEED, 16))
        self.assertEqual(first, list(probe.mixed_programs(probe.SEED, 16)))
        self.assertNotEqual(first, list(probe.mixed_programs(probe.SEED + 1, 16)))
        self.assertEqual(len(first), 80)
        self.assertEqual({p.form for p in fixed}, {'flat', 'tuple'})
        for p in fixed:
            other = probe.dataclasses.replace(p, form='tuple' if p.form == 'flat' else 'flat')
            self.assertNotEqual(p.source(), other.source())
            self.assertEqual(p.expected(), other.expected())
        self.assertTrue(all(0 <= p.iterations <= 8 and -(1 << 63) <= p.value < (1 << 63)
                            for p in first))
        self.assertEqual(len(list(probe.mixed_mutations())), 12)
        self.assertEqual(len({c.files['main.fe'] for c in probe.mixed_mutations()}), 12)
        positives = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16, 16, 16, 16, 16))
        negatives = list(probe.malformed_cases(probe.SEED, 48))
        self.assertEqual(len(positives), 1018)
        self.assertEqual(2 * (len(positives) + len(negatives)) + 78, 2478)
        self.assertLessEqual(2478, probe.MAX_CHILDREN)
        # Zero seeded budget retains all fixed controls, and only its own
        # family changes when the dedicated mixed seed stream changes.
        self.assertEqual(sum(c[0].startswith('mixed-') for c in
                             probe.positive_cases(probe.SEED, 0, mixed=0)), 64)


class RewriteTests(unittest.TestCase):
    def test_hand_worked_identity_edges_and_unknown_rule(self):
        for value in (0, 1, -1, 65537, -2147483648, 2147483647):
            for rule in probe.REWRITES:
                with self.subTest(value=value, rule=rule):
                    self.assertEqual(probe.evaluate(probe.rewrite_integer(('var', 'a'), rule),
                                                    {'a': value}), value)
        with self.assertRaises(ValueError):
            probe.rewrite_integer(('lit', 0), 'invalid')

    def test_determinism_preservation_parallel_updates_and_budget(self):
        first = list(probe.rewrite_programs(probe.SEED))
        self.assertEqual(first, list(probe.rewrite_programs(probe.SEED)))
        self.assertNotEqual(first, list(probe.rewrite_programs(probe.SEED + 1)))
        self.assertEqual(len(first), 20)
        self.assertEqual({(rule, base.iterations) for rule, base, _ in first},
                         {(r, n) for r in probe.REWRITES for n in (0, 1, 3, 4)})
        for rule, base, changed in first:
            self.assertNotEqual(base.source(), changed.source())
            self.assertEqual(base.expected(), changed.expected())
            for field in ('update_a', 'update_b', 'result'):
                self.assertNotEqual(getattr(base, field), getattr(changed, field))
        self.assertEqual(len(list(probe.rewrite_mutations())), 5)
        maximum = list(probe.positive_cases(probe.SEED, 64, 24, 16, 8, 16, 16, 16, 16))
        rejects = list(probe.malformed_cases(probe.SEED, 48))
        self.assertEqual(2 * (len(maximum) + len(rejects)) + 78, 2462)

    def test_binding_initializer_shadowing_and_outer_scope(self):
        env = {'a': 7, 'b': 29, 'i': 3}
        expr = ('add', ('let', 'a', ('add', ('var', 'a'), ('var', 'b')),
                        ('sub', ('var', 'a'), ('var', 'i'))), ('var', 'a'))
        self.assertEqual(probe.evaluate(expr, env), 40)
        self.assertEqual(env, {'a': 7, 'b': 29, 'i': 3})
        self.assertIn('#let a =', probe.render(expr))

    def test_typed_interior_paths_and_all_rules(self):
        expr = ('if', ('and', ('lt', ('var', 'a'), ('var', 'b')),
                       ('not', ('lit', False))),
                ('add', ('var', 'a'), ('lit', 2147483647)),
                ('sub', ('var', 'b'), ('var', 'a')))
        paths = list(probe.integer_paths(expr))
        self.assertNotIn((1,), paths)
        self.assertNotIn((1, 1), paths)
        self.assertNotIn((1, 2, 1), paths)
        self.assertIn((1, 1, 1), paths)
        self.assertIn((2, 2), paths)
        for a, b in ((0, 1), (1, 0), (-2147483648, 2147483647)):
            env = {'a': a, 'b': b}
            for path in paths:
                for rule in probe.REWRITES:
                    changed = probe.rewrite_at(expr, path, rule)
                    self.assertEqual(probe.evaluate(changed, env), probe.evaluate(expr, env))

    def test_broken_mutator_is_not_a_new_oracle(self):
        with patch.object(probe, 'rewrite_integer', return_value=('lit', 123)):
            with self.assertRaisesRegex(ValueError, 'changed oracle semantics'):
                list(probe.rewrite_programs(probe.SEED))


class ContainmentTests(unittest.TestCase):
    def run_child(self, source, **options):
        with tempfile.TemporaryDirectory() as directory:
            return probe.Budget(seconds=5).run([sys.executable, '-c', source], directory, **options)

    def test_both_pipes_and_nonzero_status(self):
        result = self.run_child('import os; os.write(1,b"out"); os.write(2,b"err"); raise SystemExit(7)')
        self.assertEqual((result.kind, result.returncode, result.stdout, result.stderr),
                         ('exit', 7, b'out', b'err'))
        self.assertEqual(probe.classify(result, 'compile'), 'compiler-abnormal')
        rejected = probe.Result('exit', 1, b'', b'diagnostic', 0)
        self.assertEqual(probe.classify(rejected, 'compile'), 'rejected')
        self.assertEqual(probe.classify(result, 'run'), 'runtime-fault')

    def test_output_limit_combines_streams(self):
        result = self.run_child('import os\nwhile True:\n os.write(1,b"x"*1024); os.write(2,b"y"*1024)',
                                output_limit=100)
        self.assertEqual(result.kind, 'output-limit')
        self.assertEqual(len(result.stdout) + len(result.stderr), 100)
        self.assertLess(result.returncode, 0)

    def test_timeout_reaps_child_even_after_pipes_close(self):
        result = self.run_child('import os,time; print(os.getpid(),flush=True); os.close(1); os.close(2); time.sleep(30)',
                                timeout=0.2)
        self.assertEqual(result.kind, 'timeout')
        self.assertLess(result.seconds, 3)
        pid = int(result.stdout)
        # wait() has consumed the child's status: it is neither alive nor zombie.
        with self.assertRaises(ProcessLookupError):
            os.kill(pid, 0)
        with self.assertRaises(ChildProcessError):
            os.waitpid(pid, os.WNOHANG)

    def test_descendant_holding_pipes_cannot_escape_timeout(self):
        result = self.run_child('import os,time\nprint(os.getpid(),flush=True)\nif os.fork()==0:\n print(os.getpid(),flush=True); time.sleep(30)\nelse:\n os._exit(0)',
                                timeout=0.2)
        self.assertEqual(result.kind, 'timeout')
        self.assertLess(result.seconds, 3)
        leader, descendant = map(int, result.stdout.splitlines())
        with self.assertRaises(ProcessLookupError):
            os.kill(leader, 0)
        with self.assertRaises(ChildProcessError):
            os.waitpid(leader, os.WNOHANG)
        # An orphan can remain a zombie until the host reaper runs. A zombie
        # has terminated; a sleeping/running descendant would expose a leak.
        # Wait briefly for SIGKILL delivery, never for host orphan reaping.
        import time
        deadline = time.monotonic() + 1
        while True:
            try:
                state = Path(f'/proc/{descendant}/stat').read_text().rsplit(')', 1)[1].split()[0]
            except FileNotFoundError:
                break
            if state == 'Z':
                break
            self.assertLess(time.monotonic(), deadline, f'descendant still active: {state}')
            time.sleep(0.01)

    def test_total_process_and_wall_budget(self):
        budget = probe.Budget(processes=1, seconds=5)
        with tempfile.TemporaryDirectory() as directory:
            budget.run([sys.executable, '-c', 'pass'], directory)
            with self.assertRaisesRegex(RuntimeError, 'budget'):
                budget.run([sys.executable, '-c', 'pass'], directory)
        budget = probe.Budget(processes=10, seconds=0)
        with self.assertRaisesRegex(RuntimeError, 'budget'):
            budget.run([sys.executable, '-c', 'pass'], '.')
        self.assertEqual(budget.used, 0)

    def test_signal_and_panic_are_not_expected_rejections(self):
        result = self.run_child('import os,signal; os.kill(os.getpid(),signal.SIGTERM)')
        self.assertEqual(probe.classify(result, 'compile'), 'compiler-abnormal')
        self.assertEqual(probe.classify(result, 'run'), 'runtime-fault')
        panic = probe.Result('exit', 101, b'', b"thread 'main' panicked at here", 0)
        self.assertEqual(probe.classify(panic, 'compile'), 'compiler-abnormal')


class ObservationTests(unittest.TestCase):
    def simulated_probe(self, mode, trace_owners=False, mixed=8):
        with tempfile.TemporaryDirectory() as root:
            root = Path(root)
            compiler = root / 'compiler'
            compiler.write_bytes(b'fixed fake compiler')
            work = root / 'work'
            work.mkdir()

            positives = {}
            asts = {}
            nan_cases = {}
            for label, _, value, ast in probe.positive_cases(probe.SEED, 0, mixed=mixed):
                bits = ast.get('bits', 32) if ast else 32
                if value in ('nan', 'qnan'):
                    nan_cases[label] = value
                    value = 0xffc12345
                stdout = f'{value & ((1 << bits) - 1):0{bits}b}'.encode()
                if ast and ast.get('stdout_prefix'):
                    stdout = ast['stdout_prefix'].encode() + stdout
                if label == 'unicode-escaped-string':
                    stdout = '猫\n'.encode() + stdout
                positives[label] = (stdout, bits)
                asts[label] = ast

            def run_child(budget, argv, cwd, **options):
                budget.used += 1
                if len(argv) > 1 and argv[1] == 'build':
                    case = Path(argv[2]).name
                    artifact = Path(argv[4])
                    if case in positives:
                        if mode == 'all-reject' or (
                                mode == 'structure-reject' and case.startswith('structure-')) or (
                                mode == 'wide-reject' and case.startswith('wide-')) or (
                                mode == 'unsigned-reject' and case.startswith('unsigned-')) or (
                                mode == 'u8-reject' and case.startswith('unsigned-u8-')) or (
                                mode == 'u32-reject' and case.startswith('unsigned-u32-')) or (
                                mode == 'u64-reject' and case.startswith('unsigned-u64-')) or (
                                mode == 'float-reject' and case.startswith('float-')) or (
                                mode == 'module-reject' and case.startswith('module-')) or (
                                mode == 'dependency-reject' and case.startswith('dependency-')) or (
                                mode == 'owner-reject' and case.startswith('owner-')) or (
                                mode == 'effect-reject' and case.startswith('effect-')) or (
                                mode == 'recursion-reject' and case.startswith('recursion-')) or (
                                mode == 'rewrite-reject' and case.startswith('rewrite-')) or (
                                mode == 'mixed-reject' and case.startswith('mixed-')) or (
                                mode == 'subnormal-reject' and case.startswith('subnormal-')) or (
                                mode == 'exceptional-reject' and case.startswith('exceptional-')) or (
                                mode == 'sqrt-reject' and case.startswith('sqrt-')) or (
                                mode == 'snan-reject' and case.startswith('snan-')):
                            return probe.Result('exit', 1, b'', b'rejected', 0)
                        if any(case.startswith(family + '-') and mode == family + '-compile-timeout'
                               for family in ('recursion', 'mixed')):
                            return probe.Result('timeout', -9, b'', b'', 0)
                        if mode != 'no-artifact' and not any(mode == family + '-no-artifact' and case.startswith(family + '-')
                                                               for family in ('recursion', 'mixed')):
                            artifact.write_bytes(b'\x7fELF')
                        return probe.Result('exit', 0, b'', b'', 0)
                    mutation = case.split('-', 2)[2]
                    if artifact.exists() and (mode == 'stale-replaced' or (
                            mode == 'wide-stale-replaced' and '-wide-' in case) or (
                            mode == 'unsigned-stale-replaced' and '-unsigned-' in case) or (
                            mode == 'float-stale-replaced' and '-float-' in case) or (
                            mode == 'module-stale-replaced' and '-module-' in case) or (
                            mode == 'dependency-stale-replaced' and '-dependency-' in case) or (
                            mode == 'owner-stale-replaced' and '-owner-' in case) or (
                            mode == 'effect-stale-replaced' and '-effect-' in case) or (
                            mode == 'recursion-stale-replaced' and '-recursion-' in case) or (
                            mode == 'rewrite-stale-replaced' and '-rewrite-' in case) or (
                            mode == 'mixed-stale-replaced' and '-mixed-' in case) or (
                            mode == 'subnormal-stale-replaced' and '-subnormal-' in case) or (
                            mode == 'exceptional-stale-replaced' and '-exceptional-' in case) or (
                            mode == 'sqrt-stale-replaced' and mutation.startswith('sqrt-')) or (
                            mode == 'snan-stale-replaced' and mutation.startswith('snan-'))):
                        artifact.write_bytes(b'replaced old artifact')
                    if (mode == 'wide-side-artifact' and '-wide-' in case) or (
                            mode == 'unsigned-side-artifact' and '-unsigned-' in case) or (
                            mode == 'float-side-artifact' and '-float-' in case) or (
                            mode == 'module-side-artifact' and '-module-' in case) or (
                            mode == 'dependency-side-artifact' and '-dependency-' in case) or (
                            mode == 'owner-side-artifact' and '-owner-' in case) or (
                            mode == 'effect-side-artifact' and '-effect-' in case) or (
                            mode == 'recursion-side-artifact' and '-recursion-' in case) or (
                            mode == 'rewrite-side-artifact' and '-rewrite-' in case) or (
                            mode == 'mixed-side-artifact' and '-mixed-' in case) or (
                            mode == 'subnormal-side-artifact' and '-subnormal-' in case) or (
                            mode == 'exceptional-side-artifact' and '-exceptional-' in case) or (
                            mode == 'sqrt-side-artifact' and mutation.startswith('sqrt-')) or (
                            mode == 'snan-side-artifact' and mutation.startswith('snan-')):
                        (artifact.parent / 'unexpected.ptx').write_bytes(b'published despite rejection')
                    return probe.Result('exit', 1, b'', b'rejected', 0)
                if len(argv) > 2 and str(argv[2]).endswith('owned-memory/trace.py'):
                    label = Path(argv[3]).parent.name
                    site, live = int(argv[4]), int(argv[5])
                    stdout = positives[label][0]
                    if live:
                        return probe.Result('exit', 1, b'', b'unexpected live allocations on normal exit', 0)
                    allocations = ((1 if asts[label]['form'] == 'owner' else 2) if label.startswith('recursion-') else
                                   3 if asts[label]['form'] == 'effect' else 2)
                    observation = (dict(signal=4, allocations=site-1, frees=0, live=site-1, attempts=site)
                                   if site else dict(exit=0, allocations=allocations, frees=allocations,
                                                     live=0, attempts=allocations))
                    if label.startswith('recursion-'):
                        if mode == 'recursion-trace-live':
                            observation['live'] = 1
                        if mode == 'recursion-trace-free':
                            observation['frees'] = 0
                        if mode == 'recursion-trace-output':
                            stdout = b'wrong'
                        if mode == 'recursion-trace-fault' and site:
                            observation['signal'] = 11
                    return probe.Result('exit', 0, (b'' if site else stdout) + json.dumps(observation).encode() + b'\n', b'', 0)
                label = Path(argv[0]).parent.name
                stdout, bits = positives[label]
                if mode == 'wrong-result' and bits == 32 and label.startswith('valid-'):
                    # Change bit 16 only, preserving the low process status byte.
                    stdout = f'{int(stdout, 2) ^ (1 << 16):032b}'.encode()
                if mode == 'wide-high-bit' and label.startswith('wide-'):
                    stdout = f'{int(stdout, 2) ^ (1 << 40):064b}'.encode()
                if mode == 'wide-truncated' and label.startswith('wide-'):
                    stdout = stdout[-32:]
                if mode == 'unsigned-high-bit' and label.startswith('unsigned-'):
                    bit = 40 if bits == 64 else 16 if bits == 32 else 7
                    stdout = f'{int(stdout, 2) ^ (1 << bit):0{bits}b}'.encode()
                if mode == 'unsigned-truncated' and label.startswith('unsigned-'):
                    stdout = stdout[-(bits // 2):]
                if mode == 'float-mantissa' and label.startswith('float-'):
                    stdout = f'{int(stdout, 2) ^ 1:0{bits}b}'.encode()
                if mode == 'float-sign' and label.startswith('float-'):
                    stdout = f'{int(stdout, 2) ^ (1 << (bits - 1)):0{bits}b}'.encode()
                if mode == 'float-truncated' and label.startswith('float-'):
                    stdout = stdout[-16:]
                if mode == 'module-high-bit' and label.startswith('module-'):
                    stdout = f'{int(stdout, 2) ^ (1 << 16):032b}'.encode()
                if mode == 'module-truncated' and label.startswith('module-'):
                    stdout = stdout[-8:]
                if mode == 'dependency-high-bit' and label.startswith('dependency-'):
                    stdout = f'{int(stdout, 2) ^ (1 << 16):032b}'.encode()
                if mode == 'dependency-truncated' and label.startswith('dependency-'):
                    stdout = stdout[-8:]
                for family in ('owner', 'effect', 'recursion', 'rewrite', 'mixed',
                               'subnormal', 'exceptional', 'sqrt', 'snan'):
                    if not label.startswith(family + '-'):
                        continue
                    if mode == family + '-high-bit' and label not in nan_cases:
                        bit = {'mixed': 40, 'subnormal': 0, 'exceptional': 31}.get(family, 16)
                        stdout = stdout[:-bits] + f'{int(stdout[-bits:], 2) ^ (1 << bit):0{bits}b}'.encode()
                    if mode == family + '-truncated':
                        stdout = stdout[:-1]
                    if mode == family + '-exit':
                        return probe.Result('exit', 7, stdout, b'', 0)
                if nan_cases.get(label) == 'qnan' and mode == 'quiet-nan-signaling':
                    stdout = f'{0x7f800001:032b}'.encode()
                if nan_cases.get(label) == 'nan':
                    if mode == 'exceptional-nan-infinity':
                        stdout = f'{0xff800000:032b}'.encode()
                    if mode == 'exceptional-nan-finite':
                        stdout = f'{0x7f7fffff:032b}'.encode()
                    if mode == 'exceptional-nan-invalid-bytes':
                        stdout = stdout[:-1] + b'2'
                    if mode == 'exceptional-nan-stderr':
                        return probe.Result('exit', 0, stdout, b'unexpected', 0)
                if any(mode == family + '-runtime-timeout' and label.startswith(family + '-')
                       for family in ('recursion', 'mixed')):
                    return probe.Result('timeout', -9, stdout, b'', 0)
                if mode == 'mixed-stderr' and label.startswith('mixed-'):
                    return probe.Result('exit', 0, stdout, b'unexpected', 0)
                if mode == 'effect-reordered' and label.startswith('effect-'):
                    stdout = stdout.replace(b'ab', b'ba')
                if mode == 'effect-duplicated' and label.startswith('effect-'):
                    stdout = b'd' + stdout
                if mode == 'effect-stderr' and label.startswith('effect-'):
                    return probe.Result('exit', 0, stdout, b'unexpected', 0)
                return probe.Result('exit', 0, stdout, b'', 0)

            actual_positive_cases = probe.positive_cases
            def generated_cases(*args, **kwargs):
                for case in actual_positive_cases(*args, **kwargs):
                    if ((mode == 'u64-omitted' and case[0].startswith('unsigned-u64-')) or
                            (mode == 'float-omitted' and case[0].startswith('float-')) or
                            (mode == 'module-omitted' and case[0].startswith('module-')) or
                            (mode == 'dependency-omitted' and case[0].startswith('dependency-')) or
                            (mode == 'owner-omitted' and case[0].startswith('owner-')) or
                            (mode == 'effect-omitted' and case[0].startswith('effect-')) or
                            (mode == 'recursion-omitted' and case[0].startswith('recursion-')) or (
                            mode == 'rewrite-omitted' and case[0].startswith('rewrite-')) or (
                            mode == 'mixed-omitted' and case[0].startswith('mixed-')) or (
                            mode == 'subnormal-omitted' and case[0].startswith('subnormal-')) or (
                            mode == 'exceptional-omitted' and case[0].startswith('exceptional-')) or (
                            mode == 'sqrt-omitted' and case[0].startswith('sqrt-')) or (
                            mode == 'snan-omitted' and case[0].startswith('snan-'))):
                        continue
                    yield case
            output = io.StringIO()
            with patch.object(probe, 'positive_cases', generated_cases), \
                    patch.object(probe.Budget, 'run', run_child), \
                    patch.object(probe.tempfile, 'mkdtemp', return_value=str(work)), \
                    contextlib.redirect_stdout(output):
                status = probe.run(compiler, probe.SEED, 0, 0, False, 'test-fake', trace_owners=trace_owners, mixed=mixed)
            return status, json.loads(output.getvalue())

    def test_flow_families_require_all_observations(self):
        for family, rejects in (('owner', 20), ('effect', 8), ('recursion', 24), ('rewrite', 10),
                                ('mixed', 24), ('subnormal', 8), ('exceptional', 8),
                                ('sqrt', 4), ('snan', 4)):
            for suffix in ('reject', 'omitted', 'high-bit', 'truncated', 'exit',
                           'stale-replaced', 'side-artifact'):
                with self.subTest(family=family, suffix=suffix):
                    status, report = self.simulated_probe(family + '-' + suffix)
                    self.assertEqual(status, 1)
                    self.assertEqual(report['module_compared'], 56)
                    reasons = {f['reason'] for f in report['failures']}
                    expected = {'reject': 'coverage', 'omitted': 'coverage',
                                'high-bit': 'oracle-mismatch', 'truncated': 'oracle-mismatch',
                                'exit': 'runtime-fault', 'stale-replaced': 'rejected-artifact-publication',
                                'side-artifact': 'rejected-side-artifact'}[suffix]
                    if expected == 'coverage':
                        self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))
                    else:
                        self.assertIn(expected, reasons)
                        self.assertEqual(report[family + '_rejected'], rejects)

    def test_exceptional_nan_results_cannot_be_infinity_finite_or_malformed(self):
        for mode in ('infinity', 'finite', 'invalid-bytes', 'stderr'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe('exceptional-nan-' + mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['exceptional_compared'], 48)
                self.assertEqual(len(report['failures']), 12)
                self.assertTrue(all(f['case'].startswith('exceptional-') and
                                    f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_invalid_arithmetic_cannot_pass_through_signaling_nan(self):
        status, report = self.simulated_probe('quiet-nan-signaling')
        self.assertEqual(status, 1)
        self.assertEqual(len(report['failures']), 19)
        self.assertTrue(all(f['case'].startswith(('sqrt-', 'snan-')) and
                            f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_mixed_zero_odd_and_maximum_seeded_counts(self):
        for count in (0, 1, 3, 16):
            with self.subTest(count=count):
                status, report = self.simulated_probe('correct', mixed=count)
                self.assertEqual(status, 0, report['failures'])
                for form, expected in (('flat', 32 + (count + 1) // 2),
                                       ('tuple', 32 + count // 2)):
                    self.assertEqual(report['mixed_' + form]['compared'], expected)
                self.assertEqual(report['mixed_compared'], 64 + count)
                self.assertEqual(report['mixed_rejected'], 24)

    def test_mixed_missing_form_and_process_failures_are_not_success(self):
        actual = probe.mixed_programs
        def only_flat(*args):
            for program in actual(*args):
                yield probe.dataclasses.replace(program, form='flat')
        with patch.object(probe, 'mixed_programs', only_flat):
            status, report = self.simulated_probe('correct')
        self.assertEqual(status, 1)
        self.assertEqual(report['mixed_compared'], 72)
        self.assertEqual(report['mixed_tuple']['compared'], 0)
        self.assertTrue(any('mixed tuple:' in f['reason'] for f in report['failures']))
        for suffix, reason in (('compile-timeout', 'compile-timeout'),
                               ('runtime-timeout', 'run-timeout'),
                               ('no-artifact', 'accepted-without-new-ELF'),
                               ('stderr', 'oracle-mismatch')):
            with self.subTest(suffix=suffix):
                status, report = self.simulated_probe('mixed-' + suffix)
                self.assertEqual(status, 1)
                self.assertIn(reason, {f['reason'] for f in report['failures']})
                self.assertEqual(report['module_compared'], 56)

    def test_recursive_owner_observer_is_not_vacuous(self):
        status, report = self.simulated_probe('correct', trace_owners=True)
        self.assertEqual(status, 0, report['failures'])
        self.assertEqual((report['owner_resource_checks'], report['owner_injection_checks'],
                          report['owner_observer_negative_checks']), (32, 5, 1))
        self.assertEqual((report['recursion_resource_checks'], report['recursion_injection_checks'],
                          report['recursion_observer_negative_checks']), (32, 6, 2))
        for mode in ('recursion-trace-live', 'recursion-trace-free',
                     'recursion-trace-output', 'recursion-trace-fault'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode, trace_owners=True)
                self.assertEqual(status, 1)
                self.assertEqual(report['recursion_compared'], 88)
                self.assertEqual(report['owner_resource_checks'], 32)
                self.assertTrue(any(f['case'].startswith('recursion-') and
                                    f['reason'].startswith('owner-resource:') for f in report['failures']))

    def test_recursion_timeout_and_missing_artifact_classifications(self):
        for mode, reason in (('recursion-compile-timeout', 'compile-timeout'),
                             ('recursion-runtime-timeout', 'run-timeout'),
                             ('recursion-no-artifact', 'accepted-without-new-ELF')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['owner_compared'], 32)
                self.assertEqual(report['recursion_rejected'], 24)
                self.assertTrue(any(f['reason'] == reason for f in report['failures']))
                self.assertTrue(all(f['reason'] != 'compiler-abnormal' for f in report['failures']))

    def test_effect_sequence_is_exact_and_stderr_is_empty(self):
        for mode in ('effect-reordered', 'effect-duplicated', 'effect-stderr'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['effect_compared'], 32)
                self.assertTrue(any(f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_dependency_rejection_or_omission_cannot_hide_behind_module_success(self):
        for mode in ('dependency-reject', 'dependency-omitted'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['dependency_accepted'], 0)
                self.assertEqual(report['module_compared'], 56)
                self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_dependency_full_word_and_publication_are_observed(self):
        for mode, reason in (('dependency-high-bit', 'oracle-mismatch'),
                             ('dependency-truncated', 'oracle-mismatch'),
                             ('dependency-stale-replaced', 'rejected-artifact-publication'),
                             ('dependency-side-artifact', 'rejected-side-artifact')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['dependency_compared'], 56)
                self.assertEqual(report['dependency_rejected'], 20)
                self.assertTrue(any('dependency-' in f['case'] and f['reason'] == reason
                                    for f in report['failures']))

    def test_module_rejection_or_omission_cannot_hide_behind_legacy_success(self):
        for mode in ('module-reject', 'module-omitted'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['module_accepted'], 0)
                self.assertEqual(report['float_compared'], 106)
                self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_module_full_word_and_publication_are_observed(self):
        for mode, reason in (('module-high-bit', 'oracle-mismatch'),
                             ('module-truncated', 'oracle-mismatch'),
                             ('module-stale-replaced', 'rejected-artifact-publication'),
                             ('module-side-artifact', 'rejected-side-artifact')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['module_compared'], 56)
                self.assertEqual(report['module_rejected'], 20)
                self.assertTrue(any('module-' in f['case'] and f['reason'] == reason
                                    for f in report['failures']))

    def test_float_failure_cannot_hide_behind_integer_success(self):
        for mode in ('float-reject', 'float-omitted'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['float_accepted'], 0)
                self.assertEqual(report['unsigned_compared'], 161)
                self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_float_mantissa_sign_and_full_word_are_observed(self):
        for mode in ('float-mantissa', 'float-sign', 'float-truncated'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['float_compared'], 106)
                self.assertEqual(len(report['failures']), 106)
                self.assertTrue(all(f['case'].startswith('float-') and
                                    f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_float_negative_publication_is_observed(self):
        for mode, reason in (('float-stale-replaced', 'rejected-artifact-publication'),
                             ('float-side-artifact', 'rejected-side-artifact')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['float_rejected'], 18)
                self.assertTrue(any('-float-' in f['case'] and f['reason'] == reason for f in report['failures']))

    def test_correct_results_and_publication_pass(self):
        status, report = self.simulated_probe('correct')
        self.assertEqual(status, 0, report['failures'])
        self.assertEqual(report['wide_generated'], 75)
        self.assertEqual(report['wide_compared'], 75)
        self.assertEqual(report['wide_rejected'], 16)
        self.assertEqual(report['wide_reject_attempts'], 16)
        self.assertEqual(report['float_generated'], 106)
        self.assertEqual(report['float_compared'], 106)
        self.assertEqual(report['float_rejected'], 18)
        self.assertEqual(report['module_compared'], 56)
        self.assertEqual(report['module_rejected'], 20)
        self.assertEqual(report['dependency_compared'], 56)
        self.assertEqual(report['dependency_rejected'], 20)
        self.assertEqual(report['owner_compared'], 32)
        self.assertEqual(report['owner_rejected'], 20)
        self.assertEqual(report['effect_compared'], 32)
        self.assertEqual(report['effect_rejected'], 8)
        self.assertEqual(report['recursion_compared'], 88)
        self.assertEqual(report['recursion_rejected'], 24)
        self.assertEqual(report['exceptional_compared'], 48)
        self.assertEqual(report['exceptional_rejected'], 8)
        for family, count in (('sqrt', 16), ('snan', 21)):
            self.assertEqual(report[family + '_compared'], count)
            self.assertEqual(report[family + '_rejected'], 4)

    def test_unsigned_width_rejection_cannot_hide_behind_old_success(self):
        for mode in ('unsigned-reject', 'u32-reject', 'u64-reject', 'u8-reject', 'u64-omitted'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['wide_compared'], 75)
                self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))
                if mode != 'unsigned-reject':
                    self.assertEqual(report[mode.split('-')[0]]['accepted'], 0)

    def test_unsigned_bits_and_serialized_width_are_observed(self):
        for mode in ('unsigned-high-bit', 'unsigned-truncated'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['unsigned_compared'], 161)
                self.assertEqual(len(report['failures']), 161)
                self.assertTrue(all(f['case'].startswith('unsigned-') and
                                    f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_unsigned_negatives_preserve_artifacts_and_side_outputs(self):
        for mode, reason in (('unsigned-stale-replaced', 'rejected-artifact-publication'),
                             ('unsigned-side-artifact', 'rejected-side-artifact')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['unsigned_rejected'], 40)
                self.assertTrue(any('-unsigned-' in f['case'] and f['reason'] == reason
                                    for f in report['failures']))

    def test_wide_rejection_cannot_hide_behind_i32_success(self):
        status, report = self.simulated_probe('wide-reject')
        self.assertEqual(status, 1)
        self.assertEqual(report['wide_generated'], 75)
        self.assertEqual(report['wide_accepted'], 0)
        self.assertEqual(report['structure_compared'], 21)
        self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_i64_high_word_and_output_length_are_observed(self):
        for mode in ('wide-high-bit', 'wide-truncated'):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['wide_compared'], 75)
                self.assertEqual(len(report['failures']), 75)
                self.assertTrue(all(f['case'].startswith('wide-') and
                                    f['reason'] == 'oracle-mismatch'
                                    for f in report['failures']))

    def test_wide_rejection_preserves_artifacts_and_has_no_side_outputs(self):
        for mode, reason in (('wide-stale-replaced', 'rejected-artifact-publication'),
                             ('wide-side-artifact', 'rejected-side-artifact')):
            with self.subTest(mode=mode):
                status, report = self.simulated_probe(mode)
                self.assertEqual(status, 1)
                self.assertEqual(report['wide_rejected'], 16)
                self.assertTrue(any('-wide-' in f['case'] and f['reason'] == reason
                                    for f in report['failures']))

    def test_all_reject_is_not_a_generator_success(self):
        status, report = self.simulated_probe('all-reject')
        self.assertEqual(status, 1)
        self.assertEqual(report['accepted'], 0)
        self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_success_status_without_artifact_never_executes(self):
        status, report = self.simulated_probe('no-artifact')
        self.assertEqual(status, 1)
        self.assertGreater(report['accepted'], 0)
        self.assertEqual(report['executed'], 0)
        self.assertTrue(any(f['reason'] == 'accepted-without-new-ELF' for f in report['failures']))

    def test_structural_rejection_cannot_hide_behind_old_positive_coverage(self):
        status, report = self.simulated_probe('structure-reject')
        self.assertEqual(status, 1)
        self.assertEqual(report['structure_generated'], 21)
        self.assertEqual(report['structure_accepted'], 0)
        self.assertGreater(report['accepted'], 0)
        self.assertTrue(any(f['case'] == 'coverage' for f in report['failures']))

    def test_high_bit_mismatch_is_observed(self):
        status, report = self.simulated_probe('wrong-result')
        self.assertEqual(status, 1)
        self.assertEqual(report['compared'], report['generated'])
        self.assertTrue(any(f['reason'] == 'oracle-mismatch' for f in report['failures']))

    def test_rejection_must_preserve_existing_artifact(self):
        status, report = self.simulated_probe('stale-replaced')
        self.assertEqual(status, 1)
        self.assertTrue(any(f['reason'] == 'rejected-artifact-publication' for f in report['failures']))


if __name__ == '__main__':
    unittest.main()
