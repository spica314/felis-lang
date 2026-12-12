# Formatting Felis source

Use the existing `neco-rs` binary (also called neco):

```sh
neco-rs fmt
neco-rs fmt path/to/package-or-workspace
neco-rs fmt path/to/package-or-workspace --check
neco-rs fmt --help
```

From this repository's `felis-lang/` directory, the equivalent is
`cargo run --offline -p neco-rs -- fmt <root> [--check]`.
With no root, fmt searches cwd and its ancestors for the nearest
`neco-package.json`. Within a workspace member this selects that package;
selecting the workspace selects **all declared members**, including non-default
members. Individual source-file arguments are not supported.

Targets include every `.fe` file recursively under each selected package's
`src`, including unreachable work in progress, all declared library, binary and
test entrypoints (even outside `src`), and their modules. Manifest parsing and
module paths use the compiler's existing rules. Dependencies are not selected
automatically. `.local`, `.neco`, `target`, `build`, `.git` and `.sagitta4`
directories and implicit symlink entries are excluded from recursion. Explicit
roots, members, manifests, entrypoints or modules through symlinks are errors,
including dangling links and links within the selected root. An explicitly
listed source in an excluded directory is an error rather than a silent skip.
Paths are deduplicated and reported in sorted order.

`--check` prints `would format <path>` for differing files and creates no files
or directories. Normal mode prints `formatted <path>` after each replacement.
Exit codes for fmt are 0 for success, 1 for unformatted input in check mode, and
2 for argument, syntax, preservation or IO errors. Errors take precedence over
check differences. Other subcommands retain their existing exit-code behavior.
No type checking, name resolution, code generation, model data, GPU or network
is required. Syntactically valid unresolved names can be formatted; invalid or
incomplete source is rejected, including unreachable invalid `src` files.

## Initial layout

The layout uses delimiter groups, function-type arrow chains, and AST-confirmed
application and loop-state boundaries. Nonempty
brace groups normally expand with four spaces per nesting level. Empty groups
stay compact. A parser-recognized block containing no statements and a single
compact tail expression stays on one line if it fits, with a space inside each
brace: `#fn identity : (x : i32) -> i32 { x }`. Simple tails include literals,
paths, tuples/groups, applications and field/method access whose children are
also compact. A nested statement-free block with one compact tail, or an if
expression whose condition and every branch have compact tails (including
else-if), is compact too.
The same rule applies to function/theorem bodies, if branches and standalone
expression blocks. Single-line block comments can remain inside a compact
block when they already share a source line with their neighbours, including
the closing brace. Standalone comments, line comments and comments containing
CR or LF keep the block expanded; comment bytes and their line attachment are
preserved. Statements, struct literals, match/loop and type-binding expressions
remain expanded, even when short. For example:

```felis
#fn choose : () { /* choice */ #if condition { { first } } #else { second } }
```

Declaration fields/constructors and match-arm braces are not expression blocks.
If a compact candidate would exceed the line target, its opening brace stays
on the header and its body expands onto indented lines. Width decisions include
attached field/method suffixes and a following comma, semicolon or arrow.
Square generic arguments retain their independent application continuation rule.

Semicolons end lines; commas separate lines in expanded lists/brace groups, while forall binder commas remain within the expression. Parentheses
and square brackets stay flat when they fit, otherwise expand. Long sequences
wrap between syntax units with one additional continuation indent.

An overflowing application keeps its callee on the current line when that
callee fits, then places each complete argument on a separate line with one
continuation indent. Paths, field/method suffixes and attached numeric suffixes
stay with their argument. Square-bracket generic arguments use the same rule;
the bracket contents can independently expand. Nested parenthesized calls get
their own continuation indent. Short applications stay flat. For example:

```felis
#let result = assemble_response
    first_argument_with_descriptive_name
    second_argument_with_descriptive_name
    (nested_call first second);
```

Layout candidates must match actual application nodes in the source AST.
Declaration binder lists are not treated as calls. Applications in function-type
domains/results use the same argument rule within the arrow chain.
Unparenthesized compound arguments (blocks, struct literals and control-flow
terms) own their header/body indentation. In an expanded call their headers
start at the argument continuation indent, their bodies indent one level more,
and their closing braces align with that argument, followed by the next complete
argument on its own continuation line. The real source AST decides whether a
brace belongs to an argument or terminates a declaration header. Compound
callees (blocks and control-flow terms) retain their own header/body layout;
following arguments use one continuation indent from that callee. Loop callee
headers retain the state-group layout described below.

Match arms use their ranges in the source AST, including block results with no
comma. A fitting arm keeps its pattern, optional guard, `=>` and complete result
on one line. An overflowing arm or a multiline result breaks after `=>` and
places the whole result one level deeper than the pattern. Nested calls,
blocks, struct literals and control flow then own their layout at that result
indent. If the pattern plus guard header itself overflows, the `#if` guard moves
to one continuation indent; overflowing guard calls use the usual complete
argument rule. The `=>` stays with the final guard unit. Comments following
`=>` on its source line stay attached to it; standalone result comments keep
their own lines. Each following arm starts at the pattern indent, including
after block results that omit the comma. Commas count toward the width target.

Struct literal fields also use the original AST to distinguish their braces
from declaration fields and ordinary blocks. A fitting `name = value,` stays on
one line. An overflowing field or a multiline value breaks after `=` and puts
the complete value one level deeper than the field name. Calls, nested literals,
blocks, control flow and types then use their own layout at that value indent;
the next field returns to the field-name indent. The comma counts toward the
width target, including when the final field has no trailing comma. Comments
on the source line after `=` stay attached to it, while standalone comments and
the value use the value indent. Inline block comments keep fitting fields flat.
For example:

```felis
Record {
    short = 1i32,
    nested =
        Other {
            value = 2i32,
        },
    result =
        combine_values
            first_argument_with_descriptive_name
            second_argument_with_descriptive_name,
}
```

Literal field boundaries follow the parser, so a forall binder comma or a comma
inside a nested value cannot start another field. Struct declarations and let
bindings retain their existing layout. An inline comment after a closing brace
keeps a following comma, semicolon or field/method postfix attached. An inline
block comment can stay between a closing brace and a following `#else` on the
same line when the keyword fits. When `#else` or `#else #if` starts a new line
after a comment, it uses the conditional's base indentation. This also applies
when a comment between `#else` and `#if` forces the nested `#if` onto the next line.

Standalone comments and explicit line breaks after block comments are hard
layout boundaries in parentheses and square brackets as well as brace groups.
Their containing lists/applications expand even if their token text alone would
fit on one line. Ordinary inline block comments still allow compact lists.
When a parenthesized list contains a block comment and would expand even on
a fresh continuation line, its opening parenthesis stays on the preceding
line if there is room. This also applies when the comment is inside a nested
element. In an expanded tuple, an inline comment after a comma stays with
that comma. A width break after a block comment uses the same indentation as
an existing line break. For example, a wrapped condition or loop value
resumes at the indent of its enclosing sequence. Syntax with its own
continuation rule, such as a function-type result, uses that rule.

A loop header that fits stays flat. An overflowing header puts every complete
`(state : Type = initial)` group on its own continuation line, followed by a
body brace aligned with `#loop`. Nested initial-value expressions use their own
layout. `#continue` values are separate state terms in the AST, not application
arguments; overflowing continue statements similarly put each state value on
its own continuation line. Comments retain their token order and attachment.
Width decisions reserve the following semicolon/comma, arrow, or loop body brace.

Declaration headers that fit keep their existing horizontal layout. An
overflowing `#impl` header places each complete generic `(name : Type)` binder
on its own continuation line, followed by `: Trait Target` and each `#requires`
clause at that same indent. Function headers with constraints/effects similarly
put each `#requires` and `#with` section on its own continuation line when the
complete header exceeds the target. The opening body brace then aligns with
the declaration keyword. Each type/target retains its independent arrow/call
layout; a long constraint does not force a short function type to expand.
Width reserves space for the body brace. For example:

```felis
#impl
    (first_type_parameter : Type[0])
    (second_type_parameter : Type[0])
    : PairTrait (Pair first_type_parameter second_type_parameter)
    #requires Clone first_type_parameter
    #requires Copy second_type_parameter
{
    #fn copy : (value : i32) -> i32 { value }
}
```

Function-type chains that exceed the available line width break after every
`->`, keeping the arrow with its domain and using one continuation indent for
each subsequent parameter and the result. Overflowing forall types also break
after each binder comma, placing their body at that same continuation indent;
a short forall remains flat. This applies to function declarations,
trait signatures, type aliases and nested callback types. Short chains stay
flat. List commas, semicolons and braces separate independent chains; a forall
binder comma stays within its chain. Comments retain their order and attachment.
Leading/trailing comments do not by themselves force an otherwise short chain
to expand. A line comment, a standalone comment, or a newline after
a block comment following an arrow/forall comma puts its body at the
continuation indent, even in a short type. The same indent applies when the
inline block comment causes the width break. Standalone comments between
the separator and body use that same indent; inline comments stay with the
separator. For example:

```felis
#type_alias Handler = (request : IncomingRequestWithLongName) ->
    (context : ApplicationContextWithLongName) ->
    ResponseWithLongName;
```

Horizontal spacing is normalized, with tight path/field/method punctuation and
square bracket application. Declared-name square suffixes on functions,
theorems, structs, traits, types, props and constructors use the same delimiter
layout; applications inside every suffix receive their own argument layout.
Short suffixes stay attached to the declared name, while long bracket contents
expand independently. Generic type-alias names are outside the current grammar;
fmt accepts only parser-supported declarations. Compound single domains/results
retain their nested block/control-flow/delimiter layout inside the arrow chain.
Existing attached numeric suffixes such as `1i32` stay attached. Imports and declarations retain their order.

The line-width target is 100 Unicode scalar values, not UTF-8 bytes or terminal
cells. Tabs inside opaque text count as one scalar. Indivisible identifiers,
literals and comments may exceed the target; trailing comments remain attached
to their preceding code even when that line is long. Existing blank lines at
statement/declaration boundaries are limited to one. Whitespace trivia uses LF,
including lone CR normalization; trailing trivia spaces are removed and
nonempty files end in one LF. Empty/whitespace-only files become empty.

Comments and literals are opaque: spelling, escapes, content, ordering and
internal whitespace (including CRLF, tabs and trailing spaces) are byte
preserved. A lone CR inside a `//` comment belongs to that comment under the
existing scanner and remains unchanged. Comments are never word-wrapped. One protected-byte conflict is explicitly
rejected: a file ending in a line comment whose final byte is lone CR. Adding
LF would make the scanner reclassify that CR as part of a CRLF terminator;
fmt diagnoses this case rather than changing the comment or silently skipping it.
See the parser's `tests/fixtures/format/forms.before.fe` and `forms.after.fe`
and the `function-types` / `short-blocks` / `applications` /
`declaration-headers` / `compound-applications` / `compact-policy` /
`generic-types` / `match-arms` / `struct-fields` / `commented-tuples` /
`comment-wrap`
before/after fixture pairs
for declarations, traits, generics, ownership modifiers, match guards, loops,
proof syntax, PTX declarations, Unicode and long-type examples.

This is the first CLI layout, not a claim that every syntax-specific style
choice is final. Long function-type chains, recognized applications (including
compound arguments), loop/continue states, and implementation/constraint headers
use the rules above. Broader syntax-specific golden coverage and layout refinement remain follow-up work.
Unknown or future grammar is never silently skipped: input must parse, and any
failed preservation check is an error.

## File safety and platform scope

All sources are read, parsed, laid out and reparsed before any temporary file
is created. A syntax error therefore leaves every source unchanged. Changed
files are staged in the same directory, initially with private permissions,
then given the original ownership and mode and flushed. Before replacing anything, fmt checks
all selected source snapshots; it checks each changed file again immediately
before rename. Changed bytes, identity, permissions or timestamps cause an
error instead of overwriting the observed edit. Unchanged files are not rewritten.

Changed-file writes currently require **Linux with `/proc/self/fd` available**.
Directory descriptors and no-follow opens anchor staging, comparison, rename
and cleanup so that replacing a parent with a symlink cannot redirect a write.
Other platforms reject changed-file writes; the pure source API is portable.
`--check` also requires the host to support opening source parent directories.
Mode bits and uid/gid are preserved; inability to preserve ownership is an error.
Extended ACLs and xattrs are not copied. fmt does not acquire an editor lock or
provide a filesystem compare-and-swap: an edit racing the final check/rename
can still occur, so avoid editing the selected sources during an update.

Rename replaces one complete file; sources are never truncated in place.
Staged temporary files are removed on ordinary errors; cleanup failures are reported. Multiple files do not
form an atomic transaction: if an IO failure occurs after some replacements,
the diagnostic names the failed source and lists the already updated paths.
Process termination or a machine crash may leave temporary files; crash recovery
and preservation of extended metadata are not implemented.

## Parser APIs and preservation checks

```rust
use neco_rs_parser::{format::format_source, lossless::LosslessSource};

fn main() -> Result<(), neco_rs_parser::Error> {
    let input = "#fn f:(){()}\r\n";
    let output = format_source(input)?;
    assert_eq!(output, "#fn f : () { () }\n");
    let before = LosslessSource::parse(input)?;
    let after = LosslessSource::parse(&output)?;
    assert!(before.same_non_whitespace(&after));
    assert!(before.same_syntax_without_positions(&after)?);
    Ok(())
}
```

`LosslessSource` retains an immutable UTF-8 snapshot, the compiler's tokens
(including EOF), parsed syntax and ordered token/whitespace/line-comment/block-
comment pieces. Piece ranges are UTF-8 byte offsets. Rejoining every piece
reconstructs the exact input; EOF has no piece. Block comments do not nest.
Compiler diagnostic coordinates remain zero-based Unicode scalar positions.
Precise existing parser diagnostics are retained. Previously unpositioned
errors now fall back to the start of the enclosing parsed construct; this
context anchor is not always the exact offending character.

`format_source` reparses its candidate and checks token kinds/spellings and
comment kinds/contents in their combined order. It also compares complete ASTs
reparsed from tokens with all diagnostic spans erased, including parser-derived
ranges and retained keyword tokens. This verifies the whitespace-only
transformation; it is not an equivalence test for arbitrary semantic rewrites.
Both checks must pass before a candidate can be written.

The earlier `normalize_source_whitespace` API remains a conservative alternative
that retains indentation/horizontal spacing and normalizes only CRLF/trailing
whitespace/blank lines/final LF in trivia. It does not normalize lone CR or
perform layout. Parser tests cover lossless reconstruction, goldens, idempotence,
comment/literal/token/AST preservation and representative std/project sources.
CLI tests cover targeting, exit codes, negative input, concurrent edits, symlinks,
mode preservation, no-op writes, partial IO failure reporting and temporary-file
cleanup. Temporary executable-fixture copies are run before and after formatting;
those checks do not imply that the full compiler suite has passed.

The match-arm, struct-field, and commented-list regressions are ordinary CPU
tests, with no ignored/GPU selector or stock-fixture entry:

```sh
cargo test --offline -p neco-rs-parser --test format --test lossless --test match_guards
cargo test --offline -p neco-rs --test format_cli
```

For a CLI run against an immutable compiler copy, build the binary first, copy
it to a fresh executable path, and verify that the original and copy hashes
match. `format_cli` accepts `NECO_FMT_COMPILER=/absolute/path/to/copy`; without
that override it uses Cargo's test binary. Do not replace the selected copy
while tests run. These tests need no GPU, model inputs or ptrace observer.
