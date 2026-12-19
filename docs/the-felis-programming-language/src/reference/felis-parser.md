# Felis source tools in Felis

`std_felis_parser` provides a pure Felis lexer, a path fragment parser and
owned ASTs for type, expression, declaration and source file syntax. These
APIs operate on in-memory syntax independently of the compiler and package
loader. The library is implemented in Felis and has no IO effects.

## Ownership and source coordinates

`lex source_id source` consumes a `std_core::string::String` byte owner and
returns a `Lexed` owner on both success and failure. String is not assumed to be
valid UTF-8: the complete input is validated first. `lexed_error` returns an
`Option LexError`; `none` means lexical success. Every result, including errors,
must be consumed with `lexed_free` or passed into another consuming operation.
There are no LeakBox values, reference cycles, hidden global owners or implicit
source lifetime extensions.

`lexed_len` counts all pieces, including trivia and a final EOF on success.
`lexed_get owner index` returns the owner and `Option Token`. Negative and large
indices return `none`. Each public `Token` contains a `TokenKind` and a `Span`
with `source_id`, `start` and `end`. Byte ranges are half open. Success pieces
partition the original bytes exactly, followed by EOF at `[length,length)`.
On failure the already completed pieces remain available and the entire source
is retained; there is no EOF token. No unparsed suffix is reported as success.

The caller assigns source IDs and must use distinct IDs for simultaneously
live distinct source snapshots. IDs are labels, not globally generated handles.
`lexed_source_id` retrieves the label. `lexed_text owner span` checks the label
and bounds and returns an independently owned byte String, or `none`.
A deliberately reused ID cannot detect a span from another snapshot.
Spans are plain values and cannot dereference freed owners; all reads consume
and return a live owner. Raw byte extraction allows mid-scalar ranges.
`lexed_source` copies the entire original bytes, also for lexical errors.
Free every returned String with `string_free`.

`lexed_position owner byte_offset` returns a zero-based `(line,column)` in
Unicode scalars, matching Rust `FilePos`. LF advances the line; CR counts as
one column. Invalid offsets, mid-scalar positions and positions reached through
invalid UTF-8 return `none`. The end offset is valid for complete valid input.
Rust lexer observer ranges count scalars; comparisons use Rust lossless byte
ranges instead of treating scalar offsets as bytes.

## Lexer grammar

The comparison baseline is the Rust `neco-rs-parser` lexer and syntax sources
in the same repository revision. Tokens retain original spelling through spans;
literal escapes are not decoded and numeric values are not evaluated.

| Family | Current behavior |
| --- | --- |
| Keywords | All 39 current `#` keywords; unknown `#word` is an error. Keyword bodies use ASCII alphanumeric, `_`, `-`. |
| Identifiers | ASCII alphabetic start, then ASCII alphanumeric, `_`, `-`. Initial `_` is its own token. Non-ASCII identifiers reject. |
| Numbers | Optional leading minus, decimal digits with optional fractional digits, or `0x`/`0X` hex. Suffixes such as `i32`, `u64`, `f32` remain separate identifier tokens. This mirrors lexical boundaries, not semantic numeric validity. |
| Quoted literals | Double or single quotes; backslash escapes the following scalar for termination. Raw newlines and unvalidated escape spellings match the Rust lexer. Character width and escape semantics are deferred to later syntax/semantic layers. |
| Symbols | `(` `)` `{` `}` `[` `]` `:` `;` `,` `=` `&` `_` `.` and longest-match `::` `-?>` `->` `=>` `<-` `.>` `&^`. |
| Whitespace | Unicode White_Space, including CRLF and non-ASCII whitespace. |
| Comments | `//` through end of line; LF/CRLF is a separate whitespace piece, even before further whitespace. `/*...*/` stops at the first close and does not nest. |

Lexical errors distinguish invalid UTF-8, unexpected character, unknown keyword,
unterminated string/character/comment, and resource limits. Their spans refer
to the offending scalar, malformed UTF-8 prefix, complete unclosed construct,
or limit boundary. Error messages are the consumer's responsibility.
A source can be lexically valid while being invalid Felis syntax or types.

`max_source_bytes ()` is 1,048,576. `max_pieces ()` is 262,144 excluding EOF.
`lex_with_limits id source source_limit piece_limit` accepts smaller nonnegative
budgets (including zero); values above these global caps or negative limits
return `resource_limit`. Input size is checked before scanning; all subsequent offsets and table sizes
are bounded before arithmetic can overflow. Token and comment scanning, UTF-8
validation and cleanup use loops, without recursion depending on input depth.
Limits return an owned error result; ordinary allocation failure retains the
standard runtime allocation trap contract.

## Path parser and cursor

`parse_path id source` parses the complete fragment:

```text
identifier ("::" identifier)*
```

Whitespace and comments can appear between tokens. `parse_path_tokens lexed`
consumes an existing lexer result without copying/relexing. `ParsedPath` owns
its source, tokens and segment ranges, even on failure. `path_error` returns
`Option ParseError`, with a kind, span and optional actual token kind. Lexical
failure has no actual token; the underlying `LexError` remains in the owner
returned by `path_into_lexed`. Expected-token errors distinguish an identifier
from a separator/EOF. Empty input, `::a`, `a::`, `a b`, `a;` and generic suffixes
such as `a[Type]` reject. The fragment requires no declaration or type context.

`path_len`, `path_segment_span` and `path_segment` provide checked access to
segments; partial segments can be inspected after a syntax error.
`path_segment` returns an independently owned String. `path_free` releases the
entire owner; `path_into_lexed` instead releases just the segment table and
returns the original source/token owner. There are no detached node IDs.

`next_token lexed piece_index` skips trivia and returns the owner, next index
and optional token. EOF is returned once; out-of-range/negative indices return
`none`. This cursor permits partial consumption, unlike the complete path
parser. It cannot fabricate or mutate the lexer's token stream.

```felis
#use std_felis_parser::parse_path;
#use std_felis_parser::path_free;
#use std_core::string::string_from_static;

#entrypoint main;
#fn main : () {
    #let path = parse_path 1i32 (string_from_static "std_core /* module */ :: string");
    // Inspect path_error, path_len, path_segment_span or path_segment here.
    path_free path;
    ()
}
```

The executable contract example is
[`tests/testcases/std-felis-parser`](https://github.com/spica314/felis-lang/blob/main/tests/testcases/std-felis-parser/src/main.fe).
It demonstrates token spans, Unicode coordinates, checked access, source copies,
path segments, rejection and repeated success/error cleanup.

## Owned term AST

`parse_term id source` consumes a String and parses a **complete** fragment.
`parse_term_tokens lexed` consumes the existing source/token owner without
copying or lexing again. The grammar currently supported is:

```text
term        = "#forall" identifier ":" term "," term
            | application ("->" term)?
application = postfix postfix*
postfix     = primary ("[" term "]" | "::" identifier | "." identifier | ".>" identifier)*
primary     = identifier | "#package" "::" identifier | number | string | char
            | "(" ")" | "(" term ")" | "(" identifier ":" term ")"
            | "(" term "," (term ("," term)* ","?)? ")"
```

Trivia is allowed between tokens. Postfix suffixes apply in source order before
juxtaposition. Application associates to the left and arrow to the right.
Bracket suffixes produce application nodes. The receiver of `::` must be a
path, possibly with bracket applications such as `a[T]::b`. Field access (`.`)
and method selection (`.>`) take an identifier, and can themselves be followed by
brackets or another member suffix. For example, `a.f.>m x` applies the method
selection on `a.f` to `x`.

`#forall x : A -> B, f x -> C` has a binder whose type is `A -> B` and a body
whose root is an arrow. Use parentheses to pass a forall as a juxtaposed argument,
as in `f (#forall x : A, x)`. Both the forall binder and a typed binder `(x : A)`
have a name and type child. Arrow domains retain parenthesized binders. Unit `()` differs from group `(a)`
and singleton tuple `(a,)`. Strings/characters validate the Rust syntax escape set (`\\`, `\'`, `\"`,
`\0`, `\n`, `\r`, `\t`). Characters must contain exactly one ASCII byte or
one supported escape. Strings retain UTF-8 and may contain raw newlines.
Literals retain original spelling, including delimiters; decoded values are
not currently exposed. Invalid escapes/character width return `invalid_literal`.
Numbers retain the exact lexical spelling and are
not evaluated; `42i32` is application of number `42` to name `i32`, matching the
Rust syntax representation. Syntax does not require these terms to type check.

### Blocks, control flow and patterns

The term parser also recognizes these forms at the start of an expression.
Parenthesize a block or control-flow expression when using it as an argument.
A path followed by a field list is a struct literal. In function and data
headers, conditions and match scrutinees, the outermost opening brace starts
the body. Parentheses allow a struct literal inside such a header.

```text
block       = "{" statement* term? "}"
statement   = "#let" binding (":" term)? ("=" | "<-") term ";"
            | "#return" term ";" | "#break" term? ";" | "#continue" postfix* ";"
            | conditional ";" | term ";"
conditional = "#if" term block ("#else" (block | conditional))?
loop        = "#loop" ("(" identifier ":" term "=" term ")")* block
match       = "#match" term "{" arm* "}"
arm         = pattern ("#if" term)? "=>" (block ","? | term ",")
binding     = identifier | "_" | "(" binding ("," binding)* ","? ")"
            | identifier "{" binding_fields? "}"
pattern     = identifier | "_" | "(" (pattern ("," pattern)* ","?)? ")"
            | qualified_path pattern* | path "{" pattern_fields? "}"
```

An if used as a value requires a final else. Named fields use
`name = value` with comma separators and an optional trailing comma.
The values are terms in literals, bindings in let statements, and patterns
in match arms. Constructor patterns use qualified paths and consume
subpatterns greedily. Parenthesize nested constructors to delimit arguments.
Pattern paths currently omit bracket suffixes. The standalone `parse_path`
still accepts identifier-only paths.

The stock contract example exercises the APIs below. A minimal owner flow is:

```felis
#let tree = std_felis_parser::parse_term 7i32
    (std_core::string::string_from_static "(x : Type[0]) -> Vec x");
#let (tree, root) = std_felis_parser::term_root tree;
#let tree = #match root {
    std_core::option::Option::none _ => tree,
    std_core::option::Option::some _ index => {
        #let (tree, node) = std_felis_parser::term_node tree index;
        // Match node to inspect TermNode.kind/span/left/right.
        tree
    },
};
std_felis_parser::term_free tree;
```

`ParsedTerm` owns source, trivia, tokens and a flat postorder node table, on
both success and failure. `term_error` returns `Option TermError`; its kind,
byte span and optional actual token are independent of diagnostic wording.
A missing `::` after `#package` produces `expected_double_colon`.
A `::` with a valid segment and an ineligible receiver produces
`invalid_path_prefix` at the separator. Missing path segments and member names
produce `expected_identifier`. Forall reports `expected_colon` or
`expected_comma` at the token where the corresponding separator was expected.
Lexical errors preserve the underlying LexError in `term_into_lexed`.
`term_root` returns `some index` only on complete success, otherwise `none`.
`term_len` and `term_node owner index` also allow inspecting partial nodes after
failure. Negative/out-of-range indices return `none` before index arithmetic.
A `TermNode` is a plain value with `kind`, full byte `span`, and optional `left`
and `right` child indices. All children precede their parent:

| Kind | Children |
| --- | --- |
| `name`, `number`, `string_literal`, `char_literal`, `unit`, `package_root` | None |
| `path` | Path prefix (name, package root, path or bracket application), final name segment |
| `field_access`, `method_call` | Receiver, member name |
| `forall` | Binder, body |
| `group` | Inner term, none |
| `application` | Callee (possibly another application), argument |
| `arrow` | Domain/binder, result |
| `binder` | Name, type |
| `tuple` | First unary link: element/none; subsequent links: preceding tuple link/element |
| `wildcard` | None |
| `let_binding`, `effect_binding` | Pattern (wrapped in a binder for a type annotation), initializer |
| `expression_statement`, `return_statement`, `break_statement` | Value (optional for break), none |
| `continue_statement` | Optional arguments list, none |
| `block` | Optional statements list, optional tail |
| `conditional`, `branches` | Condition and branches / then block and optional else block or conditional |
| `loop_expression`, `loop_parameter` | Optional parameters and block / typed binder and initial value |
| `match_expression`, `match_arm`, `guarded_pattern` | Scrutinee and optional arms / pattern and result / pattern and guard |
| `constructor_pattern` | Path, optional arguments |
| `struct_literal`, `struct_pattern`, `field` | Path and optional fields / field name and value |
| `statements`, `parameters`, `arguments`, `arms`, `fields`, `items`, `members` | Previous link (absent for first), current element |

Statement spans include the semicolon. List links span their elements.
Tuple patterns use the same group and tuple nodes as expressions.

A tuple's enclosing `group` retains both parentheses; tuple links span their
contained elements, including intervening trivia. Path and application are
binary left folds. Arrow is a binary right fold. Bracket application spans
include the closing bracket. In `a[T]::b`, the left child of the outer path is
the bracket application, so its span covers `a[T]`. Rust's AST stores the same
segments in the application callee. The package root spans `#package` alone,
and member name nodes span the identifier alone. A forall spans the keyword
through the body, and its binder spans the name through its type. This explicit representation supports iterative
walking without a recursive runtime owner graph. Its indices are **relative to
the owner supplied to term_node**, not globally authenticated node handles;
using an index with a different owner reads that owner's node or returns none.
Node values and indices never dereference a freed source. Use distinct source
IDs for simultaneous snapshots, under the same label contract as Lexed.

`term_text owner span` makes a checked independent String copy. Free copied
Strings normally. `term_free` releases the entire owner; `term_into_lexed`
frees only the node table and returns the original tokens/source. This also
works after syntax/limit errors, so callers can retry a node-budget failure
with a larger budget or reuse the lexer result with another fragment parser.
No global state, Rust FFI or external parser process is used.

`parse_term_with_limits id source node_limit depth_limit` and
`parse_term_tokens_with_limits lexed node_limit depth_limit` tighten the caps
from `max_term_nodes ()` (65,536) and `max_term_depth ()` (64).
Negative/above-cap budgets reject. Root parsing uses one depth unit; an arrow
RHS, group/binder/tuple element, bracket argument or forall binder type/body
uses one additional unit. All right-hand operands in a flat arrow chain share
that extra unit. Arrows associate to the right. Flat postfix, application, tuple and `#else #if` chains iterate
without increasing recursive depth. Nested block contents, conditions, arms,
loop initializers and nested patterns consume depth. Lists iterate at a
fixed depth. All links count against the node budget.
A zero node or depth budget cannot parse a term. Node limits apply to every
stored node, including tuple links and enclosing groups, before table growth.
The lexer source/piece caps still apply first; callers can separately tighten
those with `lex_with_limits`. A node-limit diagnostic spans the node whose
allocation was refused and has no actual token; a depth-limit diagnostic points
at the next token. Cleanup uses flat storage and does not recurse over nodes.
Allocation failure retains the standard runtime fatal-allocation contract.

## Owned declaration AST

`parse_declaration id source` consumes one String and parses exactly one
declaration. `parse_declaration_tokens lexed` consumes an existing lexer
result. Both require EOF after the declaration and any trailing trivia.

```text
declaration = "#entrypoint" identifier ";"
            | "#pub"? "#fn" identifier ":" term ("#with" identifier)? block
```

The first opening brace after the function type or effect starts the body.
The body may have statements and an optional tail. For example,
`#fn f : Value { #let x = y; x }` has a statement list and a separate tail
`x`. This API still requires exactly one entrypoint or function.
Name resolution, effect validity and type checking belong to the caller.

`declaration_root owner` returns an `Option Declaration`. The `entrypoint`
variant carries an `EntryPointDeclaration` with the full declaration span
(including the semicolon) and the identifier span. The `function` variant
carries a `FunctionDeclaration` with these fields:

| Field | Contents |
| --- | --- |
| `span` | From `#pub` or `#fn` through the closing brace |
| `visibility` | Optional span of the `#pub` token |
| `name` | Span of the function identifier |
| `ty` | Root index of the type in the postorder term table |
| `effect` | Optional span of the identifier after `#with` |
| `body` | Span of the body including both braces |
| `statements` | Optional index of the last statements link |
| `tail` | Optional root index of the body expression |

Spans use the caller's source ID and half-open byte offsets. Leading and
trailing trivia are outside the declaration span. Read identifier spellings
or other slices with `declaration_text owner span`, which checks the source
ID and byte bounds and returns an independent String on success.
`declaration_term_len` counts the shared term nodes, and
`declaration_term_node owner index` checks the owner-relative index and
returns the same `TermNode` shape as `term_node`. The type's nodes precede
the statements and tail.

On failure, `declaration_root` returns `none` and `declaration_error`
returns the kind, byte span and optional actual token kind. The kind
distinguishes a missing declaration start, missing `#fn` after `#pub`,
missing required tokens, and a wrapped `TermErrorKind` for term parsing,
lexing, resource limits and trailing tokens. A missing effect identifier
uses `term expected_identifier`. A syntactically incomplete declaration can
still have readable partial term nodes. Call `declaration_free` on either
outcome, or call `declaration_into_lexed` to free the node table while
recovering the original source, token stream, trivia and any `LexError`.

`parse_declaration_with_limits id source node_limit depth_limit` and
`parse_declaration_tokens_with_limits lexed node_limit depth_limit` use the
same caps and error spans as the term fragment API. The type, statements and tail share
one node limit, and each starts at the root depth. Declaration metadata is
fixed size and uses no term nodes. An entrypoint can therefore be parsed
with both budgets set to zero. The lexer limits apply to the entire source
before declaration parsing.

## Source files

`parse_file id source` consumes a String. `parse_file_tokens lexed` and
`parse_file_tokens_with_limits lexed node_limit depth_limit` reuse a token
owner. The result is a `ParsedTerm`. Use `term_error`, `term_root`, `term_node`
and `term_text` for inspection and `term_free` or `term_into_lexed` for cleanup.
A successful root covers the whole input including trivia. Even an empty file
uses one node. An invalid suffix fails the entire parse. Partial nodes remain
inspectable. File-level function headers reuse the declaration parser and
report declaration syntax failures as `expected_declaration` at the offending
token. Lexical and nested term errors retain their specific kinds.

| Kind | Left child | Right child |
| --- | --- | --- |
| `source_file` | Optional items list | None |
| `public_item` | Item or member following `#pub` | None |
| `use_item` | Imported path | Optional alias after `#as` |
| `module_item`, `entrypoint_item` | Name | None |
| `model_item` | Binder with model name and state type | Optional members list |
| `model_init`, `model_invariant`, `model_terminal` | Typed binder | Block |
| `model_action` | Typed binder or guarded action | Block |
| `guarded_action` | Typed binder | Parenthesized guard |
| `partial_arrow` | Final action parameter | Result type |
| `ptx_item` | PTX names | Optional PTX options |
| `ptx_names` | Function name | Output name |
| `ptx_options` | Optional target | Optional block width |
| `builtin_item` | Builtin string literal | Required name after `#as` |
| `alias_item` | Type alias name | Target term after `=` |
| `function_item`, `theorem_item` | Signature | Block |
| `signature` | Binder with function name and type | Optional effect name |
| `struct_item`, `type_item`, `prop_item` | Binder with name and kind | Optional members list |
| `trait_item` | Binder with name and kind | Optional members list of signatures |
| `impl_item` | Implementation header | Optional members list of functions |
| `trait_target` | Trait path | Target type |
| `impl_parameters` | Optional previous link | Typed binder |
| `parameterized` | Implementation parameters | Trait target |
| `constrained` | Previous header or type | Required trait target |

Declared names in file-level functions, theorems, traits, data types and
constructors accept bracket suffixes. Each suffix adds an `application` node
whose span includes the closing bracket. A local `#fn` or `#theorem`
appears directly in the enclosing block’s statements list. Nested declarations
consume depth. Theorems accept neither effects nor trait requirements.

In a file, each `#requires` wraps the preceding function type or
implementation header in a `constrained` node. Function requirements
precede the optional effect. The single-declaration API continues to
reject constraints. An implementation header starts as a `trait_target`
or a `parameterized` node for `#impl (t : Type[0]) : Trait (Container t)`.

A `#model` has a single namespace for its members. Duplicate names fail
at the second identifier. An `#action` signature ends in `-?>` before
the result type. Ordinary arrows may precede it. Only actions allow
`#when (condition)`. These checks do not execute the model.

`#compile_ptx f #to out #with sm_80 #block_x 128;` stores the names and
options in source order. The architecture (`sm_52` or `sm_80`) and the
decimal signed 32-bit block width are independently optional. The parser
checks syntax only. It does not validate GPU launch configurations.

`#bind_builtin` is private and `#type_alias` allows `#pub`. Both require a semicolon.

A trait signature may end with `#with` and an effect name. Each signature
requires a comma. Implementation methods have bodies and can use `#pub`.

Fields and constructors in data declarations use typed binders and require
a trailing comma. File nodes share the same postorder child-index contract.
Follow edges from the root to recover source order, since node allocation
order can differ from source order.

## Coverage and validation

| Syntax group | Status |
| --- | --- |
| Source/token/trivia/UTF-8/error ownership | Implemented |
| Complete identifier path fragments; token cursor | Implemented |
| Path/name, bracket/application, arrow, binder, unit/group/tuple, number/string/character AST | Implemented subset above |
| Forall, package paths, post-bracket path continuation, field/method suffixes | Implemented in term fragments |
| Single entrypoint or function declaration | Implemented subset above |
| Blocks, statements, control flow, struct fields and patterns | Implemented subset above |
| Declared-name suffixes and local functions/theorems | Implemented subset above |
| File AST and AST self-parse | Implemented for the parser and Stage 1 sources |
| Visitors and corpus-wide AST normalization | Pending |

Run the focused tests from the public repository root:

```sh
cargo test --offline -p neco-rs --test felis_parser -- --nocapture
```

The cleanup test uses the existing Linux ptrace mmap/munmap observer and needs
permission to trace its child. Tests verify hand-written AST shapes/associativity,
byte spans, partial-node limits, source/token reuse after failure, independent
owners and repeated AST cleanup. Lexer checks include hand-written token
boundaries, exact source reconstruction, Unicode/CRLF, rejection, malformed UTF-8,
resource bounds, path consumption and repeated owner cleanup. Comparison against
Rust lossless pieces checks count and a rolling digest of kind/start/end over
13 fixed samples and the full Felis library source; eleven rejection examples also
compare byte-normalized Rust error spans. The digest supplements,
and does not replace, the explicit hand-written assertions.

The separate `felis_file_parser_reads_itself_and_stage_one` test runs
the Felis parser over its own library, all Stage 1 sources and every `.fe` file
under `std`, `examples` and `projects`.
It compares declaration order, kinds and visibility with the Rust parser
and checks rejection of malformed files. This exercises syntax only. Type checking and compilation
of the parser still use neco-rs. The std package is loaded only when used;
a regression checks unrelated packages still compile with a broken unused
parser package and preserves rejection of qualified unknown builtins.

The test-only Rust AST oracle compares node kinds, child edges and leaf
spellings across 44 accepted terms. It also checks Rust's callee/argument
representation for a continued path after brackets against expected nodes.
Independent handwritten fixtures verify the Felis source-order shape, exact
spans and rejection positions. The two parsers both reject the negative corpus. The `felis_term_fragments_match_rust_ast` test is an
ordinary non-ignored Linux x86-64 CPU test in the existing `felis_parser` target.
The non-ignored CPU test `felis_declaration_fragments_match_rust_ast`
compares declaration kinds, name and modifier spans, body spans, and
normalized type, statement and tail nodes with the Rust AST. It checks common syntax
errors and cases that Rust accepts outside the single-declaration subset.
The stock `std-felis-parser` fixture includes independent declaration
assertions for spans, budgets, checked access and repeated cleanup. The
existing stock audit selects `std-felis-parser::src/main.fe`.

[neco-felis](https://github.com/spica314/felis-lang/blob/main/neco-felis/README.md)
calls `parse_file` once for each input. Both the pure and explicit exit forms
use the original file's byte spans. The checker walks the items, signature
and block nodes. For explicit exit it also checks the import path, wildcard
effect binding and callee path. It resolves local bindings in source order
and walks grouped terms and application nodes for binary i32 operations.
Literal spans enforce adjacency between each decimal number and its suffix.

The public API is experimental while the remaining AST families are designed.
EOF consumption, byte coordinates, explicit ownership and lexical losslessness
are intended contracts for subsequent syntax layers.
