# CLI diagnostics

`neco-rs build`, `run`, `test`, and `check-proofs` print a compilation error to
stderr and exit with status 1. The first failing compilation stops the command;
there is no collection or reordering of secondary errors. A successfully run
program's exit status is still returned by `run`/`test`. Commands validate their
selected inputs: `test` compiles declared test entries, and `check-proofs`
validates proofs.

Source parsing and the source checker use a shared plain text renderer for
these diagnostic categories:

| Code | Meaning | Available detail |
| --- | --- | --- |
| `ESYNTAX001` | Source lexer/parser failure during compilation | Failed token or EOF where explicitly available; retained failed input snapshot |
| `ENAME001` | Unresolved value path in an expression | Use site |
| `EARG001` | User-function or nominal-constructor argument count mismatch | Call site, expected/actual counts including frontend parameters, and original contract |
| `ETYPE002` | Rejected frontend function/constructor type/kind argument; nominal declaration kind or constructor result; closed alias nominal/handle arguments; function signature type applications; malformed kind arrows; builtin type shape, element and target restrictions | Available argument/type range, expected kind/count/shape and observed actual; original parameter, nominal declaration, constructor, alias or enclosing function contract |
| `ETYPE001` | Source-checker type equality mismatch | Expected/actual types; available use site and explicit annotation/parameter/result type site |
| `EOWN001` | Reuse of a consumed owner | Reuse site, definition/parameter/state binder and first consumption; existing ownership witness |
| `EOWN002` | A named owner remains live at an exit or is shadowed | Exit/rebind site and owner definition/parameter/state binder; existing ownership witness |
| `EOWN003` | Continuing branches leave different ownership states | Merge construct, owner origin, observed branches and consumption; both existing path witnesses |
| `EOWN004` | A loop captures a linear owner without explicit state | Captured use, owner origin and loop construct; existing loop witness |
| `EOWN005` | A discarded value contains owned storage | Readable value type; available expression/if/loop result span |
| `EEFFECT001` | IO needs explicit sequencing at an existing restricted position | Binding/return/owned-memory expression; available enclosing and directly called function contracts |
| `EEFFECT002` | An operation is unavailable in the enclosing function's effect context | Expression and available function contracts |
| `ETARGET001` | A host function calls a PTX helper | Call site, host declaration and PTX effect token |

Other name/module resolution, effect and target failures, ownership (including match coverage),
manifest, IO and backend errors retain their existing formats. These codes
identify categories; they do not promise an automatic fix. No JSON diagnostic output is provided. Rust callers
can inspect `Error::Diagnostic` and `diagnostic::{Diagnostic, Label}`; this is an
initial representation, not a versioned interchange schema.

For example, a local annotation mismatch includes a header, a primary `-->`
location and source excerpt, a related `:::` annotation location, and separate
`expected`/`actual` fields. Types use readable names such as `u8`, `()`,
`(u8, bool)`, `(Array i32 4)`, `(ArrayVL u8)`, and `(Rc i32)`. Nested
applications are parenthesized; singleton tuples retain a trailing comma.
Universes use `Type[n]` and kind arrows are parenthesized to retain precedence.
Qualified nominal identities are preserved, and checked dependent fields use
`parameter.Field`. `<never>` denotes a non-returning expression; this diagnostic
notation (including `<empty tuple>` for an empty checker argument pack, distinct
from unit) is not a source serialization or a suggested replacement. Primary
and related labels are structured data, not locations extracted from an error string. Existing context text in a header
or ownership witness can additionally describe the checker function/statement.

Locations use the immutable UTF-8 snapshot retained during parsing; rendering
never reads the current file from disk. Checker paths are logical package names
followed by package-relative paths,
as in `demo/src/main.fe`. Syntax errors can occur before a package has been
parsed, so they retain the observed source path (which may include a host root),
or `<source>` when no path was supplied.
Rows and columns are one-based. Columns count original Unicode scalars, with a
tab counting as one; `[bytes start..end]` is a half-open UTF-8 range. A numeric
literal's available token range can cover its number without its type suffix.
Generated nodes or missing/invalid source metadata print `position unavailable`
and get no fabricated caret. A type location in another module uses that
module's own snapshot and file identity. Conditions, explicit return operands,
and loop initial values use their own available expression spans. A call may
only carry its callee token span; tuple/unit nodes may have no span at all.
Missing spans are not replaced with a nearby statement or invented range.

Function argument diagnostics keep the existing check order: argument count
is checked before target/effect availability and before argument type checking.
Counts include explicit frontend type/kind parameters. `EARG001` therefore does
not imply that the supplied arguments themselves were evaluated or accepted.
Its related location is the original function contract: the name for a value
function, or its explicit effect token when present.

`ETYPE002` keeps the specific existing cause, including kind/universe mismatch,
constructor shadowing, unavailable static frontend evidence, or a rejected field
type argument. Expected kinds use the same bounded `Type[n]`/arrow notation.
An `actual` field appears only when the failing check already has an observed
type or kind; a missing actual field means that no reliable actual was retained.
The compiler does not evaluate arguments again to improve diagnostics. The
argument range can cover only a callee or a field receiver, and a tuple may have
no independent range. Related function parameters use the annotation's own
range, or the recorded parameter binder when an arrow annotation has no range.
Imports, renames and re-exports preserve the original declaration's source
identity and snapshot. Shared constructor-kind checks can also emit `ETYPE002`
without a related function parameter.

Nominal declaration kinds and constructor result heads also use `ETYPE002`.
For a malformed kind arrow, the primary label points to the first rejected
part, including a nested domain or result. The checker visits each domain
before its result. A rejected universe level can label its numeric token.
The related label identifies the original nominal declaration name.

Malformed kind arrows in checked function signatures, explicit local bindings
and loop state annotations use the same span selection and relate the
enclosing function contract. For example, `(F : i32 -> Type[0])` points to
`i32` and expects `Type[n]` or an arrow between kinds. If a constructor on
ordinary types was intended, use `(F : Type[0] -> Type[0])`. Tuple and unit
parts can lack an independent range. The diagnostic leaves the actual kind
empty when the checker could not obtain it. Binding values and loop
initializers retain their position ahead of their annotations in check order.

When an existing check parses a struct field or a constructor parameter, an
invalid kind arrow points to the first rejected part of that annotation.
The related label is the struct name or the constructor name in its original
declaration, including across renamed imports and re-exports. For example,
`make : (x : (Type[0] -> i32)) -> Choice` points to the rejected `i32`
inside the arrow and relates `make`. Construction, projection, matching, and
layout may read these annotations when needed. An unused declaration may still
compile, and field counts or constructor arity can fail before type parsing.

Closed aliases use `ETYPE002` for nominal argument counts/kinds, incomplete
nominal types, and handle payload counts/kinds. Counts are the frontend type
arguments, not runtime fields. Arguments resolve in the existing order before
nominal count/kind checks; this does not promise that count errors precede an
invalid nested argument. Kind mismatches display only the kind already obtained
by the failing check, using bounded `Type[n]`/arrow spelling. A related label
identifies the original nominal declaration (when applicable), and another
identifies the closed alias being checked. A bounded note retains that alias's
expanded type. Nested alias tokens are attributed to the actual alias use in
the current target, never coordinates copied from a dependency's buffer.

Function parameter and result annotations also use `ETYPE002` when the existing
source checker rejects a nominal or bound type constructor's argument kind or
application count. The primary label uses the observed annotation argument, or
the application callee for a count mismatch; tuple/unit arguments can have no
independent range. The original nominal declaration, or the original bound type/kind parameter,
is a related location.
Nested checks retain their original order, so an invalid earlier argument can
precede a later count mismatch. Counts include frontend type arguments. These
signature checks do not add validation to local annotations or generated types.
For example, given `Maybe : Type[0] -> Type[0]`, the parameter annotation
`(x : Maybe Type[0])` is rejected with expected `Type[0]`, actual `Type[1]`
and a label on `Type`. If the intended element is an integer, changing it to
`(x : Maybe i32)` repairs that kind error. An annotation `Maybe i32 i32`
instead reports one expected type argument and two supplied; removing the extra
argument repairs the count. These examples assume the names are declared and
do not propose changes to ownership handling.

Nominal constructor calls use `EARG001` for argument counts (frontend parameters
and runtime payloads together), `ETYPE002` for rejected frontend type/kind
arguments, and `ETYPE001` for payload type mismatches. Counts keep the existing
`constructor arity` cause and are checked before any arguments are evaluated;
visibility and legacy `type(rc)` checks still precede the count check. Other
arguments are checked in their original order. The primary location is the
available call/argument span. A related location points to the original
constructor name for count failures, or its parameter annotation/binder for
kind and payload failures. Unit or unnamed arrow parameters can lack a range;
no nearby declaration is substituted. Re-exports preserve the original source
snapshot. Existing ownership failures while evaluating an argument keep their
own diagnostic and witness.

For example, given `#type Box : Type[0] { make : i32 -> Box, }`,
`Box::make` reports one expected argument and zero supplied. Passing `1i32`
repairs that count. `Box::make true` instead reports expected `i32`, actual
`bool`, and labels the original `i32` parameter. Given
`#type Maybe : Type[0] -> Type[0] { none : (T:Type[0]) -> Maybe T, }`,
`Maybe::none Type[0]` is rejected as a frontend type argument; use
`Maybe::none i32` when an integer element was intended. These repairs address
the shown argument contract; the surrounding program must still obey ownership.

Builtin signature annotations for `Rc`, `LeakBox`, `OwnedSlots`, `Array`,
`ArrayVL`, `ArrayVLPTX`, `DeviceView`, `SharedView`, and file descriptors use
`ETYPE002` at their existing kind/count, element, or target rejection sites.
Nested array/OwnedSlots arguments retain an available child annotation range;
a unit or arrow without a source range still reports `position unavailable`.
The related function contract is the original declaration name, or its explicit
effect token. A renamed import does not move a dependency's invalid signature
to the importing file. A CPU/PTX restriction here remains a type-annotation
failure; `ETARGET001` continues to describe a host call to a PTX function.

Malformed `Type` universe applications and `Array`/`ArrayVL` arity or fixed
lengths also use `ETYPE002` in the checker, in closed-alias targets, and
when parsing a nominal member type. A fixed-length failure labels the observed
numeric or other length operand, even when numeric suffix normalization combines
syntax nodes. The length is checked before the array element, as before.
Closed aliases relate the rejected target to the alias declaration. Parse
failures state the required shape and keep their original cause, without
inventing an evaluated actual value. Standalone internal type parsing retains
its existing unstructured errors; other declaration/parser paths are not all
migrated by this change.

For example, `Rc Type[0]` in a signature is rejected because the supplied
universe value has kind `Type[1]`; `Rc i32` is a valid concrete payload shape.
`Array i32 -1i32` is rejected at the negative length; `Array i32 2i32` repairs
that restriction. `SharedView bool` violates its i32/f32 element requirement
before the target check; selecting `SharedView i32` still requires a PTX
function. These examples assume the corresponding builtin names are bound.
They do not remove payload constraints, static evidence requirements, or
ownership obligations.

Other nominal annotation paths and builtin-specific runtime
argument/evidence checks retain their existing formats unless they use one of
the shared checks above. No change to static evidence, ownership, target or
evaluation rules is implied.

For named ownership failures, a block exit can be the empty range immediately
following its observed closing brace. Explicit return, break and continue edges
use their recorded statement ranges. An owner left live on a loop break,
continue or fallthrough uses `EOWN002`; mismatched continuing branches inside a
loop use `EOWN003`. Loop capture uses `EOWN004` at the attempted owner use.
State-transfer binders are labeled as the current owner origin rather than
attributing an earlier owner's definition or consumption to the new owner.
Tuple/constructor decomposition labels use their available binder/arm ranges;
individual subpatterns do not always have separate source metadata.

Branch diagnostics retain both static path witnesses, even for a literal
condition. A branch label uses an observed block or match-arm range; an implicit
else has no invented source label. Only continuing paths participate in the
existing merge rule; returning or diverging paths retain their existing
behavior. A loop witness describes one static iteration and never expands a
backedge. Witness notes still contain binding identities, events and path
frames subject to their existing display bounds. These observations do not
imply a safe automatic repair: no copying or unconditional freeing is advised.

Discarding an owned expression result, wildcard-bound owner, or an owned field
omitted by projection uses `EOWN005`. It displays the bounded readable type.
An expression may expose only its callee token; standalone if/loop results use
their observed constructs. Wildcard subpatterns and implicitly dropped fields
have no separate source span in the current AST, so these diagnostics report
`position unavailable` instead of selecting a sibling binder, match arm or
receiver as the lost value. Unnamed discarded values have no binding witness;
no invented binding identity or consumption site is added.

Effect diagnostics preserve the existing first failing rule. `EEFFECT001`
covers an IO-containing `=` binding, an IO return operand, and IO arguments
inside owned array/OwnedSlots operations. The label identifies the enclosing
expression that needs sequencing; for a nested call it may point at the outer
callee, rather than the inner IO call. A tuple without an independent span
still reports `position unavailable`. `EEFFECT002` covers `<-` in a value
function, calling an IO function from a value function, and using a standard
descriptor without IO. Other builtin checks that combine effect and argument
requirements retain their existing format.

Related contract labels use the original function's explicit `IO`/`PTX` token,
or its declaration name for a value function. Renamed imports and re-exports
retain the original dependency file and snapshot; they do not relabel a pure
outer call as the cause of a nested argument's effect. A host-to-PTX call uses
`ETARGET001`; device-side target validation retains its existing format. These
labels do not imply that adding an effect annotation, changing `=` to `<-`, or
moving an operation across targets is sufficient to repair the program.

Compilation syntax failures retain the failed buffer even when no AST was
produced. Function, entrypoint, module and closed type-alias expectations,
block/let expectations and term delimiters report the token at the failed
cursor; missing closing delimiters can point to the empty range at EOF,
including trailing comments and CRLF. Lexer errors retain their original exact
ranges. Other parser branches still have legacy construct-start anchors;
these are explicitly distinguished from exact failure spans and show
`position unavailable` in the shared renderer. Their original message and
snapshot remain available. Syntax expectations are stated in the message;
no guessed replacement or repair is offered. Standalone parser and formatter
APIs keep their existing display format; this renderer applies to compilation
commands and compiler errors converted from snapshot-bearing parser errors.

The snippet view escapes non-ASCII scalars (for example `猫` as `\u{732b}`) and
terminal controls. It expands tabs to four-column stops **in that escaped
view**, so caret widths do not depend on terminal font or Unicode width rules.
These displayed cell widths are distinct from the source column in the location.
CRLF line endings are preserved in snapshots; the trailing CR is hidden in an
excerpt. Empty EOF ranges show one caret, including on a final empty line.

Output is bounded: an excerpt shows at most 100 cells around the marked range,
with ellipses for cropped text; a multiline range shows its first and last
covered lines. Up to four related labels, eight notes, and 64 lines per note
are rendered, with explicit omission messages. Header/type/note/help strings
are truncated with `...` when long. Structured fields retain their original
contents, except type spelling itself bounds traversal to 128 nodes and 16
levels, and names to 160 scalars, marking omitted content with `...`. This
bounds diagnostic construction as well as its displayed width. No color or
terminal escape sequences are emitted by this renderer.

These changes affect reporting only. They do not change syntax, type/effect or
ownership acceptance rules, recommend copying an owner, or add implicit cleanup.
A failed parse or source check happens before ELF/PTX/source-map publication; no new
artifact is published and an existing ELF is left intact.
