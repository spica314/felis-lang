# Source positions and CPU range sidecars

The Rust bootstrap retains the immutable UTF-8 source read by its package
parser. Investigation uses this snapshot, even if a source file changes or is
removed after parsing. It does not reread a file to construct a snippet.
This metadata changes no Felis syntax, ownership rules or executable ABI.

From `felis-lang/`, dump the ordinary verified common IR or opt into origins:

```sh
cargo run --offline -p neco-rs --example dump_ir -- tests/testcases/hello-world
cargo run --offline -p neco-rs --example dump_ir -- --origins tests/testcases/hello-world
cargo run --offline -p neco-rs -- build tests/testcases/hello-world \
  -o /tmp/hello-world --source-map /tmp/hello-world.sources.json
```

The public Rust APIs are `dump_path_core_ir(input, include_origins)` and
`compile_path_to_elf_with_source_map(input, output, source_map)`. Ordinary
`compile_path_to_elf` and CLI build/run/test require no sidecar. Source metadata
on/off yields identical executable bytes for the same input and startup mode.
Both kernel-start and libc-start use final code segment ranges. PTX code maps,
DWARF, stack traces, a debugger protocol and LSP integration are outside this
interface.

## Coordinates and identity

`neco_rs_parser::source_map::SourceMap` registers each source instance with a
compilation-local `SourceFileId`. Duplicate display labels do not merge file
identities. Production labels are the package label and package-relative path;
host absolute roots are omitted. Package discovery and symlink rules are
unchanged. IDs have no meaning across compilations.

`SourceSpan` is a half-open UTF-8 byte range `[start,end)`. The map rejects
unregistered files, reversed/out-of-bounds ranges and endpoints inside a UTF-8
character. An empty span at EOF is valid. Parser `FilePos` remains zero-based
row/Unicode scalar column. Conversion uses the snapshot's line index. User
positions are one-based Unicode scalar columns; tabs count as one scalar.
`display_column` separately expands tabs at an explicit positive tab width.
CRLF is retained byte-for-byte: CR counts as a scalar and LF begins a new row.
These coordinates are not UTF-16 positions.

The parser retains exact block/brace, if/loop/match, match arm, statement
(including break/continue), declaration/binder token, qualified path and literal
token ranges. A call uses its callee token/path range; a field or method use may
use the retained receiver token. Alias expansion reanchors the expanded closed type to the original alias-use
path range; declaration coordinates from another file are not reused at the
call site. These are token ranges, not inferred whole
expression ranges. Tuple/Unit and some generated forms have no independent
range. An unlocated/generated node is explicitly marked; it never acquires a
fabricated row zero or the next operation's location.

`ParsedSourceFile.source` is `Some(SourceText)` for parsed files. Synthetic AST
clients may use `None`. `ParsedSourceFile::replace_source` atomically reparses
text, tokens and syntax and updates the snapshot; `append_source` reparses the
retained text plus new declarations. Both preserve the old state on parse
failure. Clients replacing or combining source ASTs must update their source
snapshot as well; use these methods rather than attaching spans to an unrelated
buffer. New AST `span` fields are optional; compiler-created
syntax uses `None`. `Block.statement_spans` parallels parsed statements;
synthetic blocks may leave it empty. `Literal<T>` holds the literal value and
its token span. Use `.into()` for a generated literal or `.value` for its
contents. These public Rust AST changes require struct literal/exhaustive
consumer updates; they do not change Felis source compatibility.

## Checked nodes and IR

Each prepared checked body has a compilation-local context ID and local node
indices. Specializations retain original ranges while keeping distinct contexts.
Inline and deferred bodies retain their own context/node pair, independently of
the runtime function receiving their code. This is a source metadata view of the
existing checked nodes, not a new type/effect/evidence analysis.

`Module.source_origins` associates functions, blocks, instructions, regions,
terminators, successor edges, checked nodes and checked type arguments with
`SourceOrigin`. Explicit type-argument positions are parallel metadata on the
existing checked call; inferred arguments can have no source token. They create
no runtime operand. Trait implementation methods keep the containing parsed
file before dispatch renames them.
`source_node_links` connects emitted instructions/terminators to checked nodes.
An origin may combine a source span with a generated reason. Type-specialized
payload callbacks identify their payload type and, for a nominal payload with a
source declaration, its declaration token. Shared callback bodies never inherit
the first caller's position; each call instruction keeps its own origin.

`SourceOrigin::merge` preserves a selected primary position and deduplicates
supplementary positions in source order, keeping at most eight and recording
omission. Consumers changing instruction order or identity must update the
subject tables along with the IR; cloning a complete module retains its metadata.
`Module.validate_source_metadata` independently checks subjects, ranges, links
and supplementary metadata. Ordinary `verify`/`verify_owned` continue to accept
source-free handwritten IR. `VerifiedModule::dump()` retains its format;
`dump_with_origins()` adds validated origin records. Verifier diagnostic display
includes an available logical source location or explicitly states that its
origin has no source location. This is separate from source-checker diagnostics.

## Sidecar v1

The output is UTF-8 JSON with these top-level fields:

- `version`: currently `1`; reject unknown versions.
- `elf_sha256`: lowercase SHA-256 of the exact finalized ELF bytes. A consumer
  must compare this before using any range. A path or timestamp is insufficient.
- `segments`: executable PT_LOAD program-header `id`, `virtual_address`,
  ELF `file_offset`, and file-backed `length`.
- `sources`: compilation-local `id`, `logical_name`, source `sha256` and `bytes`.
- `checked_contexts`: context `id` and resolved `declaration` name.
- `origins`: structured `subject` and `origin` (optional `span`, optional
  `generated_reason`, `supplementary`, `supplementary_omitted`).
- `checked_node_links`: IR `subject` and originating `checked_node`.
- `elided_checked_nodes`: nodes with no directly emitted IR instruction or
  terminator. They receive no artificial PC range. A block here can still
  contain children with code.
- `ranges`: `subject` (or null for startup), optional `generated_reason`,
  `segment`, `offset`, `length`, `elided`.

Subject keys use the following fields:

| `kind` | Identity fields |
| --- | --- |
| `function` | `function` |
| `block`, `terminator` | `function`, `block` |
| `instruction`, `edge` | `function`, `block`, `index` |
| `region` | `function`, `index` |
| `checked-node` | `context`, `index` |
| `checked-type-argument` | `context`, `node`, `index` |

Checked type arguments are frontend metadata and have no CPU range. Resolve
logical source names to snapshots matching their recorded source SHA-256 before
displaying external snippets; a file subsequently edited on disk is not that
build's snapshot.

Range offsets are relative to the named code segment. A virtual PC is the
segment virtual address plus offset; an ELF file offset is its file offset plus
offset. Zero-length ranges are elided operations and must not be attributed to
the following machine instruction. A subject may have multiple ranges. A whole
IR operation can emit checks, calls or cleanup; no one-to-one mapping to x86
instructions is promised. Branch parallel copies belong to their terminator.
Prologues, startup shims, Rc ABI views and native import stubs have generated
reasons. Current fixups patch fixed-width fields without changing range lengths;
a length-changing backend must resolve new symbolic anchors after layout.

Both ELF and map are generated before publication and staged at their target
parents. The previous map is removed before the ELF is replaced. Publication
is not atomic across the two files: a failure can leave a new ELF without a map,
but an old map is not left beside a newly published ELF by this paired API.
Failures return an error; temporary files are cleaned up. ELF and map paths must
be distinct. Consumers must still check the hash, including after an ordinary
build that did not request a map. There is no implicit sidecar discovery.

No external Rust crate, process, JSON library or hash executable is required by
normal compilation. JSON escaping and SHA-256 are implemented in Rust. Test-only
comparisons use the existing JSON parser and the host `sha256sum` command.
