# Local model data across workspaces

Run the commands here from the published `felis-lang/` directory, with Bash 4+,
GNU coreutils, jq and a local filesystem supporting hard links for the cache.
Downloading new files also requires curl. Model preparation is explicit;
ordinary Cargo/neco builds and tests do not search the cache or download data.
The runtime continues to read `projects/<project>/.local/`.

## Layout and ownership

Keep verified upstream files in the shared cache and generated files in the
workspace. To migrate a verified regular source file, publish it through the
project staging procedure. Once the cache verifies, move the original to a
workspace-local backup and run restore to create its link. Restore reports
occupied destinations so each file can be migrated individually.

## Publication, removal and s4

Keep `.local` and cache contents out of source control and published copies.
When copying the public tree, exclude every `.local` directory and do not follow
symlinks into model data. Existing ignore rules remain required. In s4, moving an
already tracked identity into an ignored path does not untrack it; check the full
s4 diff for additions or renames of model data. Local-only symlinks require an
ignored **parent** directory. s4 snapshots/exports do not save their targets, and
mount shutdown or workspace switches can lose ignored local files and links.
Recreate links and regenerate derived outputs when necessary; back up any
irreplaceable local work separately. This guide is complete within the published
tree and needs no private change records.

Manual cache deletion breaks every referencing workspace's symlinks. Stop readers
before explicit repair or removal, then restore verified cache files and reconnect
selected links using the PLaMo preparation procedure below. Cache entries are reproducible
upstream inputs, never the sole storage for handwritten data. A new revision gets
a new directory; do not overwrite an old revision while a runtime or validator
may be reading it. There is no implicit download or repair on a failed runtime read.

## PLaMo 3 Translate 0.8B

The [PLaMo source-contract project](../projects/plamo-3-translate-0.8b/README.md)
pins twelve upstream files at
`8b4d42855622093e610ba9b90c2d2b59f8d5c15d`. Its tokenizer is custom Python plus
`tokenizer.jsonl`; there is no `tokenizer.json`. Both `LICENSE/en` and `LICENSE/ja`
are required upstream inputs. The PLaMo scripts support these nested paths.

For offline reuse, run the following from the published root. This checks
every cached file before creating any missing workspace links.

```bash
project=projects/plamo-3-translate-0.8b
bash "$project/tools/model.sh" restore
```

If the cache is missing files, use a private staging directory. Only
`fetch` uses the network. It uses curl over HTTPS and verifies each download
against the pinned size and SHA-256 before installing it in staging.
`publish` checks the whole inventory and copies verified files into the
cache without replacing existing entries.

```bash
project=projects/plamo-3-translate-0.8b
stage=$(mktemp -d) || exit 1
printf 'Private staging directory %s\n' "$stage"
bash "$project/tools/model.sh" fetch "$stage" &&
  bash "$project/tools/model.sh" publish "$stage" &&
  bash "$project/tools/model.sh" restore
```

Allow about 1.8 GB each for staging and the cache. Reuse the same staging
directory to retry an interrupted download. Once restore succeeds, the
staging copy can be discarded. Inspect any reported conflict individually.

After either restore path, [validate the checkpoint with Felis](../projects/plamo-3-translate-0.8b/README.md#validate-the-checkpoint).

The shared root is
`$HOME/.cache/felis-lang-dev/models/plamo-3-translate-0.8b/<revision>/`.
Keep both `.local` and `.local/LICENSE` as real workspace-specific directories,
with one absolute symlink per verified upstream file. Cache files must be regular
files, with no symlink ancestors. Restoration preflights every source and local
destination before creating links; occupied files, directories, different links
or broken links require individual inspection. Generated reference JSON, venvs
and other derived outputs remain in the workspace. These tools neither repair
nor replace inputs; an IO failure may leave completed verified files/links.
Exclude every `.local` and never follow its links when publishing. Normal
validation does not download or execute the acquired custom Python. Independent
reference execution is explicit and follows the project's fixed environment.
For runtime setup and validation, see the [PLaMo README](../projects/plamo-3-translate-0.8b/README.md).
