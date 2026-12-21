#!/usr/bin/env bash
# Offline integration test with a private HOME and a small synthetic payload.
set -euo pipefail
root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)
work=$(mktemp -d)
trap 'rm -rf -- "$work"' EXIT
export HOME="$work/test home"
export PATH="$work/bin:$PATH"
mkdir -p "$work/bin" "$work/tools"
cd "$work"
script=$work/tools/model.sh
stage="$work/private stage"
revision=$(jq -r .revision "$root/model-files.json")
cache=$HOME/.cache/felis-lang-dev/models/plamo-3-translate-0.8b/$revision

# Substitute only the manifest pin in the isolated copy.
original=$(sha256sum < "$root/model-files.json")
payload=$(printf data | sha256sum)
jq --arg hash "${payload%% *}" '.files[] |= (.size_bytes = 4 | .sha256 = $hash)' \
    "$root/model-files.json" > model-files.json
replacement=$(sha256sum < model-files.json)
grep -q "${original%% *}" "$root/tools/model.sh"
sed "s/${original%% *}/${replacement%% *}/" "$root/tools/model.sh" > "$script"
cat > bin/curl <<'MOCK'
#!/usr/bin/env bash
set -eu
[[ $1 == -q && ${!#} == https://huggingface.co/* ]]
while [[ $1 != --output ]]; do shift; done
printf '%s' "${BODY-data}" > "$2"
echo called >> calls
MOCK
chmod +x bin/curl

reject() {
    if bash "$script" "$@" >log 2>&1; then
        echo "unexpected success: $*" >&2
        exit 1
    fi
}

reject restore
[[ ! -e .local ]]
BODY=oops reject fetch "$stage"
[[ -z $(find "$stage" -type f -print -quit) ]]
[[ -z $(find "$stage" -name ".prepare-*" -print -quit) ]]
bash "$script" fetch "$stage"
bash "$script" fetch "$stage"
[[ $(wc -l < calls) == 13 ]]
printf bad > "$stage/tokenizer_config.json"
reject publish "$stage"
[[ ! -e $cache ]]
printf data > "$stage/tokenizer_config.json"
# Source symlinks and directories are never treated as verified upstream files.
unlink "$stage/tokenizer_config.json"
ln -s "$stage/config.json" "$stage/tokenizer_config.json"
reject publish "$stage"
[[ ! -e $cache ]]
unlink "$stage/tokenizer_config.json"
mkdir "$stage/tokenizer_config.json"
reject fetch "$stage"
rmdir "$stage/tokenizer_config.json"
printf data > "$stage/tokenizer_config.json"

# A bad existing cache entry rejects the entire preflight before other files.
mkdir -p "$cache"
printf oops > "$cache/config.json"
reject publish "$stage"
[[ ! -e $cache/LICENSE ]]
printf data > "$cache/config.json"
bash "$script" publish "$stage"
bash "$script" publish "$stage"

# Every occupied local destination must survive unchanged, with no partial links.
for kind in file directory relative dangling wrong; do
    mkdir -p .local/LICENSE
    occupied=.local/LICENSE/en
    case $kind in
        file) printf keep > "$occupied" ;;
        directory) mkdir "$occupied" ;;
        relative) ln -s "../../test home/.cache/felis-lang-dev/models/plamo-3-translate-0.8b/$revision/LICENSE/en" "$occupied" ;;
        dangling) ln -s /missing/plamo "$occupied" ;;
        wrong) ln -s "$cache/config.json" "$occupied" ;;
    esac
    reject restore
    [[ ! -e .local/model.safetensors && ( -e $occupied || -L $occupied ) ]]
    if [[ $kind == file ]]; then [[ $(cat "$occupied") == keep ]]; fi
    rm -rf .local
done

# Symlink ancestors, including the .local root, are refused before mutation.
ln -s "$cache" .local
reject restore
[[ -L .local ]]
unlink .local
mkdir .local
ln -s "$cache/LICENSE" .local/LICENSE
reject restore
[[ ! -e .local/model.safetensors && -L .local/LICENSE ]]
unlink .local/LICENSE
rmdir .local
mkdir .local
ln -s missing .local/tokenizer_config.json
reject restore
[[ ! -e .local/LICENSE && -L .local/tokenizer_config.json ]]
unlink .local/tokenizer_config.json
printf data > .local/tokenizer_config.json
reject restore
[[ ! -e .local/LICENSE && -f .local/tokenizer_config.json ]]
unlink .local/tokenizer_config.json
bash "$script" restore
bash "$script" restore
[[ $(readlink .local/LICENSE/en) == "$cache/LICENSE/en" ]]
[[ $(find .local -type l | wc -l) == 12 ]]
printf oops > "$cache/LICENSE/ja"
reject restore
reject publish "$stage"
ln -s "$stage" alias
reject fetch "$work/alias/subdir"
printf ' ' >> model-files.json
reject fetch "$work/new"
[[ ! -e new ]]

# A corrupt cache must not create even an empty local tree.
rm -rf .local
reject restore
[[ ! -e .local ]]
printf 'PASS: shell acquisition, cache reuse and no-replace rejection cases\n'
