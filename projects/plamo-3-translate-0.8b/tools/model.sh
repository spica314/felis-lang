#!/usr/bin/env bash
# Explicit preparation of the pinned PLaMo sources on Linux.
set -euo pipefail
umask 077

die() { printf '%s\n' "$*" >&2; exit 1; }
usage() { die "usage: bash tools/model.sh {fetch STAGING | publish STAGING | restore}"; }

# Check every ancestor before creating anything, including dangling links.
check_dir() {
    local path=$1
    while [[ $path != / ]]; do
        if [[ -L $path || ( -e $path && ! -d $path ) ]]; then
            die "expected a real directory: $path"
        fi
        path=${path%/*}
        path=${path:-/}
    done
}

verify() {
    local path=$1 size=$2 hash=$3 sum
    [[ -f $path && ! -L $path ]] || die "expected a regular file: $path"
    [[ $(stat -c %s -- "$path") == "$size" ]] || die "wrong size: $path"
    sum=$(sha256sum < "$path")
    [[ ${sum%% *} == "$hash" ]] || die "wrong SHA-256: $path"
}

action=${1:-}
case $action in
    fetch|publish)
        [[ $# == 2 && -n $2 ]] || usage
        stage=$(realpath -ms -- "$2")
        check_dir "$stage/LICENSE"
        ;;
    restore) [[ $# == 1 ]] || usage ;;
    *) usage ;;
esac

root=$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd -P)
# Parse the same snapshot that was checked. Command substitution normally
# strips trailing newlines, so append a sentinel until the bytes are captured.
manifest=$(cat "$root/model-files.json" && printf .)
manifest=${manifest%.}
sum=$(printf %s "$manifest" | sha256sum)
[[ ${sum%% *} == 794d7860f97fd8a2983039155b46fa40769540e76a98ef180e190be9d10519c3 ]] ||
    die "unexpected model-files.json"
revision=$(jq -er '.revision' <<< "$manifest")
entries=$(jq -er '.files | to_entries[] | [.key,.value.size_bytes,.value.sha256,.value.url] | @tsv' <<< "$manifest")
cache=${HOME:?}/.cache/felis-lang-dev/models/plamo-3-translate-0.8b/$revision
local_dir=$root/.local
case $action in
    fetch) dest=$stage ;;
    publish) dest=$cache ;;
    restore) dest=$local_dir ;;
esac
if [[ $action != fetch ]]; then
    [[ $HOME == /* ]] || die "HOME must be absolute"
    check_dir "$cache/LICENSE"
fi
check_dir "$dest/LICENSE"

# Only skip entries that actually passed preflight. A competing creator
# after preflight must cause ln to fail, even for a dangling symlink.
declare -A verified=()
while IFS=$'\t' read -r name size hash url; do
    case $action in
        publish) verify "$stage/$name" "$size" "$hash" ;;
        restore) verify "$cache/$name" "$size" "$hash" ;;
    esac
    target=$dest/$name
    if [[ -e $target || -L $target ]]; then
        if [[ $action == restore ]]; then
            [[ -L $target && -e $target && $(readlink -- "$target") == "$cache/$name" ]] ||
                die "occupied destination, inspect individually: $target"
        else
            verify "$target" "$size" "$hash"
        fi
        verified[$name]=yes
    fi
done <<< "$entries"

mkdir -p -- "$dest/LICENSE"
tmp=
cleanup() { if [[ -n $tmp ]]; then rm -f -- "$tmp"; fi; }
trap cleanup EXIT
trap 'exit 1' HUP INT TERM
while IFS=$'\t' read -r name size hash url; do
    target=$dest/$name
    if [[ ${verified[$name]:-} == yes ]]; then
        continue
    fi
    if [[ $action == restore ]]; then
        ln -sT -- "$cache/$name" "$target"
        continue
    fi
    tmp=$(mktemp -- "${target%/*}/.prepare-XXXXXXXX")
    if [[ $action == fetch ]]; then
        curl -q --fail --location --proto '=https' --proto-redir '=https' \
            --connect-timeout 30 --speed-limit 1 --speed-time 120 --retry 3 \
            --max-filesize "$size" --output "$tmp" -- "$url"
    else
        cp -- "$stage/$name" "$tmp"
    fi
    verify "$tmp" "$size" "$hash"
    # Atomic, no-replace publication on the destination filesystem.
    ln -T -- "$tmp" "$target"
    cleanup
    tmp=
done <<< "$entries"
printf '%s complete: %s\n' "$action" "$dest"
