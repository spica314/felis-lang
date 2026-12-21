#!/bin/sh
# Invoked by x from the repository root.
set -eu

fail() {
    printf 'x plamo run: %s\n' "$*" >&2
    exit 2
}

from=-
to=en
host=127.0.0.1
port=8080
gpu=0
image=localhost/plamo-openai:dev
while [ "$#" -gt 0 ]; do
    case $1 in
        --from|--to|--host|--port|--gpu|--image) ;;
        *) fail "unknown option: $1" ;;
    esac
    case ${2-} in
        ''|--*) fail "missing value for $1" ;;
    esac
    case $1 in
        --from) from=$2 ;;
        --to) to=$2 ;;
        --host) host=$2 ;;
        --port) port=$2 ;;
        --gpu) gpu=$2 ;;
        --image) image=$2 ;;
    esac
    shift 2
done

case $image in -*) fail 'invalid image reference' ;; esac
case $gpu in *[!0-9]*) fail 'expected a numeric GPU index' ;; esac
case $port in *[!0-9]*|??????*) fail 'invalid port' ;; esac
[ "$port" -ge 1 ] && [ "$port" -le 65535 ] || fail 'port must be in 1..65535'
case $host in *[!0-9.]*|.*|*..*|*.) fail 'expected an IPv4 address' ;; esac
IFS=.
set -- $host
unset IFS
[ "$#" -eq 4 ] || fail 'expected an IPv4 address'
for octet do
    [ "${#octet}" -le 3 ] && [ "$octet" -le 255 ] || fail 'invalid IPv4 address'
done

project=projects/plamo-3-translate-0.8b
resolve_model() {
    file=$project/.local/$1
    if [ ! -f "$file" ] || [ ! -r "$file" ]; then
        printf 'x plamo run: missing or unreadable %s. See %s/README.md#prepare-the-model\n' "$file" "$project" >&2
        exit 1
    fi
    realpath -e -- "$file"
}

# Resolve absolute workspace links on the host. Expose only the two inputs.
weights=$(resolve_model model.safetensors)
tokenizer=$(resolve_model tokenizer.jsonl)
exec podman run --rm --init -p "$host:$port:8080" --device "nvidia.com/gpu=$gpu" \
    --userns=keep-id:uid=65532,gid=65532 --read-only \
    --tmpfs /tmp:rw,nosuid,nodev,mode=1777 \
    -v "$weights:/model/model.safetensors:ro" \
    -v "$tokenizer:/model/tokenizer.jsonl:ro" \
    "$image" "$to" "$from" 8080
