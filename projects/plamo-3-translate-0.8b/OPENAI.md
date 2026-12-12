# PLaMo OpenAI-compatible translation server

Built with PLaMo. `plamo-openai` loads the model once and processes requests
serially on an NVIDIA GPU. It supports two OpenAI-compatible endpoints.

- `GET /v1/models` lists `plamo-3-translate-0.8b`.
- `POST /v1/chat/completions` translates one text message with role `user`.

**The server listens on all IPv4 interfaces (`0.0.0.0`) without authentication
or TLS.** For local use, [publish only on loopback with Podman](#run-with-rootless-podman).
Restrict network access before starting the native process.

## Build the server

[Prepare the model and vocabulary](README.md#prepare-the-model) first.
From the Felis repository root, build the executable for either deployment.

```sh
project=projects/plamo-3-translate-0.8b
cargo build --offline --release -p neco-rs
target/release/neco-rs build "$project/plamo-openai" -o "$project/.local/plamo-openai"
```

## Run directly

```sh
CUDA_VISIBLE_DEVICES=0 "$project/.local/plamo-openai" \
  "$project/.local/native-vocab.plt2" "$project/.local/model.safetensors" en -
```

The binary takes `PLT2 CHECKPOINT TARGET SOURCE_OR_DASH [PORT [MAX_CONNECTIONS]]`.
Configure the language pair at startup (for example `en ja` or `ja en`).
Use `-` to omit the source language. The default port is 8080.
The server writes `R` followed by a newline to stderr when ready. If specified,
`MAX_CONNECTIONS` makes it release the model context and exit after that many
connections. Each connection handles one request.

## Run with rootless Podman

Build the Linux x86-64 executable and prepare the two model files as above.
The [Dockerfile](Dockerfile) packages the prebuilt executable. It copies the
dynamic loader, runtime libraries and notices from a pinned distroless
`cc-debian13` image into a scratch image. The NVIDIA driver and CUDA Driver API
library come from the host via NVIDIA CDI. The image needs no CUDA toolkit.

Run from `felis-lang/`. Stage only the executable and license files in a fresh
build context. Keep the model, vocabulary, links and other local data outside it.

```sh
project=projects/plamo-3-translate-0.8b
context=$(mktemp -d) || exit 1
cp "$project/.local/plamo-openai" LICENSE-MIT LICENSE-APACHE \
  std/std_unicode/UNICODE-LICENSE.txt "$context/"
podman build --layers=false -t localhost/plamo-openai:local -f "$project/Dockerfile" "$context"
rm "$context/plamo-openai" "$context/LICENSE-MIT" "$context/LICENSE-APACHE" "$context/UNICODE-LICENSE.txt"
rmdir "$context"
```

Select a GPU listed by `nvidia-ctk cdi list`. Resolve the checkpoint link on the
host. The UID mapping lets the non-root server read owner-only files without
changing permissions on the shared cache. Stage the vocabulary separately on
a local filesystem because some workspace mounts deny access from a user
namespace. Both files are mounted read-only.

```sh
project=projects/plamo-3-translate-0.8b
runtime=$(mktemp -d) || exit 1
vocab="$runtime/native-vocab.plt2"
cp "$project/.local/native-vocab.plt2" "$vocab"
weights=$(realpath -e "$project/.local/model.safetensors")
podman run --rm -p 127.0.0.1:8080:8080 --device nvidia.com/gpu=0 \
  --userns=keep-id:uid=65532,gid=65532 --read-only \
  --tmpfs /tmp:rw,nosuid,nodev,mode=1777 \
  -v "$vocab:/model/native-vocab.plt2:ro" \
  -v "$weights:/model/model.safetensors:ro" \
  localhost/plamo-openai:local en - 8080
unlink "$vocab"
rmdir "$runtime"
```

The example publishes the container port on host loopback. To accept remote
connections on all host IPv4 interfaces, use `-p 0.0.0.0:8080:8080` after
restricting access. The default arguments are `en - 8080`. For English to
Japanese on host port 8081, use `-p 127.0.0.1:8081:8080` and `ja en 8080`.
The temporary CUDA JIT cache is discarded when the container exits.

## Request format and limits

After the server reports `R`, run this in a second terminal for a streaming
translation with the language pair selected at startup.

```sh
curl -NsS http://127.0.0.1:8080/v1/chat/completions \
  -H 'Content-Type: application/json' \
  -d '{"model":"plamo-3-translate-0.8b","messages":[{"role":"user","content":"猫は窓のそばで眠っています。"}],"max_tokens":16,"stream":true}'
```

Omit `stream` or set it to `false` for a complete JSON response. The endpoint
accepts one of `max_tokens` or `max_completion_tokens` (default 1).
The **tokenized PFML3 prompt plus the requested generation** must fit within
**32,768 tokens**, including template tokens. Requests beyond that budget
receive HTTP 400. Generation is greedy and can stop at EOS before the requested
count. The input and the rendered prompt each have a 2 MiB UTF-8 limit.
The server rejects extra request fields, multiple messages and non-string
content. Completion IDs are local to a server process. The `created` field
uses 0 as a placeholder.

Streaming responses use server-sent events (SSE). Concatenate the text in
`choices[0].delta.content` and read the finish reason in the final choice.
The stream ends with `data: [DONE]`.
