# PLaMo OpenAI-compatible translation server

Built with PLaMo. `plamo-openai` loads the model once and processes requests
serially on an NVIDIA GPU. It supports two OpenAI-compatible endpoints.

- `GET /v1/models` lists `plamo-3-translate-0.8b`.
- `POST /v1/chat/completions` translates one text message with role `user`.

**The server listens on all IPv4 interfaces (`0.0.0.0`) without authentication
or TLS.** For local use, [publish only on loopback with Podman](#run-with-rootless-podman).
Restrict network access before starting the native process.

## Build the native server

[Obtain the pinned model files](README.md#prepare-the-model) first.
At startup the server checks the size and SHA-256 of `tokenizer.jsonl`,
builds the vocabulary once in memory and checks its digest before loading
the model. No vocabulary file is written or required.
For a container build, skip to [Podman](#run-with-rootless-podman).
For direct execution, build from the Felis repository root.

```sh
project=projects/plamo-3-translate-0.8b
cargo build --offline --release -p neco-rs
target/release/neco-rs build "$project/plamo-openai" -o "$project/.local/plamo-openai"
```

## Run directly

```sh
CUDA_VISIBLE_DEVICES=0 "$project/.local/plamo-openai" \
  "$project/.local/tokenizer.jsonl" "$project/.local/model.safetensors" en -
```

The binary takes `TOKENIZER.jsonl CHECKPOINT TARGET SOURCE_OR_DASH [PORT [MAX_CONNECTIONS]]`.
Configure the language pair at startup (for example `en ja` or `ja en`).
Use `-` to omit the source language. The default port is 8080.
The server writes `R` followed by a newline to stderr when ready. If specified,
`MAX_CONNECTIONS` makes it release the model context and exit after that many
connections. Each connection handles one request.

## Run with rootless Podman

From `felis-lang/`, compile neco-rs and the server inside containers.
Use `make ENGINE=docker` with the same targets for a local Docker build.
The [Dockerfile](Dockerfile) copies the server from the builder and runtime
libraries and notices from pinned distroless cc-debian13 into scratch.
NVIDIA CDI supplies the driver at runtime.

```sh
./x plamo build
```

[Prepare the pinned model files](README.md#prepare-the-model) before running.
Start the server in the foreground with the default target language (English)
and no source language hint:

```sh
./x plamo run
```

For English to Japanese on host port 8081:

```sh
./x plamo run --from en --to ja --port 8081
```

Use `./x plamo run --help` for all options. The default image is
`localhost/plamo-openai:dev`. To use a separate tag, build with
`TAG=demo ./x plamo build` and run with
`./x plamo run --image localhost/plamo-openai:demo`.
Select an NVIDIA CDI index from `nvidia-ctk cdi list` with `--gpu` (default 0).

The wrapper publishes container port 8080 on `127.0.0.1:8080` by default.
Only use `--host 0.0.0.0` after restricting access to the unauthenticated
server. The wrapper resolves the two model files on the host so absolute
links into the shared cache work. It does not download or replace files.
The UID mapping lets the non-root server read owner-only files. Podman uses
`--init` to forward signals so Ctrl+C stops the server. The temporary
CUDA JIT cache is discarded when the container exits.

The equivalent default Podman command is:

```sh
project=projects/plamo-3-translate-0.8b
weights=$(realpath -e "$project/.local/model.safetensors") || exit 1
tokenizer=$(realpath -e "$project/.local/tokenizer.jsonl") || exit 1
podman run --rm --init -p 127.0.0.1:8080:8080 --device nvidia.com/gpu=0 \
  --userns=keep-id:uid=65532,gid=65532 --read-only \
  --tmpfs /tmp:rw,nosuid,nodev,mode=1777 \
  -v "$weights:/model/model.safetensors:ro" \
  -v "$tokenizer:/model/tokenizer.jsonl:ro" \
  localhost/plamo-openai:dev en - 8080
```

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

The server pre-packs FP16 weights for QKV and attention output projections
at startup, in addition to the gate/up and down projections. These two
additional caches use up to 204 MiB of GPU memory. If a cache allocation
fails, the affected projection packs its weights during prefill.

The server retains the two most recently used sets of CUDA prefill modules.
This avoids reloading kernels when switching between short and long requests.
Each request still computes the full prompt and starts with a fresh KV state.

The GPU processes the prompt in one prefill pass. Local attention heads see
at most the latest 2,048 tokens at each position. Full attention heads see
the entire causal prefix. The server rounds GPU workspace capacity up to
32 rows. Prompts of up to 2,048 tokens share a short workspace. Longer
prompts use a compact workspace that shrinks when the requested capacity
falls below half its size.

The server can keep both workspaces while the compact one holds at most
8,192 rows. Together they use up to 794 MiB. Larger compact allocations
release the short workspace first and are released in turn on a switch
back to short prompts. At 32K, the workspace
alone takes about 1.88 GiB in addition to model weights, caches and CUDA
runtime allocations.

Streaming responses use server-sent events (SSE). Concatenate the text in
`choices[0].delta.content` and read the finish reason in the final choice.
The stream ends with `data: [DONE]`.
