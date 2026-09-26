# GPT-2 prefix reader

The current executable opens `projects/gpt-2/.local/model.safetensors`, reads its
first eight bytes, and checks the existing expected header length (14283). It
does not load tensors or execute GPT-2 inference. A short read or missing file
returns status 1. Path, string, and byte-buffer owners are explicitly freed.

From `felis-lang/`:

```sh
cargo run -p neco-rs -- build projects/gpt-2
projects/gpt-2/gpt-2-bin/.neco/main
```

The [owned IO guide](../../docs/owned-io-ptx.md) describes the signatures. No
multi-buffer CUDA API is needed for this supported prefix-reading scope.
