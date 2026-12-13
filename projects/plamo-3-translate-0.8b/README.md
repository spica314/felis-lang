# PLaMo 3 Translate 0.8B in Felis

Built with PLaMo. This experimental implementation runs translation on an
NVIDIA GPU using Felis and PTX. Choose the [command-line translator](#translate-a-file)
for a single UTF-8 file or the [OpenAI-compatible server](OPENAI.md) for
repeated requests and streaming. Both use greedy decoding. The server keeps
the model loaded between requests.

## Requirements and license

Run the examples from the Felis repository root, where `Cargo.toml` lives.
Use Linux x86-64, the [repository Rust toolchain](../../rust-toolchain.toml),
Bash 4+, GNU coreutils, jq and curl for model preparation, and an NVIDIA
GPU and driver for inference.
The inference executables use the CUDA Driver API. They do not require Python or an ML
framework at runtime.

Review the PLaMo Community License Agreement in
[English](https://huggingface.co/pfnet/plamo-3-translate-0.8b/blob/8b4d42855622093e610ba9b90c2d2b59f8d5c15d/LICENSE/en)
and [Japanese](https://huggingface.co/pfnet/plamo-3-translate-0.8b/blob/8b4d42855622093e610ba9b90c2d2b59f8d5c15d/LICENSE/ja)
before using or redistributing model materials. The Felis source licenses do
not cover the model. The weights and vocabulary are downloaded separately.
Keep `.local/`, including the derived vocabulary, out of published copies
and container images.

## Prepare the model

[model-files.json](model-files.json) pins the revision, sizes and SHA-256
hashes of the [upstream model](https://huggingface.co/pfnet/plamo-3-translate-0.8b/tree/8b4d42855622093e610ba9b90c2d2b59f8d5c15d).
The checkpoint alone is about 1.78 GB. Follow the
[download or offline restore instructions](../../docs/local-model-data.md#plamo-3-translate-08b)
to populate the project's `.local/` directory. This is the only step that
needs access to the model host. The normal preparation and inference steps
require no Python.

### Validate the checkpoint

Run the Felis validator on a CPU. It checks the exact byte lengths and
SHA-256 hashes of the three project contracts and all twelve upstream
files, including the full weights, tokenizer, settings and licenses.
The validator streams the weights in 64 KiB chunks. Success is silent.
A failure exits nonzero and names the affected file.

This check is specific to the pinned revision. Even reformatting a contract
changes its hash. For a revision update, independently review the tensor
schema, tokenizer inventory and settings with `tools/validate_checkpoint.py`
before updating the Felis pins. Normal validation needs no Python or GPU.

```sh
project=projects/plamo-3-translate-0.8b
cargo build --offline --release -p neco-rs
target/release/neco-rs build "$project/plamo-validate-checkpoint" -o "$project/.local/plamo-validate-checkpoint"
"$project/.local/plamo-validate-checkpoint" "$project" "$project/.local"
```

### Compile the vocabulary

With the pinned `tokenizer.jsonl` available locally, this step needs only
the Felis compiler and a CPU. The Felis tool checks the SHA-256 of both
the input and the compiled PLT2 bytes before creating the output file.
Use a new path in a trusted directory. Reuse an existing vocabulary for
the same revision if its SHA-256 matches
`859b17a705d7225bdc713052782ebde0d11a3437180f6c018d26cf064bc234af`.

```sh
project=projects/plamo-3-translate-0.8b
cargo build --offline --release -p neco-rs
target/release/neco-rs build "$project/plamo-prepare-tokenizer" -o "$project/.local/plamo-prepare-tokenizer"
"$project/.local/plamo-prepare-tokenizer" \
  "$project/.local/tokenizer.jsonl" "$project/.local/native-vocab.plt2"
```

For HTTP requests, continue with the [server and Podman guide](OPENAI.md).

## Translate a file

Build the compiler and the single-request executable, then translate Japanese
to English. Replace the sample file with your own UTF-8 text as needed.

```sh
project=projects/plamo-3-translate-0.8b
cargo build --offline --release -p neco-rs
target/release/neco-rs build "$project/plamo-translate" -o "$project/.local/plamo-translate"
input=$(mktemp "$project/.local/input.XXXXXX") || exit 1
printf '%s' '猫は窓のそばで眠っています。' > "$input"
CUDA_VISIBLE_DEVICES=0 "$project/.local/plamo-translate" \
  "$project/.local/native-vocab.plt2" "$project/.local/model.safetensors" \
  en ja 16 "$input"
```

Example output for the sentence above is `The cat is sleeping by the window.`

The last four arguments are target language, source language (`-` to omit),
maximum new tokens and input path. The translation goes to stdout without
a trailing newline. Stderr reports `stop=eos` or `stop=length`.

The CLI accepts 1–64 new tokens. Both the input and the prompt including
the translation template must fit in 4,096 bytes each. The prompt and
requested generation together must fit in 2,048 tokens. The CLI rejects
oversized requests. The server has [different limits](OPENAI.md#request-format-and-limits).

## Offline checks

Run the contract tests without a model, GPU or network connection.

```sh
python3 -B projects/plamo-3-translate-0.8b/tests/test_contract.py
```

The [weight schema](weight-schema.json) and [tokenizer contract](tokenizer-contract.json)
describe the expected model files. These checks cover file formats and input
handling. They do not measure translation quality.
