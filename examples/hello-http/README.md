# Hello HTTP

A small Felis server for Linux x86-64. It listens only on **127.0.0.1**,
handles one blocking connection at a time, and returns `hello, world\n`.
The request reader, response construction, accept loop and cleanup are Felis;
no external HTTP implementation is used.

From the published `felis-lang/` root, using the repository's Rust toolchain:

```sh
cargo build --offline --workspace
cargo run --offline -p neco-rs -- build examples/hello-http
cargo run --offline -p neco-rs -- run examples/hello-http
```

The default port is 8080. The generated executable is
`examples/hello-http/.neco/main`; it also accepts a port and an optional positive
connection limit (both decimal integers, up to 2147483647 for the limit):

```sh
./examples/hello-http/.neco/main 9090
./examples/hello-http/.neco/main 9090 3
# Optional, in another terminal:
curl http://127.0.0.1:9090/
```

Port must be 1..65535. Bad arguments and listen/accept failures report a diagnostic
to stderr and exit nonzero. After listening, stdout receives `R` and a newline
as a readiness marker. Without a limit the server runs until Ctrl-C. With a
limit it closes its listener and exits successfully after that many accepted
connections, counting rejected or failed requests too.

Successful responses are exactly:

```text
HTTP/1.1 200 OK\r\n
Content-Type: text/plain\r\n
Content-Length: 13\r\n
Connection: close\r\n
\r\n
hello, world\n
```

The escapes above denote wire bytes, not literal backslashes. The body is 13
bytes. Each connection is closed after its response; all normal-path buffers
are freed, including on read/send failure. Descriptors are manually closed.
Ctrl-C, fatal traps and allocation failure do not guarantee cleanup.

This is a localhost learning sample, not a general HTTP parser. It requires
`GET SP nonempty-target SP HTTP/1.0-or-HTTP/1.1 CRLF` and a `CRLF CRLF` header
terminator within 4096 bytes, including the terminator. Targets cannot contain
spaces, ASCII control bytes or DEL. Header meanings, Host validation, bodies,
chunked encoding, pipelining, keep-alive, HEAD and routing are not supported.
Bytes after the first terminator are ignored. Malformed/oversized requests,
premature EOF and read errors close the connection without a response. EINTR is
retried; other errors end the connection. Send failures do not produce another
HTTP response. Accept failures other than EINTR terminate the server.

There is no timeout, parallelism, TLS or authentication. A client that sends
nothing can block every other client. Use only for local experiments.

The Rust standard-library integration test needs loopback networking permission:

```sh
cargo test --offline -p neco-rs --test runtime_fixtures hello_http -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_net_helpers -- --nocapture
```

The first checks actual generated ELF traffic and argument errors, fragmented
request lines/terminators, exact capacity, overflow, EOF, rejected requests,
disconnects, repeated connections, the limit and port conflicts. It has bounded
IO/readiness/process waits and always reaps children. The second includes the
existing explicit Python/ptrace fault observer for deterministic short/zero
sends, EINTR, OS failures and allocation/descriptor cleanup; Python is used only
by that explicit observer, not by the server or the HTTP integration test.

For HTTP-specific injected read/send/accept failures and buffer/descriptor
cleanup observations, see the explicit `trace-http.py` commands in the
[repository test guide](../../tests/README.md#hello-http-sample).

The [standard HTTP client](../../docs/the-felis-programming-language/src/reference/http-client.md) can GET this server without
curl. `cargo test --offline -p neco-rs --test runtime_fixtures http_client -- --nocapture`
builds both Felis programs and checks six GETs, both client startup modes, full
status/header/body assertions in Felis, and normal server exit at its limit.
The client is a bounded blocking plaintext subset with no runtime timeout.
