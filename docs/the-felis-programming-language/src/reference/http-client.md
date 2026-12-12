# Blocking HTTP client

`std_http` is a Felis implementation of a bounded, synchronous HTTP GET client
for Linux x86-64 CPU. Request construction, header parsing and body collection
run in Felis. Normal builds and execution need no Python, HTTP framework, curl,
network download or external Rust crate.

```felis
#use std_http::get;
#use std_http::free;
#use std_core::result::Result;
#use std_core::string::string_from_static;
#use std_core::string::string_free;

// Inside a #with IO function; the caller chooses the destination and limits.
#let host = string_from_static "localhost:8080";
#let target = string_from_static "/";
#let (host, target, result) <- get 127i32 0i32 0i32 1i32 8080i32 host target 4096i32 1024i32;
string_free host;
string_free target;
#match result {
    Result::ok _ _ response => { free response; () },
    Result::err _ _ error => (),
};
```

`get a b c d port host target max_header_bytes max_body_bytes` requires IO and
returns `(String, String, Result Response HttpError)`. It preserves both input
String owners on success and error. IPv4 octets must be 0..255, port 1..65535,
header capacity positive, and body capacity nonnegative. Request byte length
`host length + target length + 44` must fit i32; arithmetic is checked before
allocation. The header/body limits are byte counts including the entire status
line and final CRLF CRLF for headers. Allocation failure retains the existing
fatal contract, rather than returning an HTTP error.

Host is a separate, nonempty ASCII authority-like value. It rejects whitespace,
controls, DEL, `/`, `?`, and `#`; include a nondefault port yourself. Target must
start with `/` and contain only ASCII bytes above space and below DEL, excluding
`#`. Percent encoding is the caller's responsibility. CR/LF injection is rejected
before creating a socket. The connection address is independent of Host; no DNS
or URL parsing occurs.

The exact request is `GET <target> HTTP/1.1\r\nHost: <host>\r\nConnection: close\r\n\r\n`.
One connection carries one request. `net::send_all` handles partial sends and
EINTR with MSG_NOSIGNAL. The client closes its socket once on every ordinary
return path, including parsing, send and read errors. Input validation failures
open no socket. No automatic redirect or request retry occurs.

## Response ownership

`Response::response status headers header_len body body_len` owns two `ArrayVL u8`
buffers. Only the prefixes of the stated lengths are received data; capacity
outside those prefixes is not response content. Body bytes may be binary.

- `status response -> (Response, i32)` returns the owner and status code.
- `into_parts response -> (i32, ArrayVL u8, i32, ArrayVL u8, i32)` consumes the
  response and transfers its buffers to the caller, who must free both.
- `free response -> ()` explicitly frees both buffers.

No implicit drop or clone is inserted. Public ADT construction is not a guarantee
against forged lengths or buffers; these contracts describe values produced by
`get`. Descriptor owners are linear; the client threads them through send/receive and
closes once on each ordinary path. Fatal traps,
allocation failure, process kill and infinite blocking do not guarantee cleanup.

## Accepted framing

The status line uses uppercase `HTTP/1.0` or `HTTP/1.1`, a space, a three-digit
status 200..599, a space and a reason phrase (which may be empty). 4xx/5xx are
successful HTTP responses. 1xx, including 101, return `unsupported_framing` and
are not skipped in search of another response.

Lines must use CRLF. Header names are nonempty ASCII HTTP tokens and are matched
case-insensitively. Values reject controls other than HTAB, and DEL. Obs-fold
and malformed lines are rejected. Leading/trailing SP/HTAB around framing values
are removed for interpretation; raw header bytes remain unchanged.

A single Content-Length accepts a nonempty decimal i32 length, with checked
arithmetic and no sign or comma list. Duplicate lengths are rejected even when
equal. A length over the body limit fails before body allocation or reception.
The client completes at that length without waiting for EOF and ignores any
later bytes. Every Transfer-Encoding is unsupported, including chunked or
identity and combinations with Content-Length.

204 rejects Content-Length and has no body. 304 validates Content-Length syntax
but treats it as representation metadata, with no body or body-limit charge.
Transfer-Encoding remains unsupported for both statuses. Other responses without
Content-Length read to EOF; at exact capacity the client probes one further byte
to distinguish completion from overflow. EOF before header completion or before
a declared body length returns `premature_eof`.

Header reception requests one byte per read, keeping every body byte in the
socket until framing is known. Body reception uses a 4096-byte scratch buffer
and bounded positive short reads. This handles arbitrary transport fragmentation
and headers/body sent in one peer write, at the cost of one syscall per header
byte. The header buffer uses the requested header capacity; EOF bodies use the
requested body capacity, while Content-Length bodies allocate exactly that
length. The scratch buffer and temporary request/parser strings are freed on
ordinary success and error paths; no JSON process-lifetime storage is used.

`HttpError` distinguishes `invalid_argument`, `tcp TcpError`, `read negative_errno`,
`invalid_response`, `unsupported_framing`, `limit_exceeded`, and `premature_eof`.
`TcpError::os stage negative_errno sent_bytes` preserves socket/connect/send
stage and error; `zero_progress sent_bytes` reports a zero send. Reads retry
EINTR; connect makes one attempt and closes on EINTR rather than retrying the
same descriptor.

DNS, IPv6, TLS/HTTPS, proxy, authentication, cookies, decompression, chunked
encoding, request bodies, extra request headers, keep-alive, pipelining, async
and timeout APIs are outside this subset. Blocking connect/read have no library
deadline. Use trusted peers; the tests' process deadlines are not runtime timeout
guarantees. Network behavior is outside the Lean ownership model.

## Reproduce

From the published `felis-lang/` directory:

```sh
cargo build --offline --workspace
cargo run --offline -p neco-rs -- build examples/hello-http
cargo run --offline -p neco-rs -- build tests/testcases/http-client
./examples/hello-http/.neco/main 8080 1
# In another terminal: port, header limit, body limit, Host, target, sample assertion.
./tests/testcases/http-client/.neco/main 8080 4096 13 localhost / 1
cargo test --offline -p neco-rs --test runtime_fixtures http_client -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_tcp -- --nocapture
cargo test --offline -p neco-rs --lib owned_io_connect -- --nocapture
```

The fixture checks the sample status, complete headers (including Content-Type
and Content-Length), and all 13 body bytes in Felis before writing them out. Its
no-argument path exits 0 for stock audits. The Rust harness checks both startup
modes and API/CLI ELF identity, controlled-peer framing/boundary/error cases,
request bytes, and six real Felis-to-Felis GETs. Its bounded child/peer waits
always reap children; bind-race retry uses the server readiness marker without
consuming a connection. Loopback permission is required, never a skip.

The fault/cleanup test explicitly requires Python 3 standard library and child
ptrace permission. It checks raw sockaddr bytes/padding, socket/connect failure
and EINTR without retry, short sends/reads, zero send, send/read errors, framing
errors/limits/EOF, one close per acquired socket and normal allocation/free/live0
(including `free` and buffer extraction). Generated programs do not use Python.
EOF and TCP reset after an unread extra body suffix both count as peer-observed
connection closure; response bytes and client exit assertions remain exact.
EOF-framed peers are closed by the test. A framed response's peer stays open
until it observes client closure, proving the client does not wait for EOF.
EOF-framing capacity tests include the extra-byte overflow probe.
