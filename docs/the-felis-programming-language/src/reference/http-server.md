# Bounded blocking HTTP request server

`std_http::server` receives one HTTP/1.1 origin-form request on an already
accepted descriptor and sends JSON responses. The parser and buffering run in
Felis on Linux x86-64 CPU. No model, GPU, Python, curl, HTTP framework or new
syscall is needed. The existing `std_http` GET client is unchanged.

## API and ownership

Inside an IO function, use `receive fd -> (FileDescriptor, Result Request ServerError)`.
`fd` is a linear owner: receive and send return it on success and failure, and never close it. The caller
owns listen/accept, routing and exactly one close on each ordinary path.

`Request::request method method_len target target_len headers header_len body body_len`
contains four independent owned `ArrayVL u8` buffers. Method and target are the
exact request-line bytes without spaces or version. Headers include the request
line and final CRLFCRLF. Only each stated prefix is data; header capacity is
8192, and method/target/body capacity equals its stated length. Body is raw
bytes, including NUL and non-UTF-8. The HTTP layer does not validate JSON.

- `into_parts request -> (ArrayVL u8, i32, ArrayVL u8, i32, ArrayVL u8, i32, ArrayVL u8, i32)`
  transfers method, target, headers and body, in that order. Free all four.
- `free request -> ()` releases all four buffers.
- `error_status error -> i32` consumes the error and returns 400, 411, 413 or 501.
  `ServerError` distinguishes `bad_request`, `length_required`, `limit_exceeded`,
  `unsupported`, `read negative_errno`, and `premature_eof`. Read errors and EOF
  map to 400, but a disconnected peer may be unable to receive it.
- `send_json fd status body length -> (FileDescriptor, ArrayVL u8, Result i32 TcpError)` requires
  IO and returns the original body owner with its bytes unchanged on success or
  error. Only the first `length` bytes are sent. Success counts the entire HTTP
  response bytes; TCP errors retain the existing stage/negative errno/progress.
  Negative length, length beyond capacity, length above `2147483519`, or an
  unsupported status returns `TcpError::invalid_argument` before any send.

The allowed statuses and fixed reasons are 200 OK, 400 Bad Request, 404 Not Found,
405 Method Not Allowed, 411 Length Required, 413 Content Too Large,
415 Unsupported Media Type, 500 Internal Server Error, and 501 Not Implemented.
The response is exactly:

```text
HTTP/1.1 <status and fixed reason>\r\n
Content-Type: application/json\r\n
Content-Length: <decimal byte length>\r\n
Connection: close\r\n
\r\n
<body prefix>
```

These are escaped CRLFs, not additional blank lines. The sender copies to a
bounded-by-checked-length wire buffer (`length + 128` bytes) before using
`net::send_all`, so partial-send compaction does not alter the returned body.
It validates lengths and uses fixed reasons, preventing header injection.
It does not escape or validate the JSON body; that is the caller's responsibility.

```felis
// Inside #with IO, with fd returned by net::accept:
#let (fd, received) <- std_http::server::receive fd;
#match received {
    Result::ok _ _ request => {
        // Inspect via into_parts, or explicitly release the complete request:
        std_http::server::free request;
        ()
    },
    Result::err _ _ error => {
        #let status = std_http::server::error_status error;
        // Construct an owned JSON error body and send_json fd status body length.
        ()
    },
};
#let _ <- std_core::net::close fd;
```

Import `std_core::result::Result` for this match. See the
[public test caller](https://github.com/spica314/felis-lang/blob/main/tests/testcases/http-server/src/main.fe) for a complete
accept loop and explicit successful/error buffer cleanup. This test echoes raw
body bytes using the JSON content type to inspect the transport; it is not a
JSON application example.

## Framing and limits

Header limit is 8192 bytes including request line and CRLFCRLF; at most 64
fields, excluding the request line. Body limit is 65536 bytes. Both byte limits
are inclusive. A request line has a nonempty token method, one space, a nonempty
ASCII origin target starting `/`, one space, and exactly `HTTP/1.1`. Target
excludes controls, space, DEL, non-ASCII and `#`; encode other bytes explicitly.
Field names are nonempty HTTP tokens (dot allowed, comma forbidden). Lines must
use CRLF; obs-fold, controls other than HTAB in field values, and DEL are invalid.
There must be exactly one nonempty Host field after SP/HTAB trimming. Host
address resolution and authority semantics are not performed.

Content-Length is case insensitive, accepts surrounding SP/HTAB and one decimal
integer, and permits zero. Missing length returns 411. Signs, comma lists,
duplicates (even equal), empty values and i32 overflow return 400. A valid integer
above 65536 returns 413. Transfer-Encoding returns 501; its presence with
Content-Length in either order returns 400. Expect returns 501 before waiting
for a body, including `100-continue`. Malformed syntax takes precedence; with
otherwise valid framing, TE/Expect precedes missing length or body size checks.

Reads may split anywhere. A read containing both header and body preserves the
body prefix in scratch. After parsing, the body allocation is exactly the
validated length; later reads request at most the remaining length. Receive
returns after that length without waiting for EOF. Already received excess is
discarded, never interpreted as a second request. Close after responding; no
keep-alive/pipelining support is provided. EINTR alone is retried; zero progress
is premature EOF, other read errors preserve the negative errno. All internal
buffers are freed on an ordinary error return.

## Running the transport fixture and checks

From `felis-lang/`:

```sh
cargo run --offline -p neco-rs -- build tests/testcases/http-server
./tests/testcases/http-server/.neco/main 8080 1
```

The caller binds loopback, prints `R` when ready, handles one connection and
closes listener/connection. It prints method, target, complete headers and returned
body to stdout for transport assertions. With no arguments it exits immediately
for the stock audit. An optional third argument exercises `free` instead of
`into_parts`. Use another terminal to send a request; no manual client tool is
required by the automated tests.

```sh
cargo test --offline -p neco-rs --test runtime_fixtures http_server -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures http_client -- --nocapture
cargo test --offline -p neco-rs --test runtime_fixtures hello_http -- --nocapture
```

Tests use Rust standard-library TcpStream, bounded peer deadlines and both
kernel-start/libc-start API/CLI byte equality. Pure parser checks run without a
socket. The Rust Linux ptrace observer injects short reads/sends, EINTR, send
zero/EPIPE, read EIO, header/body EOF and discarded suffix; it checks exact wire
bytes, MSG_NOSIGNAL, unchanged returned body, mmap/munmap balance and fd close
counts. It also exercises `free`. This observer uses kernel-start; libc loader
allocations are not counted as application cleanup. Missing socket/ptrace
permission fails the test rather than skipping it. No Python is invoked.

Runtime remains blocking with no timeout, TLS, authentication, concurrency or
slow-client protection. Use only a controlled local peer; this is a minimal
transport for callers that supply routing and schema validation. Allocation
failure/trap, process kill and infinite blocking do not promise cleanup. Public
ADT constructors do not enforce validity of forged buffers/lengths; the receive
contract describes values created by receive. No compiler/IR/Lean semantic
guarantee is extended by these network tests.


### Explicit body limit

`std_http::server::receive_with_limits fd body_limit` accepts an explicit
nonnegative body byte bound up to 2,147,483,519. Invalid limits return
`ServerError::limit_exceeded` before reading. Content-Length is still checked as
signed 32-bit decimal, and the accepted body owns exactly the declared bytes;
header framing, 8192 header bytes, 64 fields and all existing rejections are
unchanged. `receive fd` retains 65,536 bytes. This option does not set a token or
JSON string limit; model adapters must budget and validate those separately.
