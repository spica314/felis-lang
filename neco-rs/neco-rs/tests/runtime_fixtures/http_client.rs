#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    io::{Read, Write},
    net::{Shutdown, TcpListener},
    os::unix::fs::symlink,
    path::{Path, PathBuf},
    process::{Child, Command, Output, Stdio},
    thread,
    time::{Duration, Instant},
};

struct Running(Child);
impl Drop for Running {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}
pub(super) fn run(binary: &Path, args: &[String]) -> Output {
    let mut child = Running(spawn_runtime_command(
        Command::new(binary)
            .args(args)
            .stdout(Stdio::piped())
            .stderr(Stdio::piped()),
        "HTTP client",
    ));
    let deadline = Instant::now() + Duration::from_secs(5);
    loop {
        if child.0.try_wait().unwrap().is_some() {
            break;
        }
        assert!(Instant::now() < deadline, "HTTP client deadline: {args:?}");
        thread::sleep(Duration::from_millis(2));
    }
    let mut stdout = Vec::new();
    let mut stderr = Vec::new();
    child
        .0
        .stdout
        .take()
        .unwrap()
        .read_to_end(&mut stdout)
        .unwrap();
    child
        .0
        .stderr
        .take()
        .unwrap()
        .read_to_end(&mut stderr)
        .unwrap();
    Output {
        status: child.0.wait().unwrap(),
        stdout,
        stderr,
    }
}
pub(super) fn args(port: u16, mh: usize, mb: usize, sample: bool) -> Vec<String> {
    vec![
        port.to_string(),
        mh.to_string(),
        mb.to_string(),
        "localhost".into(),
        "/x?q=1".into(),
        if sample { "1" } else { "0" }.into(),
    ]
}
pub(super) fn build(mode: &str) -> (PathBuf, PathBuf) {
    let temp = runtime_temp_dir("http-client");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("client");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::copy(
        repo_root().join("tests/testcases/http-client/src/main.fe"),
        package.join("src/main.fe"),
    )
    .unwrap();
    fs::write(package.join("neco-package.json"), format!("{{\"name\":\"http-client\",\"felis-bin-entrypoints\":[\"src/main.fe\"],\"native-link-mode\":\"{mode}\"}}")).unwrap();
    let binary = compile_fixture(&package, "main");
    let cli = temp.join("cli");
    assert_eq!(
        neco_rs::run_cli(vec![
            "neco-rs".into(),
            "build".into(),
            package.display().to_string(),
            "--output".into(),
            cli.display().to_string()
        ])
        .unwrap(),
        0
    );
    assert_eq!(fs::read(&binary).unwrap(), fs::read(cli).unwrap());
    (temp, binary)
}
fn case(
    binary: &Path,
    wire: &[u8],
    (mh, mb): (usize, usize),
    exit: i32,
    expected: &[u8],
    fragmented: bool,
    hold: bool,
) {
    let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let port = listener.local_addr().unwrap().port();
    listener.set_nonblocking(true).unwrap();
    thread::scope(|scope| {
        let peer = scope.spawn(move || {
            let deadline = Instant::now() + Duration::from_secs(5);
            let mut stream = loop {
                match listener.accept() {
                    Ok((stream, _)) => break stream,
                    Err(e) if e.kind() == std::io::ErrorKind::WouldBlock => {
                        assert!(Instant::now() < deadline, "peer accept deadline");
                        thread::sleep(Duration::from_millis(2));
                    }
                    Err(e) => panic!("accept: {e}"),
                }
            };
            stream
                .set_read_timeout(Some(Duration::from_secs(5)))
                .unwrap();
            stream
                .set_write_timeout(Some(Duration::from_secs(5)))
                .unwrap();
            let mut request = Vec::new();
            while !request.ends_with(b"\r\n\r\n") {
                let mut b = [0];
                stream.read_exact(&mut b).unwrap();
                request.extend(b);
                assert!(request.len() < 1024);
            }
            assert_eq!(
                request,
                b"GET /x?q=1 HTTP/1.1\r\nHost: localhost\r\nConnection: close\r\n\r\n"
            );
            for chunk in wire.chunks(if fragmented { 1 } else { wire.len().max(1) }) {
                if let Err(e) = stream.write_all(chunk) {
                    assert!(
                        exit != 0
                            && matches!(
                                e.kind(),
                                std::io::ErrorKind::BrokenPipe
                                    | std::io::ErrorKind::ConnectionReset
                            ),
                        "write: {e}"
                    );
                    return;
                }
                if fragmented {
                    thread::sleep(Duration::from_millis(1));
                }
            }
            if hold {
                // CL/204/304 must complete without EOF; client closes first.
                match stream.read(&mut [0]) {
                    Ok(0) => (),
                    Err(e)
                        if expected.len() < wire.len()
                            && e.kind() == std::io::ErrorKind::ConnectionReset => {}
                    other => panic!("client did not close after framed response: {other:?}"),
                }
            } else {
                // Rejected responses can make the client close before the peer
                // half-closes. ENOTCONN means EOF is already established; the
                // exact client exit/stdout/stderr assertions still apply below.
                if let Err(error) = stream.shutdown(Shutdown::Write) {
                    assert!(
                        exit != 0 && error.kind() == std::io::ErrorKind::NotConnected,
                        "peer shutdown: {error}"
                    );
                }
            }
        });
        let mut arguments = args(port, mh, mb, false);
        if exit == 0 {
            arguments.push(String::from_utf8_lossy(&wire[9..12]).into_owned());
        }
        let output = run(binary, &arguments);
        peer.join().unwrap();
        assert_eq!(
            output.status.code(),
            Some(exit),
            "wire={wire:?}: {output:?}"
        );
        assert_eq!(output.stdout, expected, "wire={wire:?}");
        assert!(output.stderr.is_empty(), "{output:?}");
    });
}

#[test]
fn http_client_framing_and_boundaries_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let (temp, binary) = build(mode);
        for wire in [
            &b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\nabc"[..],
            b"HTTP/1.0 404 missing\r\ncontent-length:\t3 \t\r\n\r\na\0\xff",
            b"HTTP/1.1 500 error\r\nX-Token_!: value\r\n\r\nabc",
            b"HTTP/1.1 200 \r\nContent-Length: 0\r\n\r\n",
            b"HTTP/1.1 204 empty\r\n\r\n",
            b"HTTP/1.1 304 cached\r\nContent-Length: 123456\r\n\r\n",
        ] {
            let hn = wire.windows(4).position(|x| x == b"\r\n\r\n").unwrap() + 4;
            for fragmented in [false, true] {
                case(
                    &binary,
                    wire,
                    (hn, wire.len() - hn),
                    0,
                    wire,
                    fragmented,
                    wire != b"HTTP/1.1 500 error\r\nX-Token_!: value\r\n\r\nabc",
                );
            }
            case(&binary, wire, (hn - 1, 100), 19, b"", false, false);
        }
        let header = b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\n";
        let mut extra = header.to_vec();
        extra.extend(b"abcEXTRA");
        let mut expected = header.to_vec();
        expected.extend(b"abc");
        case(&binary, &extra, (1024, 3), 0, &expected, false, true);
        case(&binary, &expected, (1024, 2), 19, b"", false, false);
        for (wire, exit) in [
            (&b""[..], 20),
            (b"HTTP/1.1 200 OK\r\nX: y\r\n", 20),
            (b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\n\r\na", 20),
            (b"HTTP/1.1 200 OK\r\n\r\nabcd", 19),
            (b"HTTP/1.1 101 Switching\r\n\r\n", 18),
            (b"HTTP/1.1 100 Continue\r\n\r\n", 18),
            (b"HTTP/1.1 600 Bad\r\n\r\n", 17),
            (b"HTTP/1.1 20x Bad\r\n\r\n", 17),
            (b"http/1.1 200 Bad\r\n\r\n", 17),
            (b"HTTP/2.0 200 Bad\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\nX: y\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\n folded\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nBad Name: x\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\n: x\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nX: a\x7fb\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nX: a\0b\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nContent-Length: \r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nContent-Length: -1\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nContent-Length: 2147483648\r\n\r\n", 17),
            (b"HTTP/1.1 200 OK\r\nContent-Length: 3,3\r\n\r\n", 17),
            (
                b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\nContent-Length: 3\r\n\r\n",
                17,
            ),
            (b"HTTP/1.1 200 OK\r\nTransfer-Encoding: chunked\r\n\r\n", 18),
            (
                b"HTTP/1.1 200 OK\r\nContent-Length: 3\r\nTransfer-Encoding: identity\r\n\r\n",
                18,
            ),
            (b"HTTP/1.1 204 empty\r\nContent-Length: 0\r\n\r\n", 17),
            (
                b"HTTP/1.1 304 cached\r\nTransfer-Encoding: chunked\r\n\r\n",
                18,
            ),
        ] {
            case(&binary, wire, (1024, 3), exit, b"", false, false);
        }
        // EOF framing at zero and exact capacity, with a one-byte excess probe.
        for body in [&b""[..], b"abc"] {
            let mut wire = b"HTTP/1.0 200 OK\r\n\r\n".to_vec();
            wire.extend(body);
            case(&binary, &wire, (1024, body.len()), 0, &wire, false, false);
        }
        for (host, target, mh, mb) in [
            ("", "/", "1024", "3"),
            ("x\r\nInjected: y", "/", "1024", "3"),
            ("x y", "/", "1024", "3"),
            ("x/path", "/", "1024", "3"),
            ("x?y", "/", "1024", "3"),
            ("x#y", "/", "1024", "3"),
            ("日本", "/", "1024", "3"),
            ("x", "", "1024", "3"),
            ("x", "relative", "1024", "3"),
            ("x", "/a b", "1024", "3"),
            ("x", "/a#b", "1024", "3"),
            ("x", "/\n", "1024", "3"),
            ("x", "/", "0", "3"),
            ("x", "/", "1024", "-1"),
        ] {
            let output = run(&binary, &["1", mh, mb, host, target, "0"].map(String::from));
            assert_eq!(output.status.code(), Some(10), "{output:?}");
        }
        for port in ["0", "65536", "-1"] {
            let output = run(
                &binary,
                &[port, "1024", "3", "x", "/", "0"].map(String::from),
            );
            assert_eq!(output.status.code(), Some(11), "{output:?}");
        }
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = listener.local_addr().unwrap().port();
        drop(listener);
        assert_eq!(
            run(&binary, &args(port, 1024, 3, false)).status.code(),
            Some(13)
        );
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn http_client_faults_and_cleanup() {
    let binary = compile_fixture(
        &repo_root().join("tests/testcases/http-client"),
        "http-client-faults",
    );
    for mode in [
        "short",
        "zero",
        "send-error",
        "read-error",
        "body-error",
        "eof",
        "socket-error",
        "connect-error",
        "connect-eintr",
        "invalid",
        "unsupported",
        "limit",
        "body-limit",
        "header-limit",
        "free",
    ] {
        let output = Command::new("python3")
            .arg(repo_root().join("tests/testcases/http-client/trace-client.py"))
            .arg(&binary)
            .arg(mode)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{mode}: {} {}",
            String::from_utf8_lossy(&output.stdout),
            String::from_utf8_lossy(&output.stderr)
        );
    }
    cleanup_fixture_binary(&binary);
}

#[test]
fn http_client_rejects_lost_and_reused_response_owners() {
    for ending in ["()", "std_http::free r; std_http::free r; ()"] {
        let temp = runtime_temp_dir("http-client-rejection");
        symlink(repo_root().join("std"), temp.join("std")).unwrap();
        fs::create_dir_all(temp.join("client/src")).unwrap();
        fs::write(
            temp.join("client/neco-package.json"),
            "{\"name\":\"http-reject\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}",
        )
        .unwrap();
        fs::write(temp.join("client/src/main.fe"), format!(r#"
            #use std_http::Response;
            #use std_core::primitive::array::arrayvl_new;
            #entrypoint main;
            #fn main : () {{
                #let r = Response::response 200i32 (arrayvl_new u8 0i32) 0i32 (arrayvl_new u8 0i32) 0i32;
                {ending}
            }}
        "#)).unwrap();
        let error = compile_fixture_error(&temp.join("client"), "main");
        assert!(error.contains("ownership"), "{error}");
        fs::remove_dir_all(temp).unwrap();
    }
}
