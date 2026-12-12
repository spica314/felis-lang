use super::support::*;
use std::{
    io::{Read, Write},
    net::{Shutdown, SocketAddr, TcpListener, TcpStream},
    path::Path,
    process::{Child, Command, Stdio},
    time::{Duration, Instant},
};

const RESPONSE: &[u8] = b"HTTP/1.1 200 OK\r\nContent-Type: text/plain\r\nContent-Length: 13\r\nConnection: close\r\n\r\nhello, world\n";
struct Server(Child);
impl Drop for Server {
    fn drop(&mut self) {
        let _ = self.0.kill();
        let _ = self.0.wait();
    }
}
fn wait(server: &mut Server) -> std::process::ExitStatus {
    let deadline = Instant::now() + Duration::from_secs(5);
    loop {
        if let Some(status) = server.0.try_wait().unwrap() {
            return status;
        }
        assert!(Instant::now() < deadline, "server did not exit");
        std::thread::sleep(Duration::from_millis(5));
    }
}
fn start(binary: &Path, count: usize) -> (Server, SocketAddr) {
    for _ in 0..8 {
        let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reservation.local_addr().unwrap();
        drop(reservation);
        let mut server = Server(
            Command::new(binary)
                .args([addr.port().to_string(), count.to_string()])
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        let mut stdout = server.0.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut marker = [0; 2];
            let _ = tx.send(stdout.read_exact(&mut marker).map(|_| marker));
        });
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if matches!(ready, Ok(Ok([b'R', b'\n']))) {
            reader.join().unwrap();
            return (server, addr);
        }
        // Only a diagnosed bind race is retryable, never a timeout or crash.
        if !matches!(ready, Ok(Err(_))) {
            let _ = server.0.kill();
        }
        let status = wait(&mut server);
        reader.join().unwrap();
        let mut stderr = String::new();
        server
            .0
            .stderr
            .take()
            .unwrap()
            .read_to_string(&mut stderr)
            .unwrap();
        assert!(
            !status.success() && stderr.contains("listen failed"),
            "readiness: {ready:?}, {status}, {stderr}"
        );
    }
    panic!("port reservation raced on all attempts");
}
fn connect(addr: SocketAddr) -> TcpStream {
    let stream = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    stream
        .set_write_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    stream
}
fn response(mut stream: TcpStream, expected: &[u8]) {
    let mut bytes = Vec::new();
    match stream.read_to_end(&mut bytes) {
        Ok(_) => (),
        // Closing a rejected request with unread data can produce a TCP reset.
        Err(e) if expected.is_empty() && e.kind() == std::io::ErrorKind::ConnectionReset => (),
        Err(e) => panic!("response read: {e}"),
    }
    assert_eq!(bytes, expected);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn hello_http_requests_and_limits() {
    let binary = compile_fixture(&repo_root().join("examples/hello-http"), "hello-http");
    let (mut server, addr) = start(&binary, 19);
    // Exact wire bytes and EOF, both supported versions, repeated accepts, trailing data ignored.
    for request in [
        &b"GET / HTTP/1.1\r\nHost: localhost\r\n\r\n"[..],
        &b"GET /other HTTP/1.0\r\n\r\n"[..],
        &b"GET / HTTP/1.1\r\n\r\nignored body and pipeline"[..],
    ] {
        let mut stream = connect(addr);
        stream.write_all(request).unwrap();
        response(stream, RESPONSE);
    }
    // Force separate reads: absence of a response before each final fragment is observable.
    let mut stream = connect(addr);
    for chunk in [&b"GE"[..], &b"T / HTTP/1.1\r"[..], &b"\nX: y\r\n\r"[..]] {
        stream.write_all(chunk).unwrap();
        stream
            .set_read_timeout(Some(Duration::from_millis(40)))
            .unwrap();
        let err = stream.read(&mut [0]).unwrap_err();
        assert!(matches!(
            err.kind(),
            std::io::ErrorKind::WouldBlock | std::io::ErrorKind::TimedOut
        ));
    }
    stream
        .set_read_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    stream.write_all(b"\n").unwrap();
    response(stream, RESPONSE);
    // The terminator's last byte exactly fills the fixed receive buffer.
    let mut full = b"GET / HTTP/1.1\r\nX: ".to_vec();
    full.resize(4092, b'a');
    full.extend_from_slice(b"\r\n\r\n");
    let mut stream = connect(addr);
    stream.write_all(&full).unwrap();
    response(stream, RESPONSE);
    // Oversized/no terminator, premature EOF and malformed request lines are per-connection errors.
    for request in [
        vec![b'x'; 4097],
        vec![b'x'; 4096],
        b"GET / HTTP/1.1\r\nX:".to_vec(),
        vec![],
        b"POST / HTTP/1.1\r\n\r\n".to_vec(),
        b"GET  HTTP/1.1\r\n\r\n".to_vec(),
        b"GET / HTTP/2.0\r\n\r\n".to_vec(),
        b"GET / HTTP/1.1 extra\r\n\r\n".to_vec(),
        b"GET / has-space HTTP/1.1\r\n\r\n".to_vec(),
        b"GET / HTTP/1.1\n\n".to_vec(),
        b"\r\n\r\n".to_vec(),
    ] {
        let mut stream = connect(addr);
        stream.write_all(&request).unwrap();
        stream.shutdown(Shutdown::Write).unwrap();
        response(stream, b"");
    }
    // Disconnect during receive and while a response may be in flight. No deterministic
    // short/zero-send claim: those outcomes are covered by owned_io_net_helpers_faults.
    drop(connect(addr));
    let mut stream = connect(addr);
    stream.write_all(b"GET / HTTP/1.1\r\n\r\n").unwrap();
    stream.shutdown(Shutdown::Both).unwrap();
    drop(stream);
    let mut stream = connect(addr);
    stream.write_all(b"GET / HTTP/1.1\r\n\r\n").unwrap();
    response(stream, RESPONSE);
    assert!(wait(&mut server).success());
    // Listener was closed at the limit, no twentieth connection is accepted.
    assert!(TcpStream::connect_timeout(&addr, Duration::from_millis(100)).is_err());
    cleanup_fixture_binary(&binary);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn hello_http_startup_errors() {
    let binary = compile_fixture(&repo_root().join("examples/hello-http"), "hello-http-args");
    for args in [
        vec!["0"],
        vec!["65536"],
        vec!["-1"],
        vec!["no"],
        vec![""],
        vec!["2147483648"],
        vec!["8080", "0"],
        vec!["8080", "-1"],
        vec!["8080", "2147483648"],
        vec!["8080", "1", "extra"],
    ] {
        let mut child = Server(
            Command::new(&binary)
                .args(&args)
                .stdout(Stdio::piped())
                .stderr(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        assert!(!wait(&mut child).success(), "{args:?}");
        let mut stderr = String::new();
        child
            .0
            .stderr
            .take()
            .unwrap()
            .read_to_string(&mut stderr)
            .unwrap();
        assert!(stderr.contains("hello-http"), "{args:?}: {stderr}");
    }
    let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
    let mut child = Server(
        Command::new(&binary)
            .arg(reservation.local_addr().unwrap().port().to_string())
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap(),
    );
    assert!(!wait(&mut child).success());
    let mut stderr = String::new();
    child
        .0
        .stderr
        .take()
        .unwrap()
        .read_to_string(&mut stderr)
        .unwrap();
    assert!(stderr.contains("listen failed"), "{stderr}");
    cleanup_fixture_binary(&binary);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn http_client_gets_from_felis_hello_http() {
    let server_binary = compile_fixture(&repo_root().join("examples/hello-http"), "http-server");
    let (mut server, addr) = start(&server_binary, 6);
    for mode in ["kernel-start", "libc-start"] {
        let (temp, client_binary) = super::http_client::build(mode);
        for _ in 0..3 {
            let output = super::http_client::run(
                &client_binary,
                &super::http_client::args(addr.port(), 4096, 13, true),
            );
            assert_eq!(output.status.code(), Some(0), "{output:?}");
            assert_eq!(output.stdout, RESPONSE);
            assert!(output.stderr.is_empty());
        }
        cleanup_fixture_binary(&client_binary);
        std::fs::remove_dir_all(temp).unwrap();
    }
    assert!(wait(&mut server).success());
    cleanup_fixture_binary(&server_binary);
}
