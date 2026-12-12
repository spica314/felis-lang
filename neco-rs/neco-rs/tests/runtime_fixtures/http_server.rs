#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use super::support::*;
use std::{
    fs,
    io::{Read, Write},
    net::{Shutdown, SocketAddr, TcpListener, TcpStream},
    os::unix::fs::symlink,
    path::{Path, PathBuf},
    process::{Child, Command, Stdio},
    thread,
    time::{Duration, Instant},
};

struct Server {
    child: Child,
    output: Option<thread::JoinHandle<Vec<u8>>>,
    reaped: bool,
}
impl Drop for Server {
    fn drop(&mut self) {
        if !self.reaped {
            let _ = self.child.kill();
            let _ = self.child.wait();
        }
    }
}
fn build(mode: &str) -> (PathBuf, PathBuf) {
    let temp = runtime_temp_dir("http-server");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("server");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::copy(
        repo_root().join("tests/testcases/http-server/src/main.fe"),
        package.join("src/main.fe"),
    )
    .unwrap();
    fs::write(package.join("neco-package.json"), format!(r#"{{"name":"http-server","felis-bin-entrypoints":["src/main.fe"],"native-link-mode":"{mode}"}}"#)).unwrap();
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
fn start(binary: &Path, count: usize) -> (Server, SocketAddr) {
    for _ in 0..8 {
        let reserve = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reserve.local_addr().unwrap();
        drop(reserve);
        let mut child = Command::new(binary)
            .args([addr.port().to_string(), count.to_string()])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped())
            .spawn()
            .unwrap();
        let mut stdout = child.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let output = thread::spawn(move || {
            let mut marker = [0; 2];
            let ready = stdout.read_exact(&mut marker).map(|_| marker);
            tx.send(ready).unwrap();
            let mut rest = vec![];
            stdout.read_to_end(&mut rest).unwrap();
            rest
        });
        let mut server = Server {
            child,
            output: Some(output),
            reaped: false,
        };
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if matches!(ready, Ok(Ok([b'R', b'\n']))) {
            return (server, addr);
        }
        if !matches!(ready, Ok(Err(_))) {
            panic!("readiness deadline: {ready:?}");
        }
        let status = wait(&mut server);
        let mut error = String::new();
        server
            .child
            .stderr
            .take()
            .unwrap()
            .read_to_string(&mut error)
            .unwrap();
        assert!(
            !status.success() && error.contains("listen failed"),
            "{status}: {error}"
        );
    }
    panic!("port reservation raced");
}
fn wait(server: &mut Server) -> std::process::ExitStatus {
    let deadline = Instant::now() + Duration::from_secs(10);
    loop {
        if let Some(status) = server.child.try_wait().unwrap() {
            server.reaped = true;
            return status;
        }
        assert!(Instant::now() < deadline, "server exit deadline");
        thread::sleep(Duration::from_millis(2));
    }
}
fn wire(status: u16, body: &[u8]) -> Vec<u8> {
    let reason = match status {
        200 => "OK",
        400 => "Bad Request",
        411 => "Length Required",
        413 => "Content Too Large",
        501 => "Not Implemented",
        _ => panic!(),
    };
    let mut bytes = format!("HTTP/1.1 {status} {reason}\r\nContent-Type: application/json\r\nContent-Length: {}\r\nConnection: close\r\n\r\n",body.len()).into_bytes();
    bytes.extend(body);
    bytes
}
fn request(body: &[u8]) -> Vec<u8> {
    let mut bytes = format!(
        "POST /unknown?q=x HTTP/1.1\r\nHost: localhost\r\nContent-Length: {}\r\n\r\n",
        body.len()
    )
    .into_bytes();
    bytes.extend(body);
    bytes
}
fn case(addr: SocketAddr, request: &[u8], status: u16, body: &[u8], fragment: bool, eof: bool) {
    let mut stream = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
    stream
        .set_read_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    stream
        .set_write_timeout(Some(Duration::from_secs(5)))
        .unwrap();
    for chunk in request.chunks(if fragment { 1 } else { request.len().max(1) }) {
        match stream.write_all(chunk) {
            Ok(()) => (),
            Err(e)
                if status != 200
                    && matches!(
                        e.kind(),
                        std::io::ErrorKind::BrokenPipe | std::io::ErrorKind::ConnectionReset
                    ) =>
            {
                break;
            }
            Err(e) => panic!("send: {e}"),
        }
        if fragment {
            thread::sleep(Duration::from_millis(1));
        }
    }
    if eof {
        let _ = stream.shutdown(Shutdown::Write);
    }
    let mut response = vec![];
    match stream.read_to_end(&mut response) {
        Ok(_) => (),
        Err(e) if e.kind() == std::io::ErrorKind::ConnectionReset => (),
        Err(e) => panic!("response deadline/error: {e}"),
    };
    assert_eq!(
        response,
        wire(status, body),
        "request prefix={:?}",
        &request[..request.len().min(150)]
    );
}
#[test]
fn http_server_framing_and_boundaries_both_startups() {
    for mode in ["kernel-start", "libc-start"] {
        let (temp, binary) = build(mode);
        type ParserCase = (Vec<u8>, u16, Vec<u8>, bool, bool);
        let mut cases: Vec<ParserCase> = vec![];
        for body in [&b""[..], b"{}", b"a\0\xff", &vec![b'x'; 65536]] {
            cases.push((request(body), 200, body.to_vec(), false, false));
        }
        cases.push((request(b"{}"), 200, b"{}".to_vec(), true, false));
        // Unknown methods/paths belong to the caller. Extra pipeline bytes never run.
        cases.push((b"CUSTOM /other HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\nPOST / HTTP/1.1\r\n\r\n".to_vec(),200,vec![],false,false));
        let mut full = b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\nX: ".to_vec();
        full.resize(8188, b'a');
        full.extend(b"\r\n\r\n");
        cases.push((full.clone(), 200, vec![], false, false));
        full.insert(full.len() - 4, b'a');
        cases.push((full, 413, vec![], false, false));
        for (field, expected) in [
            ("", 411),
            ("Content-Length: 65537\r\n", 413),
            ("Content-Length: 2147483648\r\n", 400),
            ("Content-Length: 0\r\nContent-Length: 0\r\n", 400),
            ("Content-Length: +0\r\n", 400),
            ("Content-Length: -1\r\n", 400),
            ("Content-Length: 0,0\r\n", 400),
            ("Content-Length: \r\n", 400),
            ("Transfer-Encoding: chunked\r\n", 501),
            ("Content-Length: 0\r\nTransfer-Encoding: identity\r\n", 400),
            ("Transfer-Encoding: chunked\r\nContent-Length: 0\r\n", 400),
            ("Expect: 100-continue\r\nContent-Length: 4\r\n", 501),
            ("Content-Length: 0\r\n Bad: folded\r\n", 400),
            ("Content-Length: 0\r\nBad Name: x\r\n", 400),
            ("Content-Length: 0\r\nX,: y\r\n", 400),
            ("Content-Length: 0\r\nX: a\u{7f}b\r\n", 400),
            ("Content-Length: 0\r\nX: a\0b\r\n", 400),
            ("Content-Length: 0\r\nHost: duplicate\r\n", 400),
            ("content-length:\t0 \t\r\nX.!: ok\r\n", 200),
        ] {
            cases.push((
                format!("POST / HTTP/1.1\r\nHost: x\r\n{field}\r\n").into_bytes(),
                expected,
                vec![],
                false,
                false,
            ));
        }
        for bad in [
            &b"POST / HTTP/1.0\r\nHost: x\r\nContent-Length: 0\r\n\r\n"[..],
            b"POST / HTTP/1.1\r\nContent-Length: 0\r\n\r\n",
            b"POST / HTTP/1.1\r\nHost: \t\r\nContent-Length: 0\r\n\r\n",
            b"P,ST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n",
            b"POST relative HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n",
            b"POST /#fragment HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n",
            b"POST / HTTP/1.1\nHost: x\r\nContent-Length: 0\r\n\r\n",
            b"POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 2\r\n\r\nx",
            b"POST / HTTP/1.1\r\n",
            b"",
        ] {
            cases.push((bad.to_vec(), 400, vec![], false, true));
        }
        for count in [64, 65] {
            let text = format!(
                "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n{}\r\n",
                "X: y\r\n".repeat(count - 2)
            );
            cases.push((
                text.into_bytes(),
                if count == 64 { 200 } else { 413 },
                vec![],
                false,
                false,
            ));
        }
        let (mut server, addr) = start(&binary, cases.len() + 2);
        let mut expected_output = vec![];
        for (bytes, status, body, fragment, eof) in &cases {
            case(addr, bytes, *status, body, *fragment, *eof);
            if *status == 200 {
                let hn = bytes.windows(4).position(|x| x == b"\r\n\r\n").unwrap() + 4;
                let first = bytes.split(|b| *b == b' ').take(2).collect::<Vec<_>>();
                expected_output.extend(first[0]);
                expected_output.push(b'\n');
                expected_output.extend(first[1]);
                expected_output.push(b'\n');
                expected_output.extend(&bytes[..hn]);
                expected_output.extend(body);
            }
        }
        // A disconnected peer is followed by a valid request in the same process.
        drop(TcpStream::connect(addr).unwrap());
        let bytes = request(b"{}");
        case(addr, &bytes, 200, b"{}", false, false);
        expected_output.extend(b"POST\n/unknown?q=x\n");
        expected_output.extend(&bytes[..bytes.len() - 2]);
        expected_output.extend(b"{}");
        assert!(wait(&mut server).success());
        assert_eq!(
            server.output.take().unwrap().join().unwrap(),
            expected_output
        );
        let mut stderr = vec![];
        server
            .child
            .stderr
            .take()
            .unwrap()
            .read_to_end(&mut stderr)
            .unwrap();
        assert!(stderr.is_empty(), "{stderr:?}");
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(temp).unwrap();
    }
}

#[test]
fn http_server_pure_parser_and_invalid_send_arguments() {
    let temp = runtime_temp_dir("http-server-parser");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    let package = temp.join("probe");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"http-parser","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    // Compile in the parser's own module; no private-import access loophole or exported test API.
    let mut source = fs::read_to_string(repo_root().join("std/std_http/src/server.fe")).unwrap();
    source.push_str(r#"
#entrypoint main;
#fn main : () #with IO {
    #let argc <- IO::argc ();
    #if i32_eq argc 1i32 {
        #let opened <- IO::socket_tcp4 ();
        #let fd <- #match opened { Result::ok _ _ fd => fd, Result::err _ _ e => { #let _ <- IO::panic "socket creation failed"; }, };
        #let (fd, body, result) <- send_json fd 201i32 (arrayvl_new u8 0i32) 0i32;
        array_free body;
        #let valid = #match result { Result::err _ _ TcpError::invalid_argument => true, _ => false, };
        #if bool_not valid { #let _ <- IO::panic "invalid status accepted"; };
        #let (fd, body, result) <- send_json fd 200i32 (arrayvl_new u8 0i32) 1i32;
        array_free body;
        #let valid = #match result { Result::err _ _ TcpError::invalid_argument => true, _ => false, };
        #if bool_not valid { #let _ <- IO::panic "invalid length accepted"; };
        #let (fd, body, result) <- send_json fd 200i32 (arrayvl_new u8 0i32) -1i32;
        array_free body;
        #let valid = #match result { Result::err _ _ TcpError::invalid_argument => true, _ => false, };
        #if bool_not valid { #let _ <- IO::panic "negative length accepted"; };
        #let (fd, result) <- receive_with_limits fd -1i32;
        #let valid = #match result { Result::err _ _ e => i32_eq (error_status e) 413i32, Result::ok _ _ request => { free request; false }, };
        #if bool_not valid { #let _ <- IO::panic "negative body limit accepted"; };
        #let (fd, result) <- receive_with_limits fd 2147483647i32;
        #let valid = #match result { Result::err _ _ e => i32_eq (error_status e) 413i32, Result::ok _ _ request => { free request; false }, };
        #if bool_not valid { #let _ <- IO::panic "overflow body limit accepted"; };
        #let _ <- IO::sys_close fd;
    } #else {
        #let text <- IO::arg 1i32;
        #let (text, n) = string_len text;
        #let (a, text, _) = append (arrayvl_new u8 n) 0i32 text;
        string_free text;
        #let (a, me, ts, te, length, code) = #if i32_gt argc 2i32 { parse_head_with_limits a n 70000i32 } #else { parse_head a n };
        array_free a;
        #let _ <- IO::sys_exit code;
    };
    ()
}
"#);
    fs::write(package.join("src/main.fe"), source).unwrap();
    let binary = compile_fixture(&package, "parser");
    let output = super::http_client::run(&binary, &[]);
    assert!(output.status.success(), "{output:?}");
    assert!(output.stdout.is_empty(), "invalid arguments wrote to fd");
    for (length, code) in [(65537, 0), (70000, 0), (70001, 413), (2147483647, 413)] {
        let header = format!("POST / HTTP/1.1\r\nHost: x\r\nContent-Length: {length}\r\n\r\n");
        let output = super::http_client::run(&binary, &[header, "custom".into()]);
        assert_eq!(output.status.code(), Some(code % 256), "{output:?}");
    }
    for (input, code) in [
        ("POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n", 0),
        (
            "GET / HTTP/1.1\r\nHost: x\r\nContent-Length: 65536\r\n\r\n",
            0,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 65537\r\n\r\n",
            413,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 2147483647\r\n\r\n",
            413,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 2147483648\r\n\r\n",
            400,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 9999999999999999999999\r\n\r\n",
            400,
        ),
        ("POST / HTTP/1.1\r\nHost: x\r\n\r\n", 411),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\n\r\n",
            501,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nExpect: 100-continue\r\n\r\n",
            501,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nTransfer-Encoding: chunked\r\nContent-Length: 0\r\n\r\n",
            400,
        ),
        ("P / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n", 0),
        (" / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n", 400),
        (
            "POST  HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\n",
            400,
        ),
        (
            "POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n\r\nextra",
            400,
        ),
        ("POST / HTTP/1.1\r\nHost: x\r\nContent-Length: 0\r\n", 400),
        ("", 400),
    ] {
        let output = super::http_client::run(&binary, &[input.into()]);
        assert_eq!(
            output.status.code(),
            Some(code % 256),
            "{input:?}: {output:?}"
        );
    }
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(temp).unwrap();
}

// Linux observer uses only Rust/std plus the OS ABI, keeping Python out of ordinary tests.
mod faults {
    use super::*;
    use std::{collections::BTreeMap, ffi::c_void, os::unix::process::CommandExt};
    unsafe extern "C" {
        fn ptrace(request: u32, pid: i32, address: *mut c_void, data: *mut c_void) -> i64;
        fn waitpid(pid: i32, status: *mut i32, options: i32) -> i32;
        fn __errno_location() -> *mut i32;
    }
    #[repr(C)]
    #[derive(Default)]
    struct Registers {
        r15: u64,
        r14: u64,
        r13: u64,
        r12: u64,
        rbp: u64,
        rbx: u64,
        r11: u64,
        r10: u64,
        r9: u64,
        r8: u64,
        rax: u64,
        rcx: u64,
        rdx: u64,
        rsi: u64,
        rdi: u64,
        orig_rax: u64,
        rip: u64,
        cs: u64,
        eflags: u64,
        rsp: u64,
        ss: u64,
        fs_base: u64,
        gs_base: u64,
        ds: u64,
        es: u64,
        fs: u64,
        gs: u64,
    }
    fn trace(request: u32, pid: i32, address: u64, data: u64) -> i64 {
        unsafe {
            *__errno_location() = 0;
            let result = ptrace(request, pid, address as *mut c_void, data as *mut c_void);
            assert!(
                !(result == -1 && *__errno_location() != 0),
                "ptrace {request}: {}",
                std::io::Error::last_os_error()
            );
            result
        }
    }
    fn stopped(pid: i32) -> i32 {
        let deadline = Instant::now() + Duration::from_secs(10);
        loop {
            let mut status = 0;
            let result = unsafe { waitpid(pid, &mut status, 1) };
            assert!(result >= 0, "waitpid: {}", std::io::Error::last_os_error());
            if result == pid {
                return status;
            }
            assert!(Instant::now() < deadline, "ptrace deadline");
            thread::sleep(Duration::from_micros(100));
        }
    }
    fn read_bytes(pid: i32, address: u64, n: usize) -> Vec<u8> {
        (0..n)
            .step_by(8)
            .flat_map(|i| (trace(2, pid, address + i as u64, 0) as u64).to_ne_bytes())
            .take(n)
            .collect()
    }
    fn put_bytes(pid: i32, address: u64, bytes: &[u8]) {
        for (i, chunk) in bytes.chunks(8).enumerate() {
            let mut word = (trace(2, pid, address + (i * 8) as u64, 0) as u64).to_ne_bytes();
            word[..chunk.len()].copy_from_slice(chunk);
            trace(5, pid, address + (i * 8) as u64, u64::from_ne_bytes(word));
        }
    }
    enum ReadResult {
        Bytes(Vec<u8>),
        Error(i64),
    }
    fn observe(binary: &Path, mode: &str) {
        use ReadResult::{Bytes, Error};
        let header = b"POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\n\r\n";
        let (mut reads,status)=match mode {
            "read-error" => (vec![Error(-4),Bytes(b"POST".to_vec()),Error(-5)],400),
            "eof" => (vec![Bytes(b"POST".to_vec()),Error(0)],400),
            "body-error" => (vec![Bytes(header.to_vec()),Bytes(b"a".to_vec()),Error(-5)],400),
            "body-eof" => (vec![Bytes(header.to_vec()),Bytes(b"a".to_vec()),Error(0)],400),
            "bad" => (vec![Bytes(b"POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: -1\r\n\r\n".to_vec())],400),
            "expect" => (vec![Bytes(b"POST /x HTTP/1.1\r\nHost: x\r\nContent-Length: 3\r\nExpect: 100-continue\r\n\r\n".to_vec())],501),
            "free" => (vec![Bytes([header.as_slice(),b"abcEXCESS"].concat())],200),
            _ => (vec![Error(-4),Bytes(header[..10].to_vec()),Bytes([&header[10..],b"a"].concat()),Error(-4),Bytes(b"b".to_vec()),Bytes(b"c".to_vec())],200),
        };
        let expected = wire(
            status,
            if status == 200 && mode != "free" {
                b"abc"
            } else {
                b""
            },
        );
        let sends: Vec<i64> = match mode {
            "zero" => vec![1, 0],
            "send-error" => vec![1, -32],
            _ => vec![1, -4, 7, (expected.len() - 8) as i64],
        };
        let mut command = Command::new(binary);
        command
            .args(["4660", "1"])
            .stdout(Stdio::piped())
            .stderr(Stdio::piped());
        if mode == "free" {
            command.arg("free");
        }
        unsafe {
            command.pre_exec(|| {
                if ptrace(0, 0, std::ptr::null_mut(), std::ptr::null_mut()) < 0 {
                    return Err(std::io::Error::last_os_error());
                }
                Ok(())
            });
        }
        let child = command.spawn().unwrap();
        let pid = child.id() as i32;
        let mut server = Server {
            child,
            output: None,
            reaped: false,
        };
        assert_eq!(stopped(pid) & 255, 127);
        trace(0x4200, pid, 0, 1 | 0x100000);
        let (mut entering, mut pending) = (true, (0, 0, 0, None));
        let (mut ri, mut si, mut sent, mut accepts) = (0, 0, 0, 0);
        let (mut allocated, mut freed) = (0, 0);
        let mut live = BTreeMap::new();
        let mut closes = vec![];
        loop {
            trace(24, pid, 0, 0);
            let status = stopped(pid);
            if status & 127 == 0 {
                assert_eq!(status >> 8, 0, "{mode}");
                server.reaped = true;
                break;
            }
            assert_eq!(status & 255, 127, "{mode}: signal exit {status}");
            assert_eq!((status >> 8) & 255, 133, "{mode}: unexpected stop");
            let mut regs = Registers::default();
            trace(12, pid, 0, (&mut regs as *mut Registers) as u64);
            if entering {
                let number = regs.orig_rax;
                let forced = match number {
                    41 => {
                        assert_eq!((regs.rdi, regs.rsi, regs.rdx), (2, 1, 0));
                        Some(100)
                    }
                    49 | 50 => {
                        assert_eq!(regs.rdi, 100);
                        Some(0)
                    }
                    43 => {
                        assert_eq!(regs.rdi, 100);
                        accepts += 1;
                        assert!(accepts <= 2);
                        Some(if accepts == 1 { -4 } else { 101 })
                    }
                    0 => {
                        assert_eq!(regs.rdi, 101);
                        assert!(ri < reads.len(), "{mode}: extra read");
                        let value = match &reads[ri] {
                            Bytes(bytes) => {
                                assert!(bytes.len() <= regs.rdx as usize);
                                put_bytes(pid, regs.rsi, bytes);
                                bytes.len() as i64
                            }
                            Error(e) => *e,
                        };
                        ri += 1;
                        Some(value)
                    }
                    44 => {
                        assert_eq!(regs.rdi, 101);
                        assert_eq!((regs.r10, regs.r8, regs.r9), (0x4000, 0, 0));
                        assert!(si < sends.len(), "{mode}: extra send");
                        assert_eq!(regs.rdx as usize, expected.len() - sent);
                        assert_eq!(
                            read_bytes(pid, regs.rsi, regs.rdx as usize),
                            expected[sent..]
                        );
                        let value = sends[si];
                        si += 1;
                        sent += value.max(0) as usize;
                        Some(value)
                    }
                    3 => {
                        closes.push(regs.rdi);
                        Some(0)
                    }
                    _ => None,
                };
                pending = (number, regs.rdi, regs.rsi, forced);
                if forced.is_some() {
                    regs.orig_rax = u64::MAX;
                    trace(13, pid, 0, (&mut regs as *mut Registers) as u64);
                }
            } else {
                let (number, a, b, forced) = pending;
                let result = regs.rax as i64;
                if let Some(forced) = forced {
                    regs.rax = forced as u64;
                    trace(13, pid, 0, (&mut regs as *mut Registers) as u64);
                }
                if number == 9 && result >= 0 {
                    assert!(live.insert(result as u64, b).is_none());
                    allocated += 1;
                }
                if number == 11 && result == 0 {
                    assert_eq!(live.remove(&a), Some(b), "{mode}: unmatched free");
                    freed += 1;
                }
            }
            entering = !entering;
        }
        assert_eq!(ri, reads.len(), "{mode}");
        assert_eq!(si, sends.len(), "{mode}");
        assert_eq!(closes, [101, 100], "{mode}");
        assert!(live.is_empty(), "{mode}: {live:?}");
        assert_eq!(allocated, freed, "{mode}");
        let mut stdout = vec![];
        server
            .child
            .stdout
            .take()
            .unwrap()
            .read_to_end(&mut stdout)
            .unwrap();
        let expected_stdout = if status == 200 && mode != "free" {
            [b"R\nPOST\n/x\n".as_slice(), header, b"abc"].concat()
        } else {
            b"R\n".to_vec()
        };
        assert_eq!(
            stdout, expected_stdout,
            "{mode}: original body must survive send_all compaction"
        );
        let mut stderr = vec![];
        server
            .child
            .stderr
            .take()
            .unwrap()
            .read_to_end(&mut stderr)
            .unwrap();
        assert!(stderr.is_empty(), "{mode}: {stderr:?}");
        reads.clear();
        eprintln!(
            "{mode}: reads={ri}, sends={si}, allocations={allocated}, frees={freed}, live0, closes={closes:?}"
        );
    }
    #[test]
    fn http_server_faults_and_cleanup_without_python() {
        let binary = compile_fixture(
            &repo_root().join("tests/testcases/http-server"),
            "http-server-faults",
        );
        for mode in [
            "short",
            "zero",
            "send-error",
            "read-error",
            "body-error",
            "eof",
            "body-eof",
            "bad",
            "expect",
            "free",
        ] {
            observe(&binary, mode);
        }
        cleanup_fixture_binary(&binary);
    }
}
