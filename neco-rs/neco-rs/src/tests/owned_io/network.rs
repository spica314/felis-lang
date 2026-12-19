use super::super::codegen_cli::source_bytes;
use super::*;

#[test]
fn owned_io_send_errors_bounds_and_rejection() {
    for constructor in ["arrayvl_new u8 1i32", "array_new u8 1i32"] {
        run(
            "",
            &format!(
                r#"
            #let fd <- descriptor_socket ();
            #let a = {constructor};
            #let a = array_set a 0i32 42u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            #let (a,b) = array_get a 0i32;
            array_free a;
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit (#if i32_lt n 0i32 {{ i32_from_u8 b }} #else {{ 1i32 }});
        "#
            ),
            42,
        );
    }
    assert!(compile("", r#"#let fd <- descriptor_socket (); #let _ <- IO::sys_close fd; #let n <- IO::sys_send fd "x" 1i32;"#).is_err());
    for buffer in ["\"x\"", "arrayvl_new u8 1i32", "array_new u8 1i32"] {
        for length in ["2i32", "(i32_sub 0i32 1i32)"] {
            let owned = buffer != "\"x\"";
            let binding = if owned { "(fd,a,n)" } else { "(fd,n)" };
            let free = if owned { "array_free a;" } else { "" };
            let p = compile("", &format!("#let fd <- descriptor_socket (); #let a = {buffer}; #let {binding} <- IO::sys_send fd a {length}; {free} #let _ <- IO::sys_close fd;")).unwrap();
            use std::os::unix::process::ExitStatusExt;
            assert_eq!(io_output(&p, b"").status.signal(), Some(4));
        }
    }
    for body in [
        "#let fd <- descriptor_socket (); #let a = arrayvl_new i32 1i32; #let (fd,a,n) <- IO::sys_send fd a 1i32; array_free a;",
        "#let fd <- descriptor_socket (); #let a = arrayvl_new u8 1i32; #let (b,n) <- IO::sys_send fd a 1i32; array_free a; array_free b;",
        "#let n <- IO::sys_send 1i32 \"x\" 1i32;",
    ] {
        assert!(compile("", body).is_err());
    }
    assert!(
        compile(
            "#fn bad : () { #let n <- IO::sys_send IO::stdout \"x\" 1i32; () }",
            ""
        )
        .is_err()
    );
    assert!(compile("#fn bad : () #with PTX { #let n <- IO::sys_send IO::stdout \"x\" 1i32; () } #compile_ptx bad #to ptx;", "").is_err());
}

#[test]
fn owned_io_send_tcp_bytes_and_disconnected_peer() {
    use std::{
        io::Read,
        net::{Shutdown, TcpListener},
        process::Command,
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    for disconnected in [false, true] {
        let listener = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let port = listener.local_addr().unwrap().port();
        let send = if disconnected {
            r#"
            // Wait for EOF so the peer has shut down before the send loop.
            #let waiting = arrayvl_new u8 1i32;
            #let (fd,waiting,received) <- IO::sys_read fd waiting 1i32;
            array_free waiting;
            #let (fd,result) <- #loop (fd : FileDescriptor = fd) (i : i32 = 0i32) {
                #let (fd,n) <- IO::sys_send fd "x" 1i32;
                #if i32_lt n 0i32 { #break (fd,42i32); };
                #if i32_gte i 10000i32 { #break (fd,1i32); };
                #continue fd (i32_add i 1i32);
            };
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit result;
        "#
        } else {
            r#"
            #let (fd,n) <- IO::sys_send fd "hi" 2i32;
            #let a = array_set (arrayvl_new u8 1i32) 0i32 33u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            array_free a;
            #let a = array_set (array_new u8 1i32) 0i32 63u8;
            #let (fd,a,n) <- IO::sys_send fd a 1i32;
            #let (fd,a,z) <- IO::sys_send fd a 0i32;
            array_free a;
            #let (fd,z) <- IO::sys_send fd "" 0i32;
            #let _ <- IO::sys_close fd;
            #let _ <- IO::sys_exit 42i32;
        "#
        };
        let program=compile("", &format!("#let fd <- descriptor_socket (); #let (fd,status) <- IO::connect_tcp4 fd 127i32 0i32 0i32 1i32 {port}i32; {send}")).unwrap();
        let dir =
            std::env::temp_dir().join(format!("felis-send-{}-{disconnected}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("send");
        std::fs::write(&exe, source_bytes(&program)).unwrap();
        crate::cli::set_output_executable(&exe).unwrap();
        let mut child = Child(Command::new(&exe).spawn().unwrap());
        let (mut peer, _) = listener.accept().unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        if disconnected {
            peer.shutdown(Shutdown::Both).unwrap();
        } else {
            let mut bytes = Vec::new();
            peer.read_to_end(&mut bytes).unwrap();
            assert_eq!(bytes, b"hi!?");
        }
        let deadline = Instant::now() + Duration::from_secs(5);
        let status = loop {
            if let Some(s) = child.0.try_wait().unwrap() {
                break s;
            }
            assert!(Instant::now() < deadline, "send timeout");
            std::thread::sleep(Duration::from_millis(5));
        };
        assert_eq!(status.code(), Some(42));
        std::fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_send_fault_results_keep_owner_and_do_not_retry() {
    for result in [0, 2, -4, -9, -32] {
        let code = if result < 0 {
            format!("(i32_sub 0i32 {}i32)", -result)
        } else {
            format!("{result}i32")
        };
        for buffer in ["arrayvl_new u8 4i32", "array_new u8 4i32"] {
            let p = compile(
                "",
                &format!(
                    r#"
                #let fd <- descriptor_socket ();
                #let a = {buffer};
                #let a = array_set a 0i32 42u8;
                #let (fd,a,n) <- IO::sys_send fd a 4i32;
                #let (a,b) = array_get a 0i32;
                array_free a;
                #let _ <- IO::sys_close fd;
                #let _ <- IO::sys_exit (#if i32_eq n {code} {{ i32_from_u8 b }} #else {{ 1i32 }});
            "#
                ),
            )
            .unwrap();
            let dir = std::env::temp_dir()
                .join(format!("felis-send-fault-{}-{result}", std::process::id()));
            std::fs::create_dir_all(&dir).unwrap();
            let exe = dir.join("send");
            std::fs::write(&exe, source_bytes(&p)).unwrap();
            crate::cli::set_output_executable(&exe).unwrap();
            let script = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/book-byte-file-io/trace-io.py");
            let output = std::process::Command::new("python3")
                .arg(script)
                .arg(&exe)
                .arg("unused")
                .arg(format!("send:{result}"))
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
fn owned_io_tcp_validation_and_errors() {
    run(
        "",
        r#"
        #let fd <- descriptor_socket ();
        #let (fd,accepted) <- IO::accept fd;
        #let failed <- #match accepted { Result::err _ _ code => i32_lt code 0i32, Result::ok _ _ peer => { #let _ <- IO::sys_close peer; false }, };
        #let (fd,n) <- IO::bind_tcp4 fd 127i32 0i32 0i32 1i32 0i32;
        #let (fd,l) <- IO::listen fd 1i32;
        #let closed <- IO::sys_close fd;
        #let closed = #match closed { Result::ok _ _ _ => true, Result::err _ _ code => false, };
        #let _ <- IO::sys_exit (#if bool_and failed (bool_and closed (bool_and (i32_eq n 0i32) (i32_eq l 0i32))) {42i32} #else {1i32});
    "#,
        42,
    );
    for call in [
        "IO::socket_tcp4 1i32",
        "IO::socket_tcp4 () ()",
        "IO::accept 1i32",
        "IO::listen IO::stdout ()",
        "IO::bind_tcp4 IO::stdout 127i32 0i32 0i32 1i32 ()",
        "IO::connect_tcp4 IO::stdout 127i32 0i32 0i32 1i32 ()",
    ] {
        assert!(
            compile("", &format!("#let x <- {call};")).is_err(),
            "{call}"
        );
    }
    for call in [
        "IO::socket_tcp4 ()",
        "IO::accept IO::stdout",
        "IO::listen IO::stdout 1i32",
        "IO::bind_tcp4 IO::stdout 127i32 0i32 0i32 1i32 0i32",
        "IO::connect_tcp4 IO::stdout 127i32 0i32 0i32 1i32 1i32",
    ] {
        assert!(compile(&format!("#fn bad : () {{ #let x <- {call}; () }}"), "").is_err());
        assert!(
            compile(
                &format!(
                    "#fn bad : () #with PTX {{ #let x <- {call}; () }} #compile_ptx bad #to ptx;"
                ),
                ""
            )
            .is_err()
        );
    }
    for (octets, port, backlog) in [
        ("256i32 0i32 0i32 1i32", "0i32", "1i32"),
        ("127i32 (i32_sub 0i32 1i32) 0i32 1i32", "0i32", "1i32"),
        ("127i32 0i32 256i32 1i32", "0i32", "1i32"),
        ("127i32 0i32 0i32 256i32", "0i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "65536i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "(i32_sub 0i32 1i32)", "1i32"),
        ("127i32 0i32 0i32 1i32", "0i32", "0i32"),
        ("127i32 0i32 0i32 1i32", "0i32", "(i32_sub 0i32 1i32)"),
    ] {
        let p = compile("", &format!("#let fd <- descriptor_socket (); #let (fd,b) <- IO::bind_tcp4 fd {octets} {port}; #let (fd,l) <- IO::listen fd {backlog}; #let _ <- IO::sys_close fd;")).unwrap();
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(io_output(&p, b"").status.signal(), Some(4));
    }
}

#[test]
fn owned_io_tcp_listen_accept_read_and_bind_conflict() {
    use std::{
        io::{Read, Write},
        net::{TcpListener, TcpStream},
        process::{Command, Stdio},
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    let p = compile(
        "#use std_core::result::Result;",
        r#"
        #let s <- IO::arg 1i32;
        #let (s, len) = std_core::string::string_len s;
        #let (s, parsed) = std_core::integer_text::parse_i32_decimal s 0i32 len;
        std_core::string::string_free s;
        #let port = #match parsed { Result::ok _ _ p => p, Result::err _ _ e => 0i32, };
        #let fd <- descriptor_socket ();
        #let (fd,b) <- IO::bind_tcp4 fd 127i32 0i32 0i32 1i32 port;
        #if i32_lt b 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 10i32; };
        #let (fd,l) <- IO::listen fd 1i32;
        #if i32_lt l 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 11i32; };
        #let fd2 <- descriptor_socket ();
        #let (fd2,b2) <- IO::bind_tcp4 fd2 127i32 0i32 0i32 1i32 port;
        #let _ <- IO::sys_close fd2;
        #if i32_gte b2 0i32 { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 12i32; };
        #let out <- IO::stdout;
        #let _ <- IO::sys_write out "R" 1i32;
        #let (fd,accepted) <- IO::accept fd;
        #let peer <- #match accepted { Result::ok _ _ peer => peer, Result::err _ _ code => { #let _ <- IO::sys_close fd; #let _ <- IO::sys_exit 14i32; }, };
        #let a = arrayvl_new u8 1i32;
        #let (peer,a,n) <- IO::sys_read peer a 1i32;
        #let (a,b) = array_get a 0i32;
        array_free a;
        #let _ <- IO::sys_close peer;
        #let _ <- IO::sys_close fd;
        #let _ <- IO::sys_exit (#if i32_eq n 1i32 { i32_from_u8 b } #else { 13i32 });
    "#,
    )
    .unwrap();
    let dir = std::env::temp_dir().join(format!("felis-listener-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("listen");
    std::fs::write(&exe, source_bytes(&p)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut completed = false;
    for _ in 0..8 {
        let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reservation.local_addr().unwrap();
        drop(reservation);
        let mut child = Child(
            Command::new(&exe)
                .arg(addr.port().to_string())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        // A pipe marker proves listen completed without consuming an accept.
        let stdout = child.0.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut stdout = stdout;
            let mut b = [0];
            let r = stdout.read_exact(&mut b).map(|_| b);
            let _ = tx.send(r);
        });
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if !matches!(ready, Ok(Ok([b'R']))) {
            let _ = child.0.kill();
            let status = child.0.wait().unwrap();
            reader.join().unwrap();
            assert_eq!(
                status.code(),
                Some(10),
                "listen readiness failed: {ready:?}"
            );
            continue;
        }
        reader.join().unwrap();
        let mut peer = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
        peer.set_write_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        peer.write_all(&[42]).unwrap();
        let mut bytes = Vec::new();
        peer.read_to_end(&mut bytes).unwrap();
        assert!(bytes.is_empty());
        let deadline = Instant::now() + Duration::from_secs(5);
        loop {
            if let Some(status) = child.0.try_wait().unwrap() {
                assert_eq!(status.code(), Some(42));
                break;
            }
            assert!(Instant::now() < deadline);
            std::thread::sleep(Duration::from_millis(5));
        }
        completed = true;
        break;
    }
    assert!(completed, "port reservation raced on every attempt");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_tcp_fault_results_and_sockaddr_contract() {
    for (number, call, descriptor) in [
        (41, "IO::socket_tcp4 ()", true),
        (49, "IO::bind_tcp4 fd 1i32 2i32 3i32 254i32 4660i32", false),
        (
            42,
            "IO::connect_tcp4 fd 1i32 2i32 3i32 254i32 4660i32",
            false,
        ),
        (50, "IO::listen fd 7i32", false),
        (43, "IO::accept fd", true),
    ] {
        for result in [-4, -9, -98] {
            let setup = if number == 41 {
                ""
            } else {
                "#let fd <- descriptor_socket ();"
            };
            let action = if number == 41 {
                format!("#let outcome <- {call};")
            } else if descriptor {
                format!("#let (fd,outcome) <- {call};")
            } else {
                format!("#let (fd,n) <- {call};")
            };
            let observed = if descriptor {
                "#let n <- #match outcome { Result::err _ _ code => code, Result::ok _ _ fresh => { #let _ <- IO::sys_close fresh; 0i32 }, };"
            } else {
                ""
            };
            let close = if number == 41 {
                ""
            } else {
                "#let _ <- IO::sys_close fd;"
            };
            let p=compile("", &format!("{setup} {action} {observed} {close} #let _ <- IO::sys_exit (#if i32_eq n {result}i32 {{42i32}} #else {{1i32}});" )).unwrap();
            let dir = std::env::temp_dir().join(format!(
                "felis-tcp-fault-{}-{number}-{result}",
                std::process::id()
            ));
            std::fs::create_dir_all(&dir).unwrap();
            let exe = dir.join("tcp");
            std::fs::write(&exe, source_bytes(&p)).unwrap();
            crate::cli::set_output_executable(&exe).unwrap();
            let script = std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                .join("../../tests/testcases/book-byte-file-io/trace-io.py");
            let output = std::process::Command::new("python3")
                .arg(script)
                .arg(&exe)
                .arg("unused")
                .arg(format!("tcp:{number}:{result}"))
                .output()
                .unwrap();
            assert!(output.status.success(), "{output:?}");
            std::fs::remove_dir_all(dir).unwrap();
        }
    }
}

#[test]
fn owned_io_net_helpers_validation() {
    for (port, backlog) in [(0, 1), (-1, 1), (65536, 1), (1, 0), (1, -1)] {
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let r <- std_core::net::listen_loopback {port}i32 {backlog}i32; #let code <- #match r {{ Result::err _ _ TcpError::invalid_argument => 42i32, Result::err _ _ e => 1i32, Result::ok _ _ fresh => {{ #let _ <- std_core::net::close fresh; 2i32 }}, }}; #let _ <- IO::sys_exit code;"
            ),
            42,
        );
    }
    for length in [-1, 0, 5] {
        let check = if length == 0 {
            "#match r { Result::ok _ _ n => i32_eq n 0i32, Result::err _ _ e => false, }"
        } else {
            "#match r { Result::err _ _ TcpError::invalid_argument => true, Result::ok _ _ n => false, Result::err _ _ e => false, }"
        };
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let fd <- descriptor_socket (); #let b = arrayvl_new u8 4i32; #let b = array_set b 0i32 42u8; #let (fd, b, r) <- std_core::net::send_all fd b {length}i32; #let (b, x) = array_get b 0i32; array_free b; #let _ <- std_core::net::close fd; #let c = #if {check} {{ i32_from_u8 x }} #else {{ 1i32 }}; #let _ <- IO::sys_exit c;"
            ),
            42,
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn owned_io_net_helpers_faults() {
    for mode in [
        "full",
        "short",
        "zero",
        "error",
        "socket",
        "bind",
        "listen",
        "accept",
        "accept-error",
    ] {
        let body = if ["full", "short", "zero", "error"].contains(&mode) {
            let check = match mode {
                "zero" => {
                    "Result::err _ _ e => #match e { TcpError::zero_progress n => i32_eq n 1i32, _ => false, },"
                }
                "error" => {
                    "Result::err _ _ e => #match e { TcpError::os stage errno n => #match stage { TcpStage::send => bool_and (i32_eq errno -32i32) (i32_eq n 2i32), _ => false, }, _ => false, },"
                }
                _ => "Result::ok _ _ n => i32_eq n 4i32,",
            };
            let fallback = if matches!(mode, "zero" | "error") {
                "Result::ok _ _ n => false,"
            } else {
                "Result::err _ _ e => false,"
            };
            format!(
                r#"#let fd <- descriptor_socket ();
                #let b = arrayvl_new u8 8i32;
                #let b = array_set b 0i32 97u8; #let b = array_set b 1i32 98u8;
                #let b = array_set b 2i32 99u8; #let b = array_set b 3i32 100u8;
                #let (fd,b,r) <- std_core::net::send_all fd b 4i32;
                array_free b;
                #let _ <- std_core::net::close fd;
                #let ok <- #match r {{ {check} {fallback} }};
                #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"#
            )
        } else if mode.starts_with("accept") {
            let check = if mode == "accept" {
                "Result::ok _ _ fresh => { #let _ <- std_core::net::close fresh; true }, Result::err _ _ e => false,"
            } else {
                "Result::err _ _ e => #match e { TcpError::os stage errno n => #match stage { TcpStage::accept => bool_and (i32_eq errno -9i32) (i32_eq n 0i32), _ => false, }, _ => false, }, Result::ok _ _ fresh => { #let _ <- std_core::net::close fresh; false },"
            };
            format!(
                "#let fd <- descriptor_socket (); #let (fd,r) <- std_core::net::accept fd; #let ok <- #match r {{ {check} }}; #let _ <- std_core::net::close fd; #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"
            )
        } else {
            let (stage, errno) = match mode {
                "socket" => ("socket", -24),
                "bind" => ("bind", -98),
                _ => ("listen", -5),
            };
            format!(
                "#let r <- std_core::net::listen_loopback 4660i32 7i32; #let ok <- #match r {{ Result::err _ _ e => #match e {{ TcpError::os stage errno n => #match stage {{ TcpStage::{stage} => bool_and (i32_eq errno {errno}i32) (i32_eq n 0i32), _ => false, }}, _ => false, }}, Result::ok _ _ fresh => {{ #let _ <- std_core::net::close fresh; false }}, }}; #let _ <- IO::sys_exit (#if ok {{ 42i32 }} #else {{ 1i32 }});"
            )
        };
        let p = compile("#use std_core::result::Result; #use std_core::net::TcpError; #use std_core::net::TcpStage;", &body).unwrap();
        let dir = std::env::temp_dir().join(format!("felis-net-{}-{mode}", std::process::id()));
        std::fs::create_dir_all(&dir).unwrap();
        let exe = dir.join("net");
        std::fs::write(&exe, source_bytes(&p)).unwrap();
        crate::cli::set_output_executable(&exe).unwrap();
        let output = std::process::Command::new("python3")
            .arg(
                std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/book-byte-file-io/trace-net.py"),
            )
            .arg(&exe)
            .arg(mode)
            .output()
            .unwrap();
        assert!(output.status.success(), "{mode}: {output:?}");
        std::fs::remove_dir_all(dir).unwrap();
    }
}

#[test]
fn owned_io_net_helpers_loopback_echo() {
    use std::{
        io::{Read, Write},
        net::{TcpListener, TcpStream},
        process::{Command, Stdio},
        time::{Duration, Instant},
    };
    struct Child(std::process::Child);
    impl Drop for Child {
        fn drop(&mut self) {
            let _ = self.0.kill();
            let _ = self.0.wait();
        }
    }
    let p = compile(
        "#use std_core::result::Result;",
        r#"
        #let s <- IO::arg 1i32;
        #let (s, len) = std_core::string::string_len s;
        #let (s, parsed) = std_core::integer_text::parse_i32_decimal s 0i32 len;
        std_core::string::string_free s;
        #let port = #match parsed { Result::ok _ _ p => p, Result::err _ _ e => 0i32, };
        #let r <- std_core::net::listen_loopback port 1i32;
        #let fd <- #match r { Result::ok _ _ fresh => fresh, Result::err _ _ e => { #let _ <- IO::sys_exit 10i32; } , };
        #let r <- std_core::net::listen_loopback port 1i32;
        #match r { Result::ok _ _ other => { #let _ <- std_core::net::close other; #let _ <- std_core::net::close fd; #let _ <- IO::sys_exit 12i32; }, Result::err _ _ e => (), };
        #let out <- IO::stdout;
        #let _ <- IO::sys_write out "R" 1i32;
        #let (fd,r) <- std_core::net::accept fd;
        #let peer <- #match r { Result::ok _ _ fresh => fresh, Result::err _ _ e => { #let _ <- IO::sys_exit 10i32; }, };
        #let a = arrayvl_new u8 1i32;
        #let (peer,a,n) <- IO::sys_read peer a 1i32;
        #let (a,b) = array_get a 0i32;
        #let (peer,a,r) <- std_core::net::send_all peer a n;
        #let sent = #match r { Result::ok _ _ n => n, Result::err _ _ e => 0i32, };
        array_free a;
        #let _ <- std_core::net::close peer;
        #let _ <- std_core::net::close fd;
        #let _ <- IO::sys_exit (#if bool_and (i32_eq n 1i32) (i32_eq sent 1i32) { i32_from_u8 b } #else { 13i32 });
    "#,
    )
    .unwrap();
    let dir = std::env::temp_dir().join(format!("felis-net-echo-{}", std::process::id()));
    std::fs::create_dir_all(&dir).unwrap();
    let exe = dir.join("listen");
    std::fs::write(&exe, source_bytes(&p)).unwrap();
    crate::cli::set_output_executable(&exe).unwrap();
    let mut completed = false;
    for _ in 0..8 {
        let reservation = TcpListener::bind(("127.0.0.1", 0)).unwrap();
        let addr = reservation.local_addr().unwrap();
        drop(reservation);
        let mut child = Child(
            Command::new(&exe)
                .arg(addr.port().to_string())
                .stdout(Stdio::piped())
                .spawn()
                .unwrap(),
        );
        // A pipe marker proves listen completed without consuming an accept.
        let stdout = child.0.stdout.take().unwrap();
        let (tx, rx) = std::sync::mpsc::channel();
        let reader = std::thread::spawn(move || {
            let mut stdout = stdout;
            let mut b = [0];
            let r = stdout.read_exact(&mut b).map(|_| b);
            let _ = tx.send(r);
        });
        let ready = rx.recv_timeout(Duration::from_secs(5));
        if !matches!(ready, Ok(Ok([b'R']))) {
            let _ = child.0.kill();
            let status = child.0.wait().unwrap();
            reader.join().unwrap();
            assert_eq!(
                status.code(),
                Some(10),
                "listen readiness failed: {ready:?}"
            );
            continue;
        }
        reader.join().unwrap();
        let mut peer = TcpStream::connect_timeout(&addr, Duration::from_secs(5)).unwrap();
        peer.set_write_timeout(Some(Duration::from_secs(5)))
            .unwrap();
        peer.set_read_timeout(Some(Duration::from_secs(5))).unwrap();
        peer.write_all(&[42]).unwrap();
        let mut bytes = Vec::new();
        peer.read_to_end(&mut bytes).unwrap();
        assert_eq!(bytes, [42]);
        let deadline = Instant::now() + Duration::from_secs(5);
        loop {
            if let Some(status) = child.0.try_wait().unwrap() {
                assert_eq!(status.code(), Some(42));
                break;
            }
            assert!(Instant::now() < deadline);
            std::thread::sleep(Duration::from_millis(5));
        }
        completed = true;
        break;
    }
    assert!(completed, "port reservation raced on every attempt");
    std::fs::remove_dir_all(dir).unwrap();
}

#[test]
fn owned_io_connect_argument_bounds_and_bad_descriptor() {
    for (octets, port) in [
        ("256i32 0i32 0i32 1i32", "1i32"),
        ("127i32 -1i32 0i32 1i32", "1i32"),
        ("127i32 0i32 256i32 1i32", "1i32"),
        ("127i32 0i32 0i32 -1i32", "1i32"),
        ("127i32 0i32 0i32 1i32", "65536i32"),
        ("127i32 0i32 0i32 1i32", "-1i32"),
    ] {
        let p = compile(
            "",
            &format!("#let fd <- descriptor_socket (); #let (fd,n) <- IO::connect_tcp4 fd {octets} {port}; #let _ <- IO::sys_close fd;"),
        )
        .unwrap();
        use std::os::unix::process::ExitStatusExt;
        assert_eq!(io_output(&p, b"").status.signal(), Some(4));
        run(
            "#use std_core::result::Result; #use std_core::net::TcpError;",
            &format!(
                "#let r <- std_core::net::connect_ipv4 {octets} {port}; #let code <- #match r {{ Result::err _ _ TcpError::invalid_argument => 42i32, Result::err _ _ e => 1i32, Result::ok _ _ fd => {{ #let _ <- IO::sys_close fd; 2i32 }}, }}; #let _ <- IO::sys_exit code;"
            ),
            42,
        );
    }
    assert!(compile("", "#let fd <- descriptor_socket (); #let _ <- IO::sys_close fd; #let n <- IO::connect_tcp4 fd 127i32 0i32 0i32 1i32 1i32;").is_err());
}
