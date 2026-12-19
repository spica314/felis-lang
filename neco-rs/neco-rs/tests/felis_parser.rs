#![cfg(all(target_os = "linux", target_arch = "x86_64"))]
use neco_rs::compile_path_to_elf;
use neco_rs_parser::{
    Token,
    lossless::{LosslessSource, SourcePieceKind},
};
use std::{fs, path::PathBuf, process::Command};

#[path = "felis_parser/declarations.rs"]
mod declarations;

fn root() -> PathBuf {
    PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../..")
}
struct Temp(PathBuf);
impl Temp {
    fn new() -> Self {
        use std::sync::atomic::{AtomicUsize, Ordering};
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = loop {
            let id = NEXT.fetch_add(1, Ordering::Relaxed);
            let path =
                std::env::temp_dir().join(format!("felis-parser-{}-{id}", std::process::id()));
            match fs::create_dir(&path) {
                Ok(()) => break path,
                Err(error) if error.kind() == std::io::ErrorKind::AlreadyExists => continue,
                Err(error) => panic!("cannot create {path:?}: {error}"),
            }
        };
        std::os::unix::fs::symlink(root().join("std").canonicalize().unwrap(), path.join("std"))
            .unwrap();
        Self(path)
    }
}
impl Drop for Temp {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn literal(text: &str) -> String {
    format!(
        "\"{}\"",
        text.replace('\\', "\\\\")
            .replace('"', "\\\"")
            .replace('\n', "\\n")
            .replace('\r', "\\r")
            .replace('\t', "\\t")
    )
}
fn code(token: &Token) -> i32 {
    match token {
        Token::Keyword(_) => 4,
        Token::Identifier(_) => 5,
        Token::StringLiteral(_) => 6,
        Token::CharLiteral(_) => 7,
        Token::IntegerLiteral(_) => 8,
        Token::LeftParen(_) => 9,
        Token::RightParen(_) => 10,
        Token::LeftBrace(_) => 11,
        Token::RightBrace(_) => 12,
        Token::LeftBracket(_) => 13,
        Token::RightBracket(_) => 14,
        Token::Colon(_) => 15,
        Token::Semicolon(_) => 16,
        Token::Comma(_) => 17,
        Token::Equals(_) => 18,
        Token::Ampersand(_) => 19,
        Token::Underscore(_) => 20,
        Token::Dot(_) => 21,
        Token::DoubleColon(_) => 22,
        Token::Arrow(_) => 23,
        Token::FatArrow(_) => 24,
        Token::LeftArrow(_) => 25,
        Token::DotArrow(_) => 26,
        Token::AmpersandCaret(_) => 27,
        Token::PartialArrow(_) => 28,
        Token::EndOfFile(_) => 0,
    }
}
#[test]
fn felis_parser_manual_contracts_and_cleanup() {
    let temp = Temp::new();
    let exe = temp.0.join("fixture");
    compile_path_to_elf(&root().join("tests/testcases/std-felis-parser"), &exe)
        .unwrap_or_else(|error| panic!("{error}"));
    let output = Command::new(&exe).output().unwrap();
    assert_eq!(output.status.code(), Some(42), "{output:?}");
    assert!(
        output.stdout.is_empty() && output.stderr.is_empty(),
        "{output:?}"
    );
    // Existing ptrace observer verifies actual mapping ownership, not a synthetic counter.
    let trace = Command::new("python3")
        .arg(root().join("tests/testcases/owned-memory/trace.py"))
        .arg(&exe)
        .args(["0", "0"])
        .output()
        .unwrap();
    assert!(trace.status.success(), "{trace:?}");
    let report = String::from_utf8(trace.stdout).unwrap();
    assert!(
        report.contains("\"exit\": 42") && report.contains("\"live\": 0"),
        "{report}"
    );
}
#[test]
fn felis_lexer_matches_rust_lossless_and_lexes_itself() {
    let temp = Temp::new();
    let package = temp.0.join("comparison");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"comparison","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let fixture =
        fs::read_to_string(root().join("tests/testcases/std-felis-parser/src/main.fe")).unwrap();
    let mut source = fixture
        .split("#entrypoint main;")
        .next()
        .unwrap()
        .to_string();
    source.push_str(
        r#"
#use std_core::primitive::i32::i32_mod;
#use std_core::primitive::i32::i32_mul;
#fn digest : (v : Lexed) -> (Lexed, i32, i32) {
 #let (v, n) = std_felis_parser::lexed_len v;
 #let (v, hash) = #loop (v : Lexed = v) (i : i32 = 0i32) (hash : i32 = 0i32) {
  #if i32_eq i n { #break (v, hash); };
  #let (v, token) = std_felis_parser::lexed_get v i;
  #let hash = #match token {
   Option::none _ => -1i32,
   Option::some _ token => {
    #let Token { kind = kind, span = span } = token;
    #let Span { source_id = id, start = start, end = end } = span;
    #let h = i32_mod (i32_add (i32_mul hash 31i32) (tag kind)) 65521i32;
    #let h = i32_mod (i32_add (i32_mul h 31i32) (i32_mod start 65521i32)) 65521i32;
    i32_mod (i32_add (i32_mul h 31i32) (i32_mod end 65521i32)) 65521i32
   },
  };
  #continue v (i32_add i 1i32) hash;
 };
 (v, n, hash)
}
#entrypoint main;
#fn main : () #with IO {
"#,
    );
    let mut corpus = vec![
        "".to_string(),
        "#model M : S { #init i : S {} #action a : S -?> S #when (p) {} #invariant v : P {} #terminal t : P {} } #compile_ptx f #to g #block_x 32;".to_string(),
        "//猫\r\n/*犬*/".to_string(),
        "#fn f : i32 { 42i32 }".to_string(),
        "#fn f : i32 { -0xABi32 }".to_string(),
        "#fn f : f32 { 12.5f32 }".to_string(),
        "#fn f : StaticBytes { \"猫\\n\\\"\" }".to_string(),
        "#fn f : u8 { '\\n' }".to_string(),
        "#fn f : i32 { #let x = 1i32; #if true { x } #else { 2i32 } }".to_string(),
        "#use std_core::string::String;\u{2003}#type T : Type[0] { c : T, }".to_string(),
        "#fn f : (x : i32) -> i32 { #match x { _ => 1i32, } }".to_string(),
        "#fn f : i32 { /* nonnested /* */ 1i32 }".to_string(),
        "#fn f : StaticBytes { \"raw\nline\" }".to_string(),
    ];
    // Full library source is lexical self-hosting evidence only, not AST self-parse.
    corpus.push(fs::read_to_string(root().join("std/std_felis_parser/src/lib.fe")).unwrap());
    // Independent expected rejection spans, normalized from Rust scalar columns.
    for (text, kind, start, end) in [
        ("#wat", 3, 0, 4),
        ("#", 3, 0, 1),
        ("@", 2, 0, 1),
        ("猫", 2, 0, 3),
        ("\"abc", 4, 0, 4),
        ("'abc", 5, 0, 4),
        ("/*abc", 6, 0, 5),
        ("a /*", 6, 2, 4),
        ("a /", 2, 2, 3),
        ("-?", 2, 0, 1),
        ("-?x", 2, 0, 1),
    ] {
        let error = LosslessSource::parse(text).unwrap_err();
        let neco_rs_parser::Error::MessageWithSpan(_, span) = error else {
            panic!("{error}")
        };
        let offset = |pos: neco_rs_parser::FilePos| {
            let (mut row, mut col) = (0, 0);
            for (byte, ch) in text.char_indices() {
                if (row, col) == (pos.r, pos.c) {
                    return byte;
                }
                if ch == '\n' {
                    row += 1;
                    col = 0;
                } else {
                    col += 1;
                }
            }
            assert_eq!((row, col), (pos.r, pos.c));
            text.len()
        };
        assert_eq!(
            (offset(span.start), offset(span.end)),
            (start, end),
            "{text:?}"
        );
        source.push_str(&format!(
            "check_error (string_from_static {}) {kind}i32 {start}i32 {end}i32;\n",
            literal(text)
        ));
    }
    for (index, text) in corpus.iter().enumerate() {
        let parsed = LosslessSource::parse(text).unwrap_or_else(|e| panic!("corpus {index}: {e}"));
        let mut expected = Vec::new();
        for piece in parsed.pieces() {
            let tag = match piece.kind {
                SourcePieceKind::Token(i) => code(&parsed.tokens()[i]),
                SourcePieceKind::Whitespace => 1,
                SourcePieceKind::LineComment => 2,
                SourcePieceKind::BlockComment => 3,
            };
            expected.push((tag, piece.range.start, piece.range.end));
        }
        expected.push((0, text.len(), text.len()));
        let mut hash = 0i32;
        for (tag, start, end) in &expected {
            for field in [*tag, (*start % 65521) as i32, (*end % 65521) as i32] {
                hash = (hash * 31 + field) % 65521;
            }
        }
        source.push_str(&format!(
            "#let v = std_felis_parser::lex 17i32 (string_from_static {});\n",
            literal(text)
        ));
        source.push_str("#let (v, error) = std_felis_parser::lexed_error v; #match error { Option::none _ => (), Option::some _ _ => { require false; }, };\n");
        source.push_str(&format!("#let (v, count, hash) = digest v;  #if bool_not (bool_and (i32_eq count {}i32) (i32_eq hash {hash}i32)) {{ #let _ <- IO::sys_exit {}i32; }};\n", expected.len(), 60+index));
        source.push_str("#let (v, copy) = std_felis_parser::lexed_source v;\n");
        source.push_str(&format!(
            "same_text copy {}; std_felis_parser::lexed_free v;\n",
            literal(text)
        ));
    }
    source.push_str("#let _ <- IO::sys_exit 42i32; () }\n");
    fs::write(package.join("src/main.fe"), source).unwrap();
    let exe = temp.0.join("comparison-run");
    compile_path_to_elf(&package, &exe).unwrap_or_else(|error| panic!("{error}"));
    let output = Command::new(exe).output().unwrap();
    assert_eq!(output.status.code(), Some(42), "{output:?}");
    assert!(
        output.stdout.is_empty() && output.stderr.is_empty(),
        "{output:?}"
    );
}

#[test]
fn felis_parser_registration_is_opt_in_and_preserves_builtin_rejection() {
    let temp = Temp::new();
    fs::remove_file(temp.0.join("std")).unwrap();
    fs::create_dir(temp.0.join("std")).unwrap();
    for entry in fs::read_dir(root().join("std")).unwrap() {
        let path = entry.unwrap().path();
        let name = path.file_name().unwrap();
        if path.is_dir() && name != "std_felis_parser" {
            std::os::unix::fs::symlink(path.canonicalize().unwrap(), temp.0.join("std").join(name))
                .unwrap();
        }
    }
    let broken = temp.0.join("std/std_felis_parser");
    fs::create_dir_all(broken.join("src")).unwrap();
    fs::write(
        broken.join("neco-package.json"),
        r#"{"name":"std_felis_parser","felis-lib-entrypoint":"src/lib.fe"}"#,
    )
    .unwrap();
    fs::write(
        broken.join("src/lib.fe"),
        "@ invalid package must not be loaded",
    )
    .unwrap();
    let package = temp.0.join("unrelated");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"unrelated","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    fs::write(package.join("src/main.fe"), "#use std_core::io::IO; #entrypoint main; #fn main : () #with IO { #let _ <- IO::sys_exit 42i32; () }").unwrap();
    let exe = temp.0.join("unrelated-run");
    compile_path_to_elf(&package, &exe).unwrap_or_else(|error| panic!("{error}"));
    assert_eq!(Command::new(&exe).status().unwrap().code(), Some(42));
    fs::write(
        package.join("src/main.fe"),
        fs::read_to_string(
            root().join(
                "tests/testcases/qualified-builtin-validation/src/qualified-i32-primitive.fe",
            ),
        )
        .unwrap(),
    )
    .unwrap();
    let error = compile_path_to_elf(&package, &exe).unwrap_err().to_string();
    assert!(
        error.contains("builtin `missing::i32_add` unavailable in owned unit"),
        "{error}"
    );
}

// Test-only Rust oracle normalizes n-ary paths/applications/tuples to the
// Felis library's documented postorder binary representation.
fn term_oracle(term: &neco_rs_parser::Term, nodes: &mut Vec<(i32, i32, i32, String)>) -> i32 {
    use neco_rs_parser::{ArrowParameter, Term};
    fn push(
        nodes: &mut Vec<(i32, i32, i32, String)>,
        kind: i32,
        left: i32,
        right: i32,
        text: String,
    ) -> i32 {
        let index = nodes.len() as i32;
        nodes.push((kind, left, right, text));
        index
    }
    fn binder(b: &neco_rs_parser::TypedBinder, nodes: &mut Vec<(i32, i32, i32, String)>) -> i32 {
        let name = push(nodes, 1, -1, -1, b.name.clone());
        let ty = term_oracle(&b.ty, nodes);
        push(nodes, 8, name, ty, String::new())
    }
    match term {
        Term::Path(path) => {
            let mut root = if path.token_keyword_package.is_some() {
                push(nodes, 12, -1, -1, "#package".to_owned())
            } else {
                -1
            };
            for segment in &path.segments {
                let next = push(nodes, 1, -1, -1, segment.lexeme.clone());
                root = if root < 0 {
                    next
                } else {
                    push(nodes, 2, root, next, String::new())
                };
            }
            root
        }
        Term::IntegerLiteral(number) => push(nodes, 3, -1, -1, number.value.clone()),
        Term::StringLiteral(_) => push(nodes, 10, -1, -1, String::new()),
        Term::CharLiteral(_) => push(nodes, 11, -1, -1, String::new()),
        Term::Unit => push(nodes, 4, -1, -1, String::new()),
        Term::Group(inner) => {
            let inner = term_oracle(inner, nodes);
            push(nodes, 5, inner, -1, String::new())
        }
        Term::Application { callee, arguments } => {
            let mut root = term_oracle(callee, nodes);
            for argument in arguments {
                let argument = term_oracle(argument, nodes);
                root = push(nodes, 6, root, argument, String::new());
            }
            root
        }
        Term::Arrow(arrow) => {
            let left = match &arrow.parameter {
                ArrowParameter::Domain(domain) => term_oracle(domain, nodes),
                ArrowParameter::Binder(b) => binder(b, nodes),
            };
            let right = term_oracle(&arrow.result, nodes);
            push(nodes, 7, left, right, String::new())
        }
        Term::TypedBinder(b) => binder(b, nodes),
        Term::FieldAccess { receiver, field } => {
            let left = term_oracle(receiver, nodes);
            let right = push(nodes, 1, -1, -1, field.clone());
            push(nodes, 13, left, right, String::new())
        }
        Term::MethodCall { receiver, method } => {
            let left = term_oracle(receiver, nodes);
            let right = push(nodes, 1, -1, -1, method.clone());
            push(nodes, 14, left, right, String::new())
        }
        Term::Forall(forall) => {
            let left = binder(&forall.binder, nodes);
            let right = term_oracle(&forall.body, nodes);
            push(nodes, 15, left, right, String::new())
        }
        Term::Tuple(elements) => {
            let mut elements = elements.iter();
            let first = term_oracle(elements.next().unwrap(), nodes);
            let mut root = push(nodes, 9, first, -1, String::new());
            for element in elements {
                let right = term_oracle(element, nodes);
                root = push(nodes, 9, root, right, String::new());
            }
            push(nodes, 5, root, -1, String::new())
        }
        other => panic!("unsupported oracle shape {other:?}"),
    }
}
#[test]
fn felis_term_fragments_match_rust_ast() {
    let temp = Temp::new();
    let package = temp.0.join("term-comparison");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"term-comparison","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let fixture =
        fs::read_to_string(root().join("tests/testcases/std-felis-parser/src/main.fe")).unwrap();
    let mut source = fixture
        .split("#entrypoint main;")
        .next()
        .unwrap()
        .to_owned();
    source.push_str(r#"
#fn shape : (term : ParsedTerm) -> (index : i32) -> (code : i32) -> (left : i32) -> (right : i32) -> (text : StaticBytes) -> ParsedTerm #with IO {
 #let (term, node) = std_felis_parser::term_node term index;
 #match node {
  Option::none _ => { require false; term },
  Option::some _ node => {
   #let TermNode { kind = kind, span = span, left = a, right = b } = node;
   require (bool_and (i32_eq (term_tag kind) code) (bool_and (i32_eq (index_value a) left) (i32_eq (index_value b) right)));
   #if bool_not (i32_eq (static_bytes_len text) 0i32) {
    #let (term, actual) = std_felis_parser::term_text term span;
    #match actual { Option::some _ actual => { same_text actual text; }, Option::none _ => { require false; }, }; term
   } #else { term }
  },
 }
}
"#);
    let mut calls = String::new();
    let corpus = [
        "a",
        "a::b::c",
        "#package /*猫*/ :: a::b",
        "f #package::a[T]",
        "a[T].f.>m x",
        "(f x).>m[T].field",
        "#package::a.>m #package::b.c",
        "#forall x : A -> B, f x -> C",
        "A -> #forall x : T, #forall y : U x, F y",
        "f[#forall x : A, x] (#forall y : B, y)",
        "(#forall x : A, x, f.>m)",
        "(#forall x : A, x) -> B",
        "()",
        "(a)",
        "((a))",
        "(a,)",
        "(a,b,c,)",
        "f a b",
        "f[a] b",
        "f[a b][c]",
        "f (a b)",
        "f[a -> b] c",
        "a -> b -> c",
        "(a -> b) -> c",
        "f a -> g b",
        "a -> f b c",
        "(x : Type[0]) -> Vec x",
        "(x : (A, B)) -> ()",
        "(x:A)",
        "(f a, (b,), ())",
        "Vec (Option A)",
        "Type[0]",
        "42i32",
        "-0xABu8",
        "12.5f32",
        "a /*猫*/ :: b\r\n",
        "( /*a*/ x /*b*/ : A /*c*/ ) -> B",
        "(a -> b, f[c], d)",
        "\"猫\\n\"",
        "\"raw\nline\"",
        "\"\\0\\t\\r\\\"\\\\\"",
        "'a'",
        "'\\n'",
        "(\"a\", 'x')",
    ];
    for (case, text) in corpus.into_iter().enumerate() {
        source.push_str(&format!(
            "#fn case_{case} : (unit : ()) -> () #with IO {{\n"
        ));
        calls.push_str(&format!("case_{case} ();\n"));
        let wrapper = format!("#fn oracle : () {{ {text} }}");
        let (_, syntax) = neco_rs_parser::parse_source(&wrapper).unwrap();
        let syntax = syntax.unwrap();
        let neco_rs_parser::Item::Function(function) = &syntax.items[0] else {
            panic!()
        };
        let mut nodes = Vec::new();
        let root = term_oracle(function.body.tail.as_deref().unwrap(), &mut nodes);
        source.push_str(&format!(
            "#let term = std_felis_parser::parse_term 17i32 (string_from_static {});\n",
            literal(text)
        ));
        source.push_str(&format!(
            "#let term <- term_ok term {root}i32 {}i32;\n",
            nodes.len()
        ));
        for (index, (kind, left, right, text)) in nodes.iter().enumerate() {
            source.push_str(&format!(
                "#let term <- shape term {index}i32 {kind}i32 {left}i32 {right}i32 {};\n",
                literal(text)
            ));
        }
        source.push_str("std_felis_parser::term_free term; () }\n");
    }
    // Rust extends the path within an existing Application. The handwritten
    // fixture checks the same case with Felis nodes in source order.
    let (_, syntax) =
        neco_rs_parser::parse_source("#fn oracle : () { #package::a[T]::b.f.>m x }").unwrap();
    let syntax = syntax.unwrap();
    let neco_rs_parser::Item::Function(function) = &syntax.items[0] else {
        panic!()
    };
    let mut nodes = Vec::new();
    let root = term_oracle(function.body.tail.as_deref().unwrap(), &mut nodes);
    let expected = [
        (12, -1, -1, "#package"),
        (1, -1, -1, "a"),
        (2, 0, 1, ""),
        (1, -1, -1, "b"),
        (2, 2, 3, ""),
        (1, -1, -1, "T"),
        (6, 4, 5, ""),
        (1, -1, -1, "f"),
        (13, 6, 7, ""),
        (1, -1, -1, "m"),
        (14, 8, 9, ""),
        (1, -1, -1, "x"),
        (6, 10, 11, ""),
    ];
    assert_eq!(root, 12);
    assert_eq!(
        nodes
            .iter()
            .map(|(kind, left, right, text)| (*kind, *left, *right, text.as_str()))
            .collect::<Vec<_>>(),
        expected
    );

    source.push_str("#entrypoint main;\n#fn main : () #with IO {\n");
    source.push_str(&calls);
    for (text, code, start, end) in [
        ("", 2, 0, 0),
        ("a::", 3, 3, 3),
        ("a ->", 2, 4, 4),
        ("(a", 4, 2, 2),
        ("a[b", 5, 3, 3),
        ("a;", 6, 1, 2),
        ("(a,,b)", 2, 3, 4),
        ("(x :)", 2, 4, 5),
        ("\"a\\q\"", 8, 0, 5),
        ("''", 8, 0, 2),
        ("'ab'", 8, 0, 4),
        ("'猫'", 8, 0, 5),
        ("#package", 9, 8, 8),
        ("#package::", 3, 10, 10),
        ("(a)[T]::b", 10, 6, 8),
        ("x.f[T]::b", 10, 6, 8),
        ("a[T]::", 3, 6, 6),
        ("x.>", 3, 3, 3),
        ("x. 123", 3, 3, 6),
        ("#forall : A, x", 3, 8, 9),
        ("#forall x A, x", 11, 10, 11),
        ("#forall x : A; x", 12, 13, 14),
        ("#forall x : A,", 2, 14, 14),
        ("f #forall x : A, x", 2, 2, 9),
    ] {
        let wrapper = format!("#type_alias oracle = {text};");
        assert!(neco_rs_parser::parse_source(&wrapper).is_err(), "{text:?}");
        source.push_str(&format!(
            "check_term_bad {} {code}i32 {start}i32 {end}i32;\n",
            literal(text)
        ));
    }
    source.push_str("#let _ <- IO::sys_exit 42i32; () }\n");
    fs::write(package.join("src/main.fe"), source).unwrap();
    let exe = temp.0.join("term-comparison-run");
    compile_path_to_elf(&package, &exe).unwrap_or_else(|error| panic!("{error}"));
    let output = Command::new(exe).output().unwrap();
    assert_eq!(output.status.code(), Some(42), "{output:?}");
    assert!(
        output.stdout.is_empty() && output.stderr.is_empty(),
        "{output:?}"
    );
}

#[test]
fn felis_file_parser_reads_itself_and_stage_one() {
    let temp = Temp::new();
    let package = temp.0.join("file-probe");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"file-probe","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    fs::write(
        package.join("src/main.fe"),
        include_str!("felis_parser/file_probe.fe"),
    )
    .unwrap();
    let exe = temp.0.join("file-parser");
    compile_path_to_elf(&package, &exe).unwrap_or_else(|error| panic!("{error}"));
    let check = |path: &std::path::Path| {
        let source = fs::read_to_string(path).unwrap();
        let (_, syntax) = neco_rs_parser::parse_source(&source).unwrap();
        use neco_rs_parser::Item;
        let mut expected = String::new();
        if let Some(file) = syntax {
            for item in file.items.iter().rev() {
                let (public, tag) = match item {
                    Item::Use(v) => (v.token_keyword_pub.is_some(), "11"),
                    Item::Mod(v) => (v.token_keyword_pub.is_some(), "12"),
                    Item::EntryPoint(_) => (false, "13"),
                    Item::Function(v) => (v.token_keyword_pub.is_some(), "14"),
                    Item::Struct(v) => (v.token_keyword_pub.is_some(), "15"),
                    Item::Type(v) => (v.token_keyword_pub.is_some(), "16"),
                    Item::BindBuiltin(_) => (false, "17"),
                    Item::TypeAlias(v) => (v.token_keyword_pub.is_some(), "18"),
                    Item::Trait(v) => (v.token_keyword_pub.is_some(), "19"),
                    Item::Implementation(_) => (false, "20"),
                    Item::CompilePtx(_) => (false, "21"),
                    Item::Prop(v) => (v.token_keyword_pub.is_some(), "22"),
                    Item::Theorem(v) => (v.token_keyword_pub.is_some(), "23"),
                    Item::Model(_) => (false, "24"),
                };
                if public {
                    expected.push_str("90");
                }
                expected.push_str(tag);
            }
        }
        let result = Command::new(&exe).arg(path).output().unwrap();
        let output = String::from_utf8(result.stdout).unwrap();
        assert!(
            result.status.success(),
            "{path:?} failed at byte {output} ({:?})",
            result.status
        );
        assert_eq!(output, expected, "{path:?}");
    };
    let mut sources = vec![root().join("neco-felis/tests/fixtures/exit-37.fe")];
    for dir in [
        "std",
        "examples",
        "projects",
        "neco-felis/compiler/src",
        "neco-felis/cli/src",
    ] {
        let before = sources.len();
        let mut pending = vec![root().join(dir)];
        while let Some(dir) = pending.pop() {
            for entry in fs::read_dir(dir).unwrap() {
                let entry = entry.unwrap();
                let ty = entry.file_type().unwrap();
                if ty.is_dir() {
                    pending.push(entry.path());
                } else if ty.is_file() && entry.path().extension().is_some_and(|ext| ext == "fe") {
                    sources.push(entry.path());
                }
            }
        }
        assert!(sources.len() > before, "empty source directory {dir}");
    }
    sources.sort();
    for path in sources {
        check(&path);
    }
    let path = temp.0.join("sample.fe");
    // Exercise the Felis parser alone, without depending on the host
    // parser's call stack for a deliberately long chain.
    let chain = "#if p { a } #else ".repeat(4096);
    let arrows = "A -> ".repeat(4096);
    for source in [
        format!("#fn f : X {{ {chain}{{ b }} }}"),
        format!("#fn f : {arrows}B {{ b }}"),
    ] {
        fs::write(&path, source).unwrap();
        let output = Command::new(&exe).arg(&path).output().unwrap();
        assert!(output.status.success(), "{output:?}");
        assert_eq!(output.stdout, b"14");
    }

    for source in [
        "// no items",
        "#model M : S {}",
        "#model M : S { #init i : S {} #action f : A -> B -?> C #when (p x) { x } }",
        "#model M : S { #action f : A -?> B {} } #model N : S { #invariant f : P {} }",
        "#pub #prop P[u] : Prop[u] { #pub intro[v] : P[v], }",
        "#theorem t[u][v] : T { #fn f[w] : T { x } f[u] }",
        "#fn f[u] : A { #theorem p : P { x } y }",
        "#struct S[u] : Type[u] {} #trait T[u] : Type[u] {}",
        "#compile_ptx f #to out #with sm_80 #block_x 0;",
        "#compile_ptx f #to out;",
        "#compile_ptx f #to out #with sm_52;",
        "#compile_ptx f #to out #block_x -2147483648;",
        "#compile_ptx f #to out #with sm_80 #block_x 2147483647;",
        "#fn f : () #requires a::T X #requires U Y #with IO {}",
        "#impl (a : T) (b : U) : V (X a b) #requires Y a #requires Z b {}",
        "#impl T Y { #pub #fn g : () {} }",
        "#pub #trait T : Type[0] { f : () #with IO, } #impl a::T X { #fn f : () #with IO {} }",
        r#"#bind_builtin "Array" #as Array; #pub #type_alias Pair = (i32, i32);"#,
        "#pub #use #package::a::b #as c; #fn f : () { #let x : A = a; #return x; }",
        "#fn f : () { #match v { A::b (a, _) #if ok => S { x = a }, _ => {}, } }",
        "#fn f : () { #loop (x : A = y) { #if p { #break; }; #continue x; } }",
    ] {
        fs::write(&path, source).unwrap();
        check(&path);
    }
    for source in [
        "#fn f : () {} garbage",
        "#fn f : () {} #fn g : () { #let x = ; }",
        "#entrypoint main; /*",
        "#use a::;",
        "#pub #model M : S {}",
        "#model M : S { #fn x : S {} }",
        "#model M : S { #init x : S {} #terminal x : P {} }",
        "#model M : S { #action f : A -> B {} }",
        "#model M : S { #action f : A -?> B -> C {} }",
        "#model M : S { #action f : A -?> B -?> C {} }",
        "#model M : S { #action f : A -?> B #when p {} }",
        "#model M : S { #action f : A -?> B #when () {} }",
        "#model M : S { #invariant f : T #when (p) {} }",
        "#fn f : A -?> B {}",
        "#theorem t : X #with IO {}",
        "#theorem t : X #requires A B {}",
        "#prop P[u : X {}",
        "#fn f[] : T {}",
        "#fn f : X { #fn g : T }",
        "#compile_ptx f out;",
        "#pub #compile_ptx f #to out;",
        "#compile_ptx f #to out #with sm_90;",
        "#compile_ptx f #to out #block_x 0x80;",
        "#compile_ptx f #to out #block_x 1.0;",
        "#compile_ptx f #to out #block_x 2147483648;",
        "#compile_ptx f #to out #block_x -2147483649;",
        "#compile_ptx f #to out #block_x 64 #with sm_80;",
        "#fn f : () #requires A {}",
        "#fn f : () #requires A B -> C {}",
        "#fn f : () #requires A (x : T) {}",
        "#fn f : () #with IO #requires A T {}",
        "#impl (T) : A B {}",
        "#impl (a : T) A B {}",
        "#impl (a : T) : A B #requires C {}",
        "#pub #impl T X {}",
        "#impl T {}",
        "#impl T X { #type A : Type[0] {} }",
        "#trait T : Type[0] { #pub f : (), }",
        "#trait T : Type[0] { f : () #with , }",
        "#trait T : Type[0] { f : () {} }",
        "#bind_builtin Array #as A;",
        r#"#pub #bind_builtin "A" #as A;"#,
        r#"#bind_builtin "A" A;"#,
        r#"#bind_builtin "A" #as ;"#,
        "#type_alias Bad = ;",
        "#type_alias Bad T;",
        "#type_alias Bad = T",
        "#pub #entrypoint main;",
        "#type T : Type[0] { t : T }",
        "#fn f : () { #match x { _ => y } }",
        "#fn f : () { #let (x,,y) = z; }",
        "#fn f : () { S { a = } }",
        "#fn f : () { #match x { _ y, } }",
    ] {
        assert!(neco_rs_parser::parse_source(source).is_err(), "{source}");
        fs::write(&path, source).unwrap();
        let result = Command::new(&exe).arg(&path).output().unwrap();
        assert_eq!(result.status.code(), Some(1), "{source}");
    }
}
