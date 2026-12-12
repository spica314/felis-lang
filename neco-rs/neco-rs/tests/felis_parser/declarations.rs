use super::{Temp, compile_path_to_elf, fs, literal, root, term_oracle};
use neco_rs_parser::{Item, Span, lossless::LosslessSource};
use std::{fmt::Write, process::Command};

const PROBE: &str = r#"
#use std_felis_parser::Declaration;
#use std_felis_parser::EntryPointDeclaration;
#use std_felis_parser::FunctionDeclaration;
#use std_felis_parser::ParsedDeclaration;
#use std_felis_parser::Span;
#use std_felis_parser::TermKind;
#use std_felis_parser::TermNode;
#use std_core::io::IO;
#use std_core::option::Option;
#use std_core::primitive::bool::bool_and;
#use std_core::primitive::bool::bool_not;
#use std_core::primitive::i32::i32_eq;
#use std_core::string::string_eq;
#use std_core::string::string_free;
#use std_core::string::string_from_static;

#fn require : (ok : bool) -> () #with IO {
 #if bool_not ok { #let _ <- IO::sys_exit 1i32; };
 ()
}
#fn check_span : (span : Span) -> (expected : (i32, i32)) -> () #with IO {
 #let Span { source_id = id, start = lo, end = hi } = span;
 #let (a, b) = expected;
 require (bool_and (i32_eq id 17i32) (bool_and (i32_eq lo a) (i32_eq hi b)));
 ()
}
#fn check_optional_span : (span : Option Span) -> (expected : (i32, i32)) -> () #with IO {
 #match span {
  Option::some _ span => check_span span expected,
  Option::none _ => { #let (lo, hi) = expected; require (i32_eq lo -1i32); },
 }
}
#fn index_value : (index : Option i32) -> i32 {
 #match index { Option::some _ index => index, Option::none _ => -1i32, }
}
#fn check_entrypoint : (owner : ParsedDeclaration) -> (decl_span : (i32, i32)) -> (name_span : (i32, i32)) -> ParsedDeclaration #with IO {
 #let (owner, root) = std_felis_parser::declaration_root owner;
 #match root {
  Option::some _ (Declaration::entrypoint value) => {
   #let EntryPointDeclaration { span = span, name = name } = value;
   check_span span decl_span;
   check_span name name_span;
  },
  _ => { require false; },
 };
 owner
}
#fn check_function : (owner : ParsedDeclaration) -> (decl_span : (i32, i32)) -> (name_span : (i32, i32)) -> (pub_span : (i32, i32)) -> (effect_span : (i32, i32)) -> (body_span : (i32, i32)) -> (roots : (i32, i32)) -> ParsedDeclaration #with IO {
 #let (owner, root) = std_felis_parser::declaration_root owner;
 #match root {
  Option::some _ (Declaration::function value) => {
   #let FunctionDeclaration { span = span, visibility = visibility, name = name, ty = ty, effect = effect, body = body, tail = tail } = value;
   check_span span decl_span;
   check_span name name_span;
   check_optional_span visibility pub_span;
   check_optional_span effect effect_span;
   check_span body body_span;
   #let (ty_root, tail_root) = roots;
   require (bool_and (i32_eq ty ty_root) (i32_eq (index_value tail) tail_root));
  },
  _ => { require false; },
 };
 owner
}
#fn term_tag : (kind : TermKind) -> i32 { #match kind {
 TermKind::name => 1i32, TermKind::path => 2i32, TermKind::number => 3i32,
 TermKind::unit => 4i32, TermKind::group => 5i32, TermKind::application => 6i32,
 TermKind::arrow => 7i32, TermKind::binder => 8i32, TermKind::tuple => 9i32,
 TermKind::string_literal => 10i32, TermKind::char_literal => 11i32, TermKind::package_root => 12i32,
 TermKind::field_access => 13i32, TermKind::method_call => 14i32, TermKind::forall => 15i32,
} }
#fn check_node : (owner : ParsedDeclaration) -> (index : i32) -> (shape : (i32, i32, i32)) -> (spelling : StaticBytes) -> ParsedDeclaration #with IO {
 #let (owner, node) = std_felis_parser::declaration_term_node owner index;
 #match node {
  Option::none _ => { require false; owner },
  Option::some _ node => {
   #let TermNode { kind = kind, span = span, left = left, right = right } = node;
   #let (tag, a, b) = shape;
   require (i32_eq (term_tag kind) tag);
   require (bool_and (i32_eq (index_value left) a) (i32_eq (index_value right) b));
   #if i32_eq (static_bytes_len spelling) 0i32 { owner } #else {
    #let (owner, text) = std_felis_parser::declaration_text owner span;
    #match text {
     Option::none _ => { require false; },
     Option::some _ text => {
      #let (text, expected, equal) = string_eq text (string_from_static spelling);
      string_free text;
      string_free expected;
      require equal;
     },
    };
    owner
   }
  },
 }
}
#fn reject : (text : StaticBytes) -> () #with IO {
 #let owner = std_felis_parser::parse_declaration 17i32 (string_from_static text);
 #let (owner, root) = std_felis_parser::declaration_root owner;
 #let (owner, error) = std_felis_parser::declaration_error owner;
 #match (root, error) { (Option::none _, Option::some _ _) => (), _ => { require false; }, };
 std_felis_parser::declaration_free owner;
 ()
}
"#;

fn span_literal(source: &LosslessSource, span: Option<Span>) -> String {
    if let Some(span) = span {
        let start = source.source().byte_offset(span.start).unwrap();
        let end = source.source().byte_offset(span.end).unwrap();
        format!("({start}i32, {end}i32)")
    } else {
        "(-1i32, -1i32)".into()
    }
}

fn compare_item(probe: &mut String, case: usize, text: &str) {
    let parsed = LosslessSource::parse(text).unwrap_or_else(|error| panic!("{text:?}: {error}"));
    let [item] = &parsed.syntax().unwrap().items[..] else {
        panic!("expected exactly one Rust declaration in {text:?}");
    };
    let first = parsed.tokens()[0].span().start;
    writeln!(
        probe,
        "#fn decl_{case} : (unit : ()) -> () #with IO {{
#let owner = std_felis_parser::parse_declaration 17i32 (string_from_static {});",
        literal(text)
    )
    .unwrap();

    let mut nodes = Vec::new();
    match item {
        Item::EntryPoint(entry) => {
            let whole = Span {
                start: first,
                end: entry.token_semi.span.end,
            };
            writeln!(
                probe,
                "#let owner <- check_entrypoint owner {} {};",
                span_literal(&parsed, Some(whole)),
                span_literal(&parsed, Some(entry.token_ident.span)),
            )
            .unwrap();
        }
        Item::Function(function) => {
            assert!(function.name.suffixes.is_empty());
            assert!(function.requirements.is_empty());
            assert!(function.body.statements.is_empty());
            let body = function.body.span.unwrap();
            let whole = Span {
                start: first,
                end: body.end,
            };
            let ty = term_oracle(&function.ty, &mut nodes);
            let tail = function
                .body
                .tail
                .as_deref()
                .map_or(-1, |term| term_oracle(term, &mut nodes));
            writeln!(
                probe,
                "#let owner <- check_function owner {} {} {} {} {} ({ty}i32, {tail}i32);",
                span_literal(&parsed, Some(whole)),
                span_literal(&parsed, function.name.span),
                span_literal(&parsed, function.token_keyword_pub.as_ref().map(|t| t.span)),
                span_literal(&parsed, function.effect.as_ref().map(|t| t.span)),
                span_literal(&parsed, Some(body)),
            )
            .unwrap();
        }
        _ => panic!("unexpected item kind in {text:?}"),
    }

    writeln!(
        probe,
        "#let (owner, count) = std_felis_parser::declaration_term_len owner;
require (i32_eq count {}i32);",
        nodes.len(),
    )
    .unwrap();
    for (index, (tag, left, right, text)) in nodes.into_iter().enumerate() {
        writeln!(
            probe,
            "#let owner <- check_node owner {index}i32 ({tag}i32, {left}i32, {right}i32) {};",
            literal(&text),
        )
        .unwrap();
    }
    probe.push_str(
        "#let (owner, error) = std_felis_parser::declaration_error owner;
         #match error { Option::none _ => (), _ => { require false; }, };
         std_felis_parser::declaration_free owner }
",
    );
}

#[test]
fn felis_declaration_fragments_match_rust_ast() {
    let temp = Temp::new();
    let package = temp.0.join("declaration-comparison");
    fs::create_dir_all(package.join("src")).unwrap();
    fs::write(
        package.join("neco-package.json"),
        r#"{"name":"declaration-comparison","felis-bin-entrypoints":["src/main.fe"]}"#,
    )
    .unwrap();
    let stage_one = root().join("neco-felis/tests/fixtures");
    let unit = fs::read_to_string(stage_one.join("unit.fe")).unwrap();
    let (entry, function) = unit.split_at(unit.find(';').unwrap() + 1);
    let accepted = [
        " \t#entrypoint /*猫*/ main ; // trailing\r\n",
        "#fn empty : () { /* empty */ }",
        entry,
        function,
        "#pub /*猫*/ #fn id : (x : A) -> A\r\n #with IO { x }",
        "#fn map : #forall T : Type[0], (x : T) -> Vec T { #package::f[T] x }",
        "#fn method : A -> B { a.f.>m x }",
        "#fn lit : i32 { -37i32 }",
        "#fn pair : (A, B) -> (B, A) { (b, a,) }",
        "#fn quoted : () { \"猫\\n\" }",
    ];
    let mut probe = PROBE.to_owned();
    for (case, text) in accepted.into_iter().enumerate() {
        compare_item(&mut probe, case, text);
    }

    probe.push_str("#entrypoint main;\n#fn main : () #with IO {\n");
    for case in 0..accepted.len() {
        writeln!(probe, "decl_{case} ();").unwrap();
    }
    for text in [
        "#pub #entrypoint main;",
        "#entrypoint ;",
        "#entrypoint main",
        "#entrypoint main; @",
        "#fn : () {}",
        "#fn f () {}",
        "#fn f : {}",
        "#fn f : () #with {}",
        "#fn f : () ;",
        "#fn f : () { f",
        "#fn f : () { a, }",
        "#fn f : () { \"bad\\q\" }",
    ] {
        assert!(neco_rs_parser::parse_source(text).is_err(), "{text:?}");
        writeln!(probe, "reject {};", literal(text)).unwrap();
    }
    let exit = fs::read_to_string(stage_one.join("exit-37.fe")).unwrap();
    for text in [
        "",
        unit.as_str(),
        exit.as_str(),
        &exit[exit.find("#fn").unwrap()..],
        "#fn f : () {} #fn g : () {}",
        "#use a;",
        "#fn f[T] : () {}",
        "#fn f : () #requires Trait T {}",
        "#fn f : () { a; }",
        "#fn f : () { A { x = a } }",
    ] {
        let parsed = neco_rs_parser::parse_source(text);
        assert!(parsed.is_ok(), "{text:?}: {parsed:?}");
        writeln!(probe, "reject {};", literal(text)).unwrap();
    }

    probe.push_str("#let _ <- IO::sys_exit 42i32; () }\n");
    fs::write(package.join("src/main.fe"), probe).unwrap();
    let executable = temp.0.join("declaration-comparison.elf");
    compile_path_to_elf(&package, &executable).unwrap_or_else(|error| panic!("{error}"));
    let output = Command::new(executable).output().unwrap();
    assert_eq!(output.status.code(), Some(42), "{output:?}");
    assert!(
        output.stdout.is_empty() && output.stderr.is_empty(),
        "{output:?}"
    );
}
