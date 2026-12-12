use neco_rs_parser::source_map::{SourceFileId, SourceMap, SourceText};
use neco_rs_parser::{FilePos, Item, Statement, Term, parse_source};

#[test]
fn unicode_crlf_tab_eof_and_invalid_ranges() {
    let text = SourceText::new("α\t猫\r\nx\n");
    assert_eq!(text.byte_offset(FilePos { r: 0, c: 2 }).unwrap(), 3);
    assert_eq!(text.display_position(3).unwrap(), (1, 3));
    assert_eq!(text.display_column(3, 4).unwrap(), 5);
    assert_eq!(text.byte_offset(FilePos { r: 1, c: 0 }).unwrap(), 8);
    assert_eq!(text.byte_offset(FilePos { r: 2, c: 0 }).unwrap(), 10);
    assert!(text.byte_offset(FilePos { r: 0, c: 6 }).is_err());
    assert!(text.byte_offset(FilePos { r: 3, c: 0 }).is_err());
    assert!(text.display_position(1).is_err());
    assert!(text.display_column(0, 0).is_err());
    let mut map = SourceMap::default();
    let a = map.register("same/src/lib.fe".into(), text.clone());
    let b = map.register("same/src/lib.fe".into(), text);
    assert_ne!(a, b);
    let span = map.span(a, 3, 6).unwrap();
    assert_eq!(map.snippet(span).unwrap(), "猫");
    assert!(map.span(a, 4, 6).is_err());
    assert!(map.span(a, 6, 3).is_err());
    assert!(map.span(a, 0, 11).is_err());
    assert!(map.span(SourceFileId(99), 0, 0).is_err());
    assert_eq!(map.snippet(map.span(a, 10, 10).unwrap()).unwrap(), "");
}

#[test]
fn parser_ranges_cover_real_braces_keywords_and_paths() {
    let source = "#fn main : () {\r\n #let x = package::a::b;\r\n #if true { #loop { #break; }; } #else { #continue x; };\r\n ()\r\n}";
    let (tokens, syntax) = parse_source(source).unwrap();
    let mut map = SourceMap::default();
    let file = map.register("test/src/main.fe".into(), SourceText::new(source));
    for token in tokens {
        map.parser_span(file, token.span()).unwrap();
    }
    let Item::Function(f) = &syntax.unwrap().items[0] else {
        panic!()
    };
    let snippet = |span| map.snippet(map.parser_span(file, span).unwrap()).unwrap();
    assert_eq!(
        snippet(f.body.span.unwrap()),
        &source[source.find('{').unwrap()..]
    );
    assert_eq!(f.body.statement_spans.len(), f.body.statements.len());
    assert_eq!(
        snippet(f.body.statement_spans[0].unwrap()),
        "#let x = package::a::b;"
    );
    let Statement::Let(binding) = &f.body.statements[0] else {
        panic!()
    };
    assert_eq!(
        snippet(binding.value.source_span().unwrap()),
        "package::a::b"
    );
    let Statement::If(branch) = &f.body.statements[1] else {
        panic!()
    };
    assert!(snippet(branch.span.unwrap()).starts_with("#if true"));
    let Statement::Loop(l) = &branch.then_block.statements[0] else {
        panic!()
    };
    assert_eq!(snippet(l.span.unwrap()), "#loop { #break; }");
    assert_eq!(snippet(l.body.statement_spans[0].unwrap()), "#break;");
    let Term::Unit = f.body.tail.as_deref().unwrap() else {
        panic!()
    };
}

#[test]
fn parsed_file_keeps_snapshot_after_source_is_replaced() {
    use std::fs;
    let path = std::env::temp_dir().join(format!("felis-source-snapshot-{}", std::process::id()));
    fs::create_dir_all(path.join("src")).unwrap();
    fs::write(
        path.join("neco-package.json"),
        "{\"name\":\"snapshot\",\"felis-bin-entrypoints\":[\"src/main.fe\"]}",
    )
    .unwrap();
    fs::write(path.join("src/main.fe"), "#fn main : () { () }").unwrap();
    let neco_rs_parser::ParsedRoot::Package(package) = neco_rs_parser::parse_root(&path).unwrap()
    else {
        panic!()
    };
    fs::write(path.join("src/main.fe"), "changed").unwrap();
    fs::remove_dir_all(path).unwrap();
    assert_eq!(
        package.source_files[0].source.as_ref().unwrap().text(),
        "#fn main : () { () }"
    );
}

#[test]
fn source_replacement_and_append_are_atomic_and_update_the_snapshot() {
    let path = std::path::PathBuf::from("synthetic.fe");
    let (tokens, syntax) = parse_source("#fn first : () { () }").unwrap();
    let mut file = neco_rs_parser::ParsedSourceFile {
        path,
        role: neco_rs_parser::SourceFileRole::BinaryEntrypoint,
        tokens,
        syntax: syntax.unwrap(),
        source: None,
    };
    assert!(file.append_source("#fn next : () { () }").is_err());
    file.replace_source("#fn first : () { () }").unwrap();
    let before = file.clone();
    assert!(file.replace_source("#fn malformed :").is_err());
    assert_eq!(file, before);
    file.append_source("#fn next : () { () }").unwrap();
    assert_eq!(file.syntax.items.len(), 2);
    assert_eq!(
        before.source.as_ref().unwrap().text(),
        "#fn first : () { () }"
    );
    assert!(file.source.as_ref().unwrap().text().contains("\n#fn next"));
    let Item::Function(next) = &file.syntax.items[1] else {
        panic!()
    };
    assert_eq!(next.body.span.unwrap().start.r, 1);
}
