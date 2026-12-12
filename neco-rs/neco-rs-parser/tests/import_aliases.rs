use neco_rs_parser::{Item, parse_source};
#[test]
fn import_aliases_keep_both_source_and_alias_tokens() {
    let (_, syntax) = parse_source("#pub #use package::module::source #as local;").unwrap();
    let syntax = syntax.unwrap();
    let Item::Use(d) = &syntax.items[0] else {
        panic!("not a use")
    };
    assert!(d.token_keyword_pub.is_some());
    assert_eq!(d.path.segments.last().unwrap().lexeme, "source");
    assert_eq!(d.local_name(), "local");
    assert_ne!(
        d.path.segments.last().unwrap().span,
        d.alias.as_ref().unwrap().span
    );
    assert!(!d.is_self_export());
}
#[test]
fn malformed_alias_clauses_fail() {
    for source in [
        "#use a #as;",
        "#use a #as b #as c;",
        "#use a #as b::c;",
        "#use a #as *;",
        "#use a #as #pub;",
    ] {
        assert!(parse_source(source).is_err(), "{source}");
    }
}
