use neco_rs_parser::{Item, parse_source};
#[test]
fn closed_alias_keeps_name_position_and_target() {
    let (_, source) = parse_source("\n#pub #type_alias Pair = (i32, i32);").unwrap();
    let Item::TypeAlias(alias) = &source.unwrap().items[0] else {
        panic!()
    };
    assert_eq!(alias.name.lexeme, "Pair");
    assert_eq!(alias.name.span.start.r, 1);
    assert!(alias.token_keyword_pub.is_some());
    assert!(matches!(alias.target, neco_rs_parser::Term::Tuple(_)));
}
#[test]
fn malformed_or_generic_aliases_are_rejected() {
    for text in [
        "#type_alias A;",
        "#type_alias A = ;",
        "#type_alias A = i32",
        "#type_alias A[t] = t;",
        "#type_alias A (t:Type[0]) = t;",
    ] {
        assert!(parse_source(text).is_err(), "{text}");
    }
}
