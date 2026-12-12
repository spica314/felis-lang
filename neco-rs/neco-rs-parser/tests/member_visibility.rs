use neco_rs_parser::{Item, parse_source};
#[test]
fn member_visibility_is_explicit_and_independent_of_type() {
    let (_, source) = parse_source("#pub #type A : Type[0] { hidden : A, #pub open : A, } #pub #struct B : Type[0] { hidden : i32, #pub open : i32, }").unwrap();
    let items = source.unwrap().items;
    let Item::Type(a) = &items[0] else { panic!() };
    assert!(a.constructors[0].token_keyword_pub.is_none());
    assert!(a.constructors[1].token_keyword_pub.is_some());
    let Item::Struct(b) = &items[1] else { panic!() };
    assert!(b.fields[0].token_keyword_pub.is_none());
    assert!(b.fields[1].token_keyword_pub.is_some());
}
#[test]
fn incomplete_public_members_are_rejected() {
    for source in [
        "#type A : Type[0] { #pub }",
        "#struct A : Type[0] { #pub }",
        "#type A : Type[0] { #pub x, }",
    ] {
        assert!(parse_source(source).is_err(), "{source}");
    }
}
