use neco_rs_parser::{Item, parse_source};

#[test]
fn trait_signatures_keep_visibility_and_namespaces() {
    let (_, syntax) = parse_source("#pub #trait Duplicate : (t : Type[0]) -> Type[0] { duplicate : t -> (t, t), } #trait Other : (u : Type[0]) -> Type[0] { duplicate : (x : u) -> u, } #use Duplicate;").unwrap();
    let syntax = syntax.unwrap();
    let Item::Trait(first) = &syntax.items[0] else {
        panic!("expected trait")
    };
    assert!(first.token_keyword_pub.is_some());
    assert_eq!(first.name.name, "Duplicate");
    assert_eq!(first.methods[0].token_ident.lexeme, "duplicate");
    let Item::Trait(second) = &syntax.items[1] else {
        panic!("expected trait")
    };
    assert!(second.token_keyword_pub.is_none());
    assert_eq!(syntax.items.len(), 3);
}

#[test]
fn trait_bodies_and_malformed_constraints_are_rejected() {
    for source in [
        "#trait T : (t : Type[0]) -> Type[0] { copy : t -> t { t }, }",
        "#trait T : (t : Type[0]) -> Type[0] { #fn copy : (x : t) -> t { x } }",
        "#trait T : (t : Type[0]) -> Type[0] { copy : t -> t }",
        "#trait T : (t : Type[0]) -> Type[0] { copy : , }",
        "#fn f : (t : Type[0]) #requires T t -> t { () }",
    ] {
        assert!(parse_source(source).is_err(), "accepted {source}");
    }
}

#[test]
fn implementations_and_suffix_constraints_parse() {
    let (_,s)=parse_source("#impl T i32 { #fn copy : (x : i32) -> i32 { x } } #fn f : (t : Type[0]) -> (x : t) -> t #requires T t #requires Other t #with IO { x }").unwrap();
    let s = s.unwrap();
    assert!(matches!(&s.items[0],Item::Implementation(d) if d.methods.len()==1));
    assert!(
        matches!(&s.items[1],Item::Function(f) if f.requirements.len()==2 && f.effect.as_ref().unwrap().lexeme=="IO")
    );
}

#[test]
fn generic_impl_binders_and_multiple_premises_parse() {
    let (_, syntax) = parse_source("#impl (t:Type[0]) (u:Type[0]) : PairTrait (Pair t u) #requires First t #requires Second u { #fn use_pair:(x:Pair t u)->(){()} }").unwrap();
    let Item::Implementation(d) = &syntax.unwrap().items[0] else {
        panic!("implementation")
    };
    assert_eq!(d.parameters.len(), 2);
    assert_eq!(d.requirements.len(), 2);
}

#[test]
fn malformed_generic_impl_headers_are_rejected() {
    for source in [
        "#impl (t:Type[0]) T (Box t) {}",
        "#impl (t) : T (Box t) {}",
        "#impl (t:Type[0] : T (Box t) {}",
        "#impl (t:Type[0]) : T (Box t) #requires {}",
    ] {
        assert!(parse_source(source).is_err(), "{source}");
    }
}
