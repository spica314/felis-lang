use neco_rs_parser::{Item, Term, parse_source};

#[test]
fn match_guard_preserves_full_call_and_optional_guard() {
    let (_, source) = parse_source("#fn f : (t : Token) -> i32 { #match t { Token::int n #if same n => n, Token::int n #if i32_eq n 0i32 => n, _ => 0i32, } }").unwrap();
    let source = source.unwrap();
    let Item::Function(function) = &source.items[0] else {
        panic!("function")
    };
    let Some(Term::Match(m)) = function.body.tail.as_deref() else {
        panic!("match")
    };
    for arm in &m.arms[..2] {
        assert!(matches!(
            arm.guard.as_deref(),
            Some(Term::Application { .. })
        ));
    }
    assert!(m.arms[2].guard.is_none());
}

#[test]
fn match_guard_requires_expression_and_arrow() {
    for arm in ["_ #if => 0i32,", "_ #if true 0i32,", "_ #if true => ,"] {
        assert!(
            parse_source(&format!("#fn f : i32 {{ #match 0i32 {{ {arm} }} }}")).is_err(),
            "{arm}"
        );
    }
}
