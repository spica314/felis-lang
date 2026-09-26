use neco_rs_parser::{Item, Statement, Term, parse_source};

#[test]
fn if_expression_positions_and_statement_compatibility() {
    let (_, source) = parse_source(
        r#"
    #fn f : (c : bool) -> i32 {
        #if c {};
        #if c {} #else #if c {} #else {};
        #let x : i32 = #if c { 1i32 } #else { 2i32 };
        #let y : i32 = add x (#if c { 3i32 } #else { 4i32 });
        #if c { #if c { x } #else { y } } #else #if c { y } #else { x }
    }
    "#,
    )
    .unwrap();
    let source = source.unwrap();
    let Item::Function(f) = &source.items[0] else {
        panic!("function")
    };
    assert!(matches!(f.body.statements[0], Statement::If(_)));
    assert!(matches!(f.body.statements[1], Statement::If(_)));
    let Statement::Let(binding) = &f.body.statements[2] else {
        panic!("binding")
    };
    assert!(matches!(*binding.value, Term::If(_)));
    assert!(matches!(f.body.tail.as_deref(), Some(Term::If(_))));
}

#[test]
fn if_expression_requires_final_else_including_unit() {
    for body in [
        "#let x : i32 = #if true { 1i32 }; ()",
        "#let x : () = #if true {}; ()",
        "#if true { () }",
        "#if true { () } #else #if false { () }",
        "#let x : i32 = #if true { 1i32 } #else #if false { 2i32 }; ()",
        "#let x : i32 = #if true { 1i32 }; #else { 2i32 }; ()",
    ] {
        assert!(
            parse_source(&format!("#fn f : () {{ {body} }}")).is_err(),
            "{body}"
        );
    }
}
