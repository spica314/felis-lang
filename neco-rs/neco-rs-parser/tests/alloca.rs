use neco_rs_parser::parse_source;

#[test]
fn removed_reference_types_and_bindings_are_rejected() {
    for source in [
        "#fn f : (value : & i32) -> i32 { 0i32 }",
        "#fn f : (value : &^ i32) -> i32 { 0i32 }",
        "#fn f : () { #let value : & i32 = 0i32; () }",
        "#fn f : () { #let value : &^ i32 = 0i32; () }",
        "#fn f : () { #letref value : &^ i32 #borrow 0i32; () }",
        "#fn f : () { #letref #excl value : &^ i32 #borrow 0i32; () }",
        "#fn f : () { #let value : &^ i32 = #alloca 0i32; () }",
        "#fn f : () { #alloca 0i32; () }",
        "#fn f : () { #excl; () }",
        "#fn f : () { #borrow; () }",
    ] {
        let error = parse_source(source).expect_err("removed source reference syntax must fail");
        assert!(
            error.to_string().contains("removed"),
            "unexpected diagnostic for {source}: {error}"
        );
    }
}
