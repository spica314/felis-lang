use super::*;

#[test]
fn model_members_are_checked_even_when_unused_or_disabled() {
    let main = "#entrypoint main; #fn main : () { () }";
    for (declarations, message, token) in [
        (
            "#model Counter : i32 { #init initial : bool { false } }",
            "initial state type must match the model state type",
            "bool",
        ),
        (
            "#model Counter : i32 { #action step : (s : bool) -?> i32 { 1i32 } }",
            "parameter type must match the model state type",
            "bool",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> bool { false } }",
            "action result type must match the model state type",
            "bool",
        ),
        (
            "#model Counter : i32 { #invariant positive : (s : i32) -> i32 { s } }",
            "predicate result type must be bool",
            "i32",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> i32 #when (1i32) { s } }",
            "type mismatch",
            "1",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> i32 #when (()) { s } }",
            "type mismatch",
            "(())",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> i32 #when (false) { () } }",
            "type mismatch",
            "{ () }",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> i32 #when (false) { } }",
            "body must end with a value expression",
            "{ }",
        ),
        (
            "#model Counter : i32 { #action step : (s : i32) -?> i32 #when (false) { true } }",
            "type mismatch",
            "true",
        ),
        (
            "#fn effect : (n : i32) -> bool #with IO { true } #model Counter : i32 { #action step : (s : i32) -?> i32 #when (effect s) { s } }",
            "IO argument/call in a value function",
            "effect",
        ),
        (
            "#model Counter : ArrayVL i32 {}",
            "model state must be a Copy value type",
            "ArrayVL",
        ),
        (
            "#model Counter : i32 {} #model Counter : i32 {}",
            "duplicate model declaration",
            "Counter",
        ),
    ] {
        let p = Package::new(&format!("{declarations}\n{main}"));
        let d = p.error();
        assert!(d.message.contains(message), "{declarations}: {d}");
        assert_eq!(primary_text(&d), token, "{declarations}: {d}");
    }
}

#[test]
fn model_calls_compile_without_an_option_dependency() {
    let source = "
        #bind_builtin \"i32\" #as count;
        #type_alias Count = count;
        #model Counter : Count {
            #init start : count { 0i32 }
            #action stay : (state : count) -?> Count { state }
            #terminal done : (state : Count) -> bool { true }
        }
        #entrypoint main;
        #fn main : () {
            #let (enabled, state) = Counter::stay Counter::start;
            #let _ = Counter::done state;
            ()
        }";
    Package::new(source).accepts(source);
}

#[test]
fn a_local_model_qualifier_resolves_in_its_own_module() {
    let source = "
        #mod other;
        #model Counter : i32 {
            #init start : i32 { 0i32 }
            #action stay : (state : i32) -?> i32 { state }
        }
        #entrypoint main;
        #fn main : () {
            #let _ = Counter::stay Counter::start;
            ()
        }";
    let package = Package::new(source);
    fs::write(package.0.join("src/other.fe"), "#fn Counter : () { () }").unwrap();
    package.accepts(source);
}
