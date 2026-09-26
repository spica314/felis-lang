use neco_rs_parser::{Item, Statement, Term, parse_source};

#[test]
fn parses_loop_parameters_and_value_control() {
    let (_, source) = parse_source(
        r#"
        #fn sum : (n : i32) -> i32 {
            #loop (i : i32 = 0i32) (sum : i32 = 0i32) {
                #if i32_eq i n { #break sum; };
                #continue (i32_add i 1i32) (i32_add sum i);
            }
        }
    "#,
    )
    .unwrap();
    let source = source.unwrap();
    let Item::Function(function) = &source.items[0] else {
        panic!("function")
    };
    let Some(Term::Loop(loop_expr)) = function.body.tail.as_deref() else {
        panic!("loop tail")
    };
    assert_eq!(loop_expr.parameters.len(), 2);
    assert_eq!(loop_expr.parameters[0].binder.name, "i");
    assert_eq!(loop_expr.parameters[1].binder.name, "sum");
    let Statement::If(branch) = &loop_expr.body.statements[0] else {
        panic!("if")
    };
    assert!(matches!(
        branch.then_block.statements[0],
        Statement::Break(Some(_))
    ));
    let Statement::Continue(arguments) = &loop_expr.body.statements[1] else {
        panic!("continue")
    };
    assert_eq!(arguments.len(), 2);
    assert!(arguments.iter().all(|term| matches!(term, Term::Group(_))));
}

#[test]
fn parses_loop_rhs_and_legacy_statement() {
    let (_, source) = parse_source(
        r#"
        #fn f : () {
            #loop { #continue; #break; };
            #let x : i32 = #loop { #break i32_add 1i32 2i32; };
            ()
        }
    "#,
    )
    .unwrap();
    let source = source.unwrap();
    let Item::Function(function) = &source.items[0] else {
        panic!("function")
    };
    let Statement::Loop(legacy) = &function.body.statements[0] else {
        panic!("legacy loop")
    };
    assert!(legacy.parameters.is_empty());
    assert!(matches!(legacy.body.statements[0], Statement::Continue(ref args) if args.is_empty()));
    assert!(matches!(legacy.body.statements[1], Statement::Break(None)));
    let Statement::Let(binding) = &function.body.statements[1] else {
        panic!("binding")
    };
    let Term::Loop(loop_expr) = binding.value.as_ref() else {
        panic!("loop rhs")
    };
    assert!(
        matches!(&loop_expr.body.statements[0], Statement::Break(Some(value)) if matches!(value.as_ref(), Term::Application { .. }))
    );
}

#[test]
fn rejects_malformed_loop_headers_and_controls() {
    for body in [
        "#loop (i = 0i32) { #break; };",
        "#loop (i : i32) { #break; };",
        "#loop (i : i32 = 0i32, j : i32 = 1i32) { #break; };",
        "#loop (i : i32 = 0i32 { #break; };",
        "#loop { #continue (i32_add 1i32 2i32) };",
        "#loop { #break 1i32 };",
    ] {
        let source = format!("#fn f : () {{ {body} () }}");
        assert!(parse_source(&source).is_err(), "must reject {body}");
    }
}
