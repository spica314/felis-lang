use neco_rs_parser::{BindingPattern, Item, Statement, Term, parse_source};

#[test]
fn tuple_values_parse_shapes_and_applications() {
    for (text, kind) in [
        ("()", 0),
        ("(i32)", 1),
        ("(i32,)", 2),
        ("(i32, bool)", 2),
        ("(i32, bool,)", 2),
        ("((i32,), ())", 2),
    ] {
        let (_, source) = parse_source(&format!("#fn f : {text} {{ {text} }}")).unwrap();
        let source = source.unwrap();
        let Item::Function(f) = &source.items[0] else {
            panic!()
        };
        for term in [&f.ty, f.body.tail.as_deref().unwrap()] {
            assert!(
                match kind {
                    0 => matches!(term, Term::Unit),
                    1 => matches!(term, Term::Group(_)),
                    _ => matches!(term, Term::Tuple(_)),
                },
                "{text}"
            );
        }
    }
    let (_, source) = parse_source("#fn f : (n : i32) -> (i32, i32) { #let ((x), (_, y)) : (i32, ((), i32)) = (i32_add n 1i32, ((), 2i32)); #loop (s : (i32, i32) = (x, y)) { #continue (y, x); } }").unwrap();
    let source = source.unwrap();
    let Item::Function(f) = &source.items[0] else {
        panic!()
    };
    let Statement::Let(binding) = &f.body.statements[0] else {
        panic!()
    };
    assert!(matches!(&binding.binder, BindingPattern::Tuple(parts) if parts.len() == 2));
    assert!(
        matches!(binding.value.as_ref(), Term::Tuple(parts) if matches!(parts[0], Term::Application { .. }))
    );
    let Some(Term::Loop(expr)) = f.body.tail.as_deref() else {
        panic!()
    };
    assert!(
        matches!(&expr.body.statements[0], Statement::Continue(args) if args.len() == 1 && matches!(args[0], Term::Tuple(_)))
    );
}

#[test]
fn tuple_values_reject_invalid_syntax_and_unsupported_patterns() {
    for body in [
        "#let () : () = (); ()",
        "(1i32,,)",
        "(,)",
        "#loop ((x,y) : (i32,i32) = (1i32,2i32)) {}",
    ] {
        assert!(
            parse_source(&format!("#fn f : () {{ {body} }}")).is_err(),
            "{body}"
        );
    }
    assert!(parse_source("#fn f : ((x, y) : (i32, i32)) -> () { () }").is_err());
}

#[test]
fn inferred_tuple_and_named_struct_bindings() {
    for body in [
        "#let (owner, result) = expression;",
        "#let S { left = a, right = (b, c) } = expression;",
    ] {
        let (_, source) = parse_source(&format!("#fn f : () {{ {body} () }}")).unwrap();
        let source = source.unwrap();
        let Item::Function(f) = &source.items[0] else {
            panic!()
        };
        let Statement::Let(b) = &f.body.statements[0] else {
            panic!()
        };
        assert!(b.inferred);
    }
}
