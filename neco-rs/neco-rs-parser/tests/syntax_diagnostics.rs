use neco_rs_parser::{Error, parse_root, parse_source};

#[test]
fn expected_token_spans_survive_outer_fallbacks_and_eof() {
    for (source, selected) in [
        ("#fn main () { () }", "("),
        ("#fn main : () { #let x = (1i32; () }", ";"),
        ("#fn main : () { ()\r\n// 猫\r\n\t", ""),
        ("#mod ;", ";"),
    ] {
        let Error::Error1(error) = parse_source(source).unwrap_err() else {
            panic!()
        };
        assert!(!error.span_is_fallback);
        assert!(
            error.source.is_none(),
            "standalone parser retains its legacy error contract"
        );
        let text = neco_rs_parser::source_map::SourceText::new(source);
        let span = error.span.unwrap();
        let start = text.byte_offset(span.start).unwrap();
        let end = text.byte_offset(span.end).unwrap();
        assert_eq!(&source[start..end], selected);
        if selected.is_empty() {
            assert_eq!(start, source.len());
        }
    }
}

#[test]
fn failed_replacement_retains_new_error_snapshot_and_old_parsed_file() {
    let source = "#fn main : () { () }";
    let (tokens, syntax) = parse_source(source).unwrap();
    let mut file = neco_rs_parser::ParsedSourceFile {
        source: Some(neco_rs_parser::source_map::SourceText::new(source)),
        path: "test.fe".into(),
        role: neco_rs_parser::SourceFileRole::BinaryEntrypoint,
        tokens,
        syntax: syntax.unwrap(),
    };
    let before = file.clone();
    let failed = "// 猫\r\n#fn main () { () }";
    let Error::Error1(error) = file.replace_source(failed).unwrap_err() else {
        panic!()
    };
    assert_eq!(file, before);
    assert_eq!(error.source.as_ref().unwrap().text(), failed);
    assert_eq!(error.path.unwrap(), std::path::PathBuf::from("test.fe"));
    assert!(!error.span_is_fallback);
}

#[test]
fn manifest_failures_do_not_claim_a_source_snapshot() {
    // No filesystem fixture needed: a non-manifest path fails before source IO.
    let error = parse_root("not-a-manifest.fe").unwrap_err();
    let Error::Error1(error) = error else {
        panic!()
    };
    assert!(error.source.is_none());
    assert!(error.span.is_none());
}

#[test]
fn consumed_invalid_constraint_does_not_blame_the_following_brace() {
    let Error::Error1(error) =
        parse_source("#fn f : (t : Type[0]) #requires T t -> t { () }").unwrap_err()
    else {
        panic!()
    };
    assert_eq!(
        error.message,
        "expected constraint after the complete function type; a value type target"
    );
    assert!(error.span_is_fallback);
}

#[test]
fn model_action_arrow_and_member_errors_select_the_offending_token() {
    for (source, selected, message) in [
        (
            "#fn invalid : (s : S) -?> S { s }",
            "-?>",
            "allowed only as the final arrow",
        ),
        (
            "#model M : S { #action step : (s : S) -?> (i : I) -> S { s } }",
            "->",
            "must be the final arrow",
        ),
        (
            "#model M : S { #action step : (s : S) -> S { s } }",
            "{",
            "as the final arrow",
        ),
        (
            "#model M : S { #init item : S { value } #terminal item : (s : S) -> bool { true } }",
            "item",
            "duplicate model member",
        ),
        (
            "#fn invalid : () { #model M : S {} () }",
            "#model",
            "must be declared at module scope",
        ),
    ] {
        let Error::Error1(error) = parse_source(source).unwrap_err() else {
            panic!()
        };
        assert!(!error.span_is_fallback);
        assert!(error.message.contains(message), "{error}");
        let span = error.span.unwrap();
        assert_eq!(&source[span.start.c..span.end.c], selected);
        if selected == "item" {
            assert_eq!(span.start.c, source.rfind("item").unwrap());
        }
    }
}

#[test]
fn model_syntax_retains_order_guard_and_partial_arrow() {
    use neco_rs_parser::{Item, ModelMemberKind};
    let source = "
        #model M : S {
            #init initial : S { value }
            #action take : (s : S) -> (i : I) -?> S #when (enabled s i) { update s i }
            #invariant safe : (s : S) -> bool { safe_state s }
            #terminal stop : (s : S) -> bool { done s }
        }";
    let (_, parsed) = parse_source(source).unwrap();
    let parsed = parsed.unwrap();
    let [Item::Model(model)] = parsed.items.as_slice() else {
        panic!()
    };
    let [initial, action, invariant, terminal] = model.members.as_slice() else {
        panic!()
    };
    assert_eq!(model.name.lexeme, "M");
    assert!(matches!(initial.kind, ModelMemberKind::Init));
    let ModelMemberKind::Action {
        partial_arrow,
        guard: Some(_),
    } = &action.kind
    else {
        panic!()
    };
    let line = source.lines().nth(partial_arrow.start.r).unwrap();
    assert_eq!(&line[partial_arrow.start.c..partial_arrow.end.c], "-?>");
    assert!(matches!(invariant.kind, ModelMemberKind::Invariant));
    assert!(matches!(terminal.kind, ModelMemberKind::Terminal));
}
