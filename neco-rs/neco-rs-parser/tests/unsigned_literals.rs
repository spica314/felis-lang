use neco_rs_parser::{Item, Term, Token, parse_source};

#[test]
fn unsigned_literal_spelling_is_preserved_without_signed_parsing() {
    for (digits, suffix) in [
        ("0", "u32"),
        ("4294967295", "u32"),
        ("18446744073709551615", "u64"),
        ("0xFFFFFFFFFFFFFFFF", "u64"),
        ("-1", "u64"),
        ("18446744073709551616", "u64"),
    ] {
        let (tokens, source) =
            parse_source(&format!("#fn f : {suffix} {{ {digits}{suffix} }}")).unwrap();
        assert!(
            tokens
                .iter()
                .any(|t| matches!(t,Token::IntegerLiteral(t) if t.lexeme==digits))
        );
        let source = source.unwrap();
        let Item::Function(f) = &source.items[0] else {
            panic!()
        };
        let Some(Term::Application { callee, arguments }) = f.body.tail.as_deref() else {
            panic!()
        };
        assert!(matches!(callee.as_ref(),Term::IntegerLiteral(s) if s==digits));
        assert!(matches!(arguments.as_slice(),[Term::Path(p)] if p.segments[0].lexeme==suffix));
    }
    // Existing syntax has decimal and hexadecimal digits, without separators
    // or binary/octal prefixes; range diagnostics belong to checked lowering.
    for body in ["1_000u32", "0b10u64", "0o10u32"] {
        if let Ok((_, Some(source))) = parse_source(&format!("#fn f : u32 {{ {body} }}")) {
            let Item::Function(f) = &source.items[0] else {
                panic!()
            };
            assert!(!matches!(f.body.tail.as_deref(), Some(Term::IntegerLiteral(s)) if s == body));
        }
    }
}
