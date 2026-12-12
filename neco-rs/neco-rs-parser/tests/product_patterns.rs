use neco_rs_parser::{Item, Pattern, Term, parse_source};
#[test]
fn product_pattern_groups_keep_constructor_boundaries() {
    let (_,source) = parse_source("#fn f : i32 { #match value { Outer::pair (Inner::some x) (Inner::some y) => x, (a, S { field = (Inner::some z) }) => z, () => 0i32, } }").unwrap();
    let source = source.unwrap();
    let Item::Function(f) = &source.items[0] else {
        panic!()
    };
    let Some(Term::Match(m)) = f.body.tail.as_deref() else {
        panic!()
    };
    let Pattern::Constructor { subpatterns, .. } = &m.arms[0].pattern else {
        panic!()
    };
    assert_eq!(subpatterns.len(), 2);
    assert!(
        matches!(&m.arms[1].pattern,Pattern::Tuple(fields) if matches!(&fields[1],Pattern::Struct { .. }))
    );
    assert!(matches!(&m.arms[2].pattern,Pattern::Tuple(fields) if fields.is_empty()));
}
