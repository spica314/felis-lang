use neco_rs_parser::{Item, parse_source};
#[test]
fn per_artifact_ptx_target() {
    for (suffix, target, block_x) in [
        ("", None, None),
        (" #with sm_52", Some("sm_52"), None),
        (" #with sm_80", Some("sm_80"), None),
        (" #with sm_80 #block_x 128", Some("sm_80"), Some(128)),
    ] {
        let (_, source) = parse_source(&format!("#compile_ptx kernel #to blob{suffix};")).unwrap();
        let Item::CompilePtx(declaration) = &source.unwrap().items[0] else {
            panic!("directive")
        };
        assert_eq!(declaration.target.as_deref(), target);
        assert_eq!(declaration.block_x, block_x);
    }
    for suffix in [
        " #with",
        " #with sm_70",
        " #with sm_90",
        " #with sm_80 #with sm_52",
        " #with sm_80 #block_x",
        " #with sm_80 #block_x 128i32",
        " #with sm_80 #block_x 2147483648",
        " #with sm_80 #block_x 32 #block_x 128",
    ] {
        assert!(parse_source(&format!("#compile_ptx kernel #to blob{suffix};")).is_err());
    }
}
