use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_match_guards_choose_in_order() {
    for value in [0, 1, 2] {
        let source = format!(
            "#type Token : Type[0] {{ int : i32 -> Token, end : Token, }}
            #fn same : (n : i32) -> bool {{ i32_eq n 1i32 }}
            #entrypoint run; #fn run : () #with IO {{
                #let t = Token::int {value}i32;
                #let n = #match t {{
                    Token::int n #if i32_eq n 0i32 => 10i32,
                    Token::int n #if same n => 11i32,
                    Token::int n => i32_add n 10i32,
                    Token::end => 99i32,
                }};
                #let _ : () <- IO::sys_exit n; ()
            }}"
        );
        let generated = execute(&source, value + 10);
        let module = &generated.module;
        let calls = module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .flat_map(|b| &b.instructions)
            .filter(|i| match i.operation {
                c::Operation::Call { function, .. } => matches!(
                    module.types[module.functions[function.0].signature.result.0],
                    c::Type::Bool
                ),
                _ => false,
            })
            .count();
        assert_eq!(calls, 1, "guard helper must have one evaluation site");
    }
}

#[test]
fn source_match_guards_reject_invalid_source_even_when_unselected() {
    let prelude = "#type Token : Type[0] { int : i32 -> Token, owned : Rc i32 -> Token, }";
    for (name, body, message) in [
        (
            "non-bool",
            "#match (Token::int 0i32) { Token::int n #if 1i32 => n, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "expected bool, got i32",
        ),
        (
            "linear-payload",
            "#match (Token::int 0i32) { Token::owned r #if { #let (r,n) = rc_read i32 r; rc_release i32 r; i32_eq n 0i32 } => { rc_release i32 r; 1i32 }, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "moved",
        ),
        (
            "guard-only",
            "#match (Token::int 0i32) { Token::int n #if true => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "nonexhaustive",
        ),
        (
            "hidden",
            "#match (Token::int 0i32) { Token::int n => n, Token::int n #if true => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "unreachable",
        ),
        (
            "outer-owner",
            "#let r = rc_new i32 1i32; #let x = #match (Token::int 0i32) { Token::int n #if { #let (r,v) = rc_read i32 r; rc_release i32 r; i32_eq v n } => n, Token::int n => n, Token::owned q => { rc_release i32 q; 0i32 }, }; rc_release i32 r; x",
            "moved",
        ),
        (
            "io",
            "#match (Token::int 0i32) { Token::int n #if { #let _ : () <- IO::sys_exit 1i32; true } => n, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "IO",
        ),
        (
            "escape",
            "#loop { #let x = #match (Token::int 0i32) { Token::int n #if { #break 0i32; true } => n, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }; #break x; }",
            "control flow",
        ),
        (
            "never",
            "#match (Token::int 0i32) { Token::int n #if { #let x = #loop { () }; true } => n, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "Never",
        ),
        (
            "invalid-body",
            "#match (Token::int 0i32) { Token::int n #if false => true, Token::int n => n, Token::owned r => { rc_release i32 r; 0i32 }, }",
            "expected bool, got i32",
        ),
    ] {
        let source = format!(
            "{prelude} #fn unused : (u : ()) -> i32 {{ {body} }} #entrypoint run; #fn run : () {{ () }}"
        );
        let error = lower(&source)
            .err()
            .unwrap_or_else(|| panic!("accepted {name}"))
            .to_string();
        assert!(error.contains(message), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_match_guards_keep_patterns_owners_and_loop_edges() {
    for (name, definitions, body) in [
        (
            "binding",
            "",
            "#match 37i32 { n #if i32_eq n 37i32 => n, _ => 1i32, }",
        ),
        (
            "wildcard",
            "",
            "#match 0i32 { _ #if false => 1i32, _ #if true => 37i32, _ => 2i32, }",
        ),
        (
            "nested",
            "#type Inner : Type[0] { box : i32 -> Inner, } #type Outer : Type[0] { outer : Inner -> Outer, }",
            "#match (Outer::outer (Inner::box 37i32)) { Outer::outer Inner::box n #if i32_eq n 0i32 => 1i32, Outer::outer Inner::box n #if i32_eq n 37i32 => n, Outer::outer child => #match child { Inner::box n => n, }, }",
        ),
        (
            "loop",
            "#type Token : Type[0] { int : i32 -> Token, }",
            "#loop (i : i32 = 0i32) { #match (Token::int i) { Token::int n #if i32_lt n 3i32 => { #continue (i32_add n 1i32); }, Token::int n => { #break (i32_add n 34i32); }, } }",
        ),
        (
            "owner-result",
            "#type Token : Type[0] { int : i32 -> Token, }",
            "#let r = #match (Token::int 37i32) { Token::int n #if false => rc_new i32 1i32, Token::int n => rc_new i32 n, }; #let (r,n) = rc_read i32 r; rc_release i32 r; n",
        ),
        (
            "metadata-payload",
            "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Meta : Type[0] { kind : Type[0], value : i32, } #type Info : Type[0] { info : Meta -> Info, }",
            "#match (Info::info (Meta { kind = meta i32, value = 37i32 })) { Info::info p #if i32_eq p.value 0i32 => 1i32, Info::info p => p.value, }",
        ),
        (
            "recursive-helper",
            "#fn yes : (n : i32) -> bool { #match n { n #if i32_eq n 0i32 => true, n => yes (i32_sub n 1i32), } }",
            "#match 37i32 { n #if yes 2i32 => n, _ => 1i32, }",
        ),
    ] {
        let source = format!(
            "{definitions} #entrypoint run; #fn run : () #with IO {{ #let n = {{ {body} }}; #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}/{mode:?}: {e}"));
            let (status, stdout, stderr) =
                source_audit_run(&bytes, &format!("match-guard-{name}-{mode:?}")).unwrap();
            assert_eq!(status.code(), Some(37), "{name}/{mode:?}");
            assert!(stdout.is_empty() && stderr.is_empty());
        }
    }
}

#[test]
fn source_match_guards_reject_transitive_linear_captures_and_ptx() {
    let source = "#use source_ssa::seed; #fn seed : Rc i32 { rc_new i32 37i32 }
        #fn inspect : (u : ()) -> bool { #let (r,n) = rc_read i32 seed; rc_release i32 r; i32_eq n 37i32 }
        #fn helper : (u : ()) -> bool { inspect () }
        #entrypoint run; #fn run : () { #let n = #match 0i32 { n #if helper () => n, _ => 0i32, }; () }";
    let error = normal_package_bytes(&package(source))
        .map(|_| ())
        .expect_err("Linear capture must be rejected")
        .to_string();
    assert!(error.contains("Linear capture"), "{error}");
    let error = lower("#fn kernel : (n : i32) -> i32 #with PTX { #match n { n #if true => n, _ => 0i32, } } #entrypoint run; #fn run : () { () }").err().expect("PTX match rejected").to_string();
    assert!(error.contains("PTX") && error.contains("match"), "{error}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_product_patterns_execute() {
    let prelude = "#type Bit : Type[0] { zero : Bit, one : i32 -> Bit, } #struct Pair : Type[0] { left : Bit, right : i32, } #type Wrap : Type[0] { wrap : (Bit, Pair) -> Wrap, }";
    for (name, defs, body) in [
        (
            "tuple",
            "#fn pick : (v : (Bit, i32)) -> i32 { #match v { (Bit::zero, n) => n, (Bit::one n, _) => n, } }",
            "pick (Bit::one 37i32, 0i32)",
        ),
        (
            "struct",
            "#fn pick : (v : Pair) -> i32 { #match v { Pair { right = _, left = Bit::zero } => 0i32, Pair { left = (Bit::one n), right = _ } => n, } }",
            "pick (Pair { left = Bit::one 37i32, right = 0i32 })",
        ),
        (
            "nested",
            "#fn pick : (v : Wrap) -> i32 { #match v { Wrap::wrap (Bit::zero, Pair { left = b, right = n }) => n, Wrap::wrap ((Bit::one n), p) => n, } }",
            "pick (Wrap::wrap (Bit::one 37i32, Pair { left = Bit::zero, right = 0i32 }))",
        ),
        (
            "matrix",
            "#fn pick : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 0i32, (_, Bit::zero) => 37i32, (Bit::one _, Bit::one _) => 1i32, } }",
            "pick (Bit::one 4i32, Bit::zero)",
        ),
    ] {
        let source = format!("{prelude} {defs} #fn run : i32 {{ {body} }}");
        eprintln!("product case {name}");
        execute(&source, 37);
    }
}

#[test]
fn source_product_patterns_reject_invalid_unused_bodies() {
    let prelude = "#type Bit : Type[0] { zero : Bit, one : i32 -> Bit, } #struct Pair : Type[0] { left : Bit, right : i32, }";
    for (name, defs, expected) in [
        (
            "nested-gap",
            "#fn bad : (v : (Bit, i32)) -> i32 { #match v { (Bit::one n, _) => n, } }",
            "nonexhaustive",
        ),
        (
            "union-redundant",
            "#fn bad : (v : (Bit, Bit)) -> i32 { #match v { (Bit::zero, _) => 0i32, (Bit::one _, _) => 1i32, (_, Bit::zero) => 2i32, } }",
            "unreachable",
        ),
        (
            "duplicate",
            "#fn bad : (v : (i32, i32)) -> i32 { #match v { (n,n) => n, } }",
            "duplicate pattern binding",
        ),
        (
            "arity",
            "#fn bad : (v : (i32,i32)) -> i32 { #match v { (n,) => n, } }",
            "arity",
        ),
        (
            "field",
            "#fn bad : (v : Pair) -> i32 { #match v { Pair { left = _, right = _, extra = _ } => 0i32, } }",
            "every field",
        ),
        (
            "linear-wildcard",
            "#fn bad : (v : (Rc i32, i32)) -> i32 { #match v { (_,n) => n, } }",
            "discard",
        ),
        (
            "unselected-type",
            "#fn bad : (v : (Bit,i32)) -> i32 { #match v { (Bit::zero,n) => n, (Bit::one _,_) => true, } }",
            "expected i32",
        ),
    ] {
        let source = format!("{prelude} {defs} #fn run : i32 {{ 37i32 }}");
        let error = lower(&source)
            .err()
            .unwrap_or_else(|| panic!("accepted {name}"))
            .to_string();
        assert!(error.contains(expected), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_product_patterns_recursive_loop_and_never() {
    execute(
        "#type Tree : Type[0] { leaf : i32 -> Tree, node : (Tree,Tree) -> Tree, } #fn sum : (t : Tree) -> i32 { #match t { Tree::leaf n => n, Tree::node ((Tree::leaf n),rest) => i32_add n (sum rest), Tree::node (left,right) => i32_add (sum left) (sum right), } } #fn run : i32 { sum (Tree::node (Tree::leaf 10i32,Tree::node (Tree::leaf 20i32,Tree::leaf 7i32))) }",
        37,
    );
    execute(
        "#type Bit : Type[0] { zero : Bit, one : i32 -> Bit, } #entrypoint run; #fn run : () #with IO { #let b = Bit::one 37i32; #let n <- #loop (i : i32 = 0i32) { #match (b,i) { (Bit::zero,_) => { #let _ : () <- IO::sys_exit 99i32; 0i32 }, ((Bit::one n),_) => { #break n; }, }; }; #let _ : () <- IO::sys_exit n; () }",
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_product_patterns_keep_metadata_and_process_owners() {
    execute(
        "#type Bit : Type[0] { zero : Bit, one : i32 -> Bit, } #fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], tag : Bit, } #fn pick : (i : Info) -> i32 { #match i { Info { kind = _, tag = Bit::zero } => 0i32, Info { tag = (Bit::one n), kind = T } => n, } } #fn run : i32 { pick (Info { kind = meta i32, tag = Bit::one 37i32 }) }",
        37,
    );
    execute(
        "#fn seed : Rc i32 { rc_new i32 37i32 } #use source_ssa::seed; #fn run : i32 { #match (seed,()) { (r,()) => { #let (r,n) = rc_read i32 r; rc_release i32 r; n }, } }",
        37,
    );
    execute("#fn run : i32 { #match () { () => 37i32, } }", 37);
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_product_patterns_erased_field_owner_result() {
    execute(
        "#fn meta : (T : Type[0]) -> Type[0] { T } #struct Info : Type[0] { kind : Type[0], payload : Rc i32, } #fn take : (i : Info) -> Rc i32 { #match i { Info { kind = _, payload = r } => r, } } #fn run : i32 { #let r = take (Info { kind = meta i32, payload = rc_new i32 37i32 }); #let (r,n) = rc_read i32 r; rc_release i32 r; n }",
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_product_patterns_actual_owner_layouts() {
    for condition in ["true", "false"] {
        let source = format!(
            "#type Bit : Type[0] {{ zero : Bit, one : i32 -> Bit, }} #type Bundle : Type[0] {{ wrap : (Rc i32,Bit) -> Bundle, }} #fn seed : Rc i32 {{ rc_new i32 7i32 }} #use source_ssa::seed; #entrypoint run; #fn run : () #with IO {{ #let r = #if {condition} {{ seed }} #else {{ rc_new i32 7i32 }}; #let v = Bundle::wrap (r,Bit::one 30i32); #let n = #match v {{ Bundle::wrap (r,Bit::zero) => {{ rc_release i32 r; 0i32 }}, Bundle::wrap (r,(Bit::one n)) => {{ #let (r,x) = rc_read i32 r; rc_release i32 r; i32_add n x }}, }}; #let _ : () <- IO::sys_exit n; () }}"
        );
        execute(&source, 37);
    }
}

#[test]
fn source_metadata_snapshot_checked_identity_and_cpu_ranges() {
    let source = "#fn helper : (x : i32) -> i32 { x }\r\n#fn run : i32 { #let x = helper 37i32; #if i32_eq x 37i32 { x } #else { 0i32 } }";
    let mut package = package(source);
    package.source_files[0].source = Some(c::SourceText::new(source));
    let packages = [package.clone()];
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let source_module = declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("run")
        .unwrap();
    let m = &source_module.module;
    m.validate_source_metadata().unwrap();
    let verified = c::verify(m).unwrap();
    c::verify_owned(m).unwrap();
    assert!(
        verified
            .dump_with_origins()
            .unwrap()
            .contains("source_ssa/src/main.fe")
    );
    assert!(
        !verified
            .dump_with_origins()
            .unwrap()
            .contains("/tmp/source-ssa")
    );
    assert!(
        m.source_origins
            .iter()
            .any(|(s, o)| matches!(s, c::SourceSubject::Edge(..)) && o.span.is_some())
    );
    assert!(
        m.source_origins
            .iter()
            .any(|(s, o)| matches!(s, c::SourceSubject::Instruction(..)) && o.span.is_some())
    );
    let spans: Vec<_> = m.source_origins.values().filter_map(|o| o.span).collect();
    assert!(
        spans
            .iter()
            .any(|s| m.source_map.snippet(*s).unwrap() == "x")
    );
    let ordinary = source_module.package_elf(&package.manifest).unwrap();
    let (mapped, sidecar) = source_module
        .package_elf_with_source_map(&package.manifest)
        .unwrap();
    assert_eq!(ordinary, mapped);
    let (_, value) = neco_rs_json::parse(&sidecar).unwrap();
    assert!(matches!(value, neco_rs_json::JsonValue::Object(_)));
    assert!(sidecar.contains("\"version\":1"));
    assert!(sidecar.contains("\"kind\":\"terminator\""));
    assert!(sidecar.contains("startup shim"));
    assert!(!sidecar.contains("/tmp/source-ssa"));
    // Metadata off cannot affect the executable bytes or the legacy dump.
    let mut stripped = m.clone();
    stripped.source_map = Default::default();
    stripped.source_origins.clear();
    stripped.source_node_links.clear();
    stripped.source_node_counts.clear();
    stripped.source_type_argument_counts.clear();
    stripped.source_contexts.clear();
    let stripped = c::verify(&stripped).unwrap();
    assert_eq!(verified.dump(), stripped.dump());
    assert_eq!(
        ordinary,
        crate::codegen::common_ir::executable_with_data(
            &stripped,
            source_module.entry,
            &source_module.data
        )
        .unwrap()
        .to_bytes()
        .unwrap()
    );
    for mode in [
        neco_rs_parser::NativeLinkMode::KernelStart,
        neco_rs_parser::NativeLinkMode::LibcStart,
    ] {
        package.manifest.native_link_mode = mode;
        assert_eq!(
            source_module.package_elf(&package.manifest).unwrap(),
            source_module
                .package_elf_with_source_map(&package.manifest)
                .unwrap()
                .0
        );
    }
}

#[test]
fn source_provenance_ranges_include_checks_callbacks_and_parallel_copies() {
    let source = "#struct Cell : Type[0] { child : Rc i32, }
        #fn run : i32 {
            #let p = rc_new Cell (Cell { child = rc_new i32 37i32 });
            rc_release Cell p;
            #let a = arrayvl_new i32 1i32; #let a = array_set a 0i32 37i32;
            #let (a,n) = array_get a 0i32; array_free a;
            #loop (i : i32 = 0i32) (x : i32 = n) (y : i32 = 0i32) {
                #if i32_eq i 2i32 { #break x; };
                #continue (i32_add i 1i32) y x;
            }
        }";
    let mut package = package(source);
    package.source_files[0].source = Some(c::SourceText::new(source));
    let packages = [package];
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let source_module = declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("run")
        .unwrap();
    let m = &source_module.module;
    assert!(m.payload_callback_types.keys().any(|f| {
        m.source_origins[&c::SourceSubject::Function(*f)]
            .span
            .is_some_and(|s| m.source_map.snippet(s).unwrap() == "Cell")
    }));
    let verified = c::verify(m).unwrap();
    c::verify_owned(m).unwrap();
    let mut ranges = vec![];
    let image = crate::codegen::common_ir::image_with_ranges(
        &verified,
        source_module.entry,
        &source_module.data,
        crate::codegen::EntryAbi::KernelStart,
        Some(&mut ranges),
    )
    .unwrap();
    assert!(
        ranges
            .iter()
            .any(|r| matches!(r.subject, Some(c::SourceSubject::Edge(..)))
                && r.reason == Some("edge parallel copies")
                && r.length > 5)
    );
    assert!(ranges.iter().any(|r| {
        r.reason == Some("intrinsic checks and ABI expansion")
            && image.code[r.offset..r.offset + r.length]
                .windows(2)
                .any(|x| x == [0x0f, 0x0b])
    }));
    assert!(ranges.iter().any(|r| r.reason == Some("call ABI")
        && image.code[r.offset..r.offset + r.length].contains(&0xe8)));
    assert!(ranges.iter().any(|r| r.reason == Some("Rc drop ABI view")));
    let (ordinary, map) = source_module
        .package_elf_with_source_map(&packages[0].manifest)
        .unwrap();
    assert_eq!(
        ordinary,
        source_module.package_elf(&packages[0].manifest).unwrap()
    );
    assert!(map.contains("edge parallel copies"));
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_match_guards_copy_fields_of_linear_payloads() {
    let defs = " #struct Pair : Type[0] { number : i32, owner : Rc i32, } #type Wrap : Type[0] { wrap : (Pair, i32) -> Wrap, } #type W : Type[0] { w : (i32,i32) -> Rc i32 -> W, }";
    for (name, body) in [
        (
            "nested",
            "#let w = Wrap::wrap (Pair { number = 30i32, owner = rc_new i32 7i32 }, 0i32); #match w { Wrap::wrap (Pair { number = n, owner = r }, m) #if i32_eq n 0i32 => { rc_release i32 r; 0i32 }, Wrap::wrap (Pair { number = n, owner = r }, m) #if i32_eq m 0i32 => { #let (r,v) = rc_read i32 r; rc_release i32 r; i32_add n v }, Wrap::wrap (p, _) => { #let Pair { number = n, owner = r } = p; rc_release i32 r; n }, }",
        ),
        (
            "linear-binding-constant",
            "#let r = rc_new i32 37i32; #match r { r #if false => { rc_release i32 r; 0i32 }, r #if true => { #let (r,n) = rc_read i32 r; rc_release i32 r; n }, r => { rc_release i32 r; 1i32 }, }",
        ),
        (
            "product",
            "#match (37i32, rc_new i32 2i32) { (n,r) #if i32_eq n 0i32 => { rc_release i32 r; 0i32 }, (n,r) => { rc_release i32 r; n }, }",
        ),
        (
            "copy-aggregate",
            "#match (W::w (30i32,7i32) (rc_new i32 0i32)) { W::w pair r #if { #let (a,b) = pair; i32_eq (i32_add a b) 37i32 } => { rc_release i32 r; #let (a,b) = pair; i32_add a b }, W::w pair r => { rc_release i32 r; 0i32 }, }",
        ),
    ] {
        let source = format!(
            "{defs} #entrypoint run; #fn run : () #with IO {{ #let n = {{ {body} }}; #let _ : () <- IO::sys_exit n; () }}"
        );
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{name}: {e}"));
            let (status, out, err) = source_audit_run(&bytes, name).unwrap();
            assert_eq!(status.code(), Some(37), "{name}: {err:?}");
            assert!(out.is_empty() && err.is_empty());
        }
    }
}

#[test]
fn source_match_guards_reject_linear_projection_and_discard() {
    for body in [
        "#match (37i32, rc_new i32 0i32) { (n,r) #if { rc_release i32 r; true } => n, (n,r) => { rc_release i32 r; n }, }",
        "#match (37i32, rc_new i32 0i32) { pair #if yes pair => { #let (n,r) = pair; rc_release i32 r; n }, (n,r) => { rc_release i32 r; n }, }",
        "#match (37i32, rc_new i32 0i32) { (n,_) #if true => n, (n,r) => { rc_release i32 r; n }, }",
        "#match (37i32, rc_new i32 0i32) { (n,r) #if true => n, (n,r) => { rc_release i32 r; n }, }",
    ] {
        let source = format!(
            "#fn yes : (pair : (i32,Rc i32)) -> bool {{ #let (n,r) = pair; rc_release i32 r; true }} #fn unused : (u : ()) -> i32 {{ {body} }} #entrypoint run; #fn run : () {{ () }}"
        );
        assert!(
            normal_package_bytes(&package(&source)).is_err(),
            "accepted {body}"
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_match_guards_preserve_process_product_layouts() {
    for condition in ["true", "false"] {
        let source = format!("#struct Pair : Type[0] {{ a : Rc i32, n : i32, }}
            #use source_ssa::seed; #fn seed : Rc i32 {{ rc_new i32 5i32 }}
            #fn choose : (b : bool) -> Pair {{ #if b {{ Pair {{ a = seed, n = 37i32 }} }} #else {{ Pair {{ a = rc_new i32 7i32, n = 37i32 }} }} }}
            #fn pick : (p : Pair) -> i32 {{ #match p {{ Pair {{ a = r, n = n }} #if i32_eq n 0i32 => {{ rc_release i32 r; 1i32 }}, Pair {{ a = r, n = n }} #if i32_eq n 37i32 => {{ rc_release i32 r; n }}, Pair {{ a = r, n = n }} => {{ rc_release i32 r; 2i32 }}, }} }}
            #entrypoint run; #fn run : () #with IO {{ #let n = pick (choose {condition}); #let _ : () <- IO::sys_exit n; () }}");
        for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
            let mut p = package(&source);
            p.manifest.native_link_mode = mode;
            let bytes = normal_package_bytes(&p).unwrap_or_else(|e| panic!("{condition}: {e}"));
            let (status, out, err) = source_audit_run(&bytes, "guard-process-layout").unwrap();
            assert_eq!(status.code(), Some(37), "{condition}/{mode:?}: {err:?}");
            assert!(out.is_empty() && err.is_empty());
        }
    }
}
