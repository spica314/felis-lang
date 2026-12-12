use super::*;

const COMMON_PTX_SOURCE: &str = r#"
        #struct Pair : Type[0] { a : i32, b : i32, }
        #fn exchange : (n : i32) -> Pair #with PTX {
            #let (a,b) = #loop (a : i32 = 7i32) (b : i32 = 11i32) (i : i32 = 0i32) {
                #if i32_gte i n { #break (a,b); };
                #continue b a (i32_add i 1i32);
            };
            Pair { a = a, b = b }
        }
        #fn run : (n : i32) -> i32 #with PTX {
            #let first = exchange n;
            #let second = exchange (i32_add n 1i32);
            #let nested = #loop (i : i32 = 0i32) (s : i32 = 0i32) {
                #if i32_gte i 3i32 { #break s; };
                #let k = #loop (j : i32 = 0i32) {
                    #if i32_gte j i { #break j; };
                    #continue (i32_add j 1i32);
                };
                #continue (i32_add i 1i32) (i32_add s k);
            };
            #let choose = bool_and (i32_eq n 3i32) (bool_or true (i32_eq (i32_div 1i32 0i32) 0i32));
            #if choose { i32_add (i32_add first.a second.a) (i32_add nested 21i32) } #else { 9i32 }
        }
    "#;

#[test]
fn common_ptx_cfg_matches_cpu_execution_before_and_after_helper_expansion() {
    let source = COMMON_PTX_SOURCE;
    let m = lower(source).unwrap();
    assert!(
        m.module
            .functions
            .iter()
            .all(|f| f.target == c::Target::Ptx)
    );
    assert!(
        m.module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .flat_map(|b| &b.instructions)
            .any(|i| matches!(i.operation, c::Operation::Call { .. }))
    );
    let expanded =
        crate::codegen::ptx::inline_module(&c::verify(&m.module).unwrap(), m.entry).unwrap();
    c::verify(&expanded).unwrap();
    c::verify_owned(&expanded).unwrap();
    assert!(
        expanded.functions[m.entry.0]
            .blocks
            .iter()
            .flat_map(|b| &b.instructions)
            .all(|i| !matches!(i.operation, c::Operation::Call { .. }))
    );
    // The independent x86 backend executes the very same CFG. It verifies
    // argument order, simultaneous state transfer and short circuiting.
    for mut module in [m.module, expanded] {
        for f in &mut module.functions {
            f.target = c::Target::Cpu;
        }
        let argument = module.constant(c::Constant::I32(3));
        let int = module.intern_type(c::Type::I32);
        let entry = module.function(
            "test.entry",
            c::Signature {
                parameters: vec![],
                result: int,
            },
            c::Target::Cpu,
        );
        let mut b = c::FunctionBuilder::new(&mut module, entry).unwrap();
        let block = b.block(&[], c::Origin::generated("test")).unwrap();
        let arg = b
            .append(
                block,
                int,
                c::Operation::Constant(argument),
                c::Origin::generated("test"),
            )
            .unwrap();
        let result = b
            .append(
                block,
                int,
                c::Operation::Call {
                    function: m.entry,
                    arguments: vec![arg],
                },
                c::Origin::generated("test"),
            )
            .unwrap();
        b.terminate(
            block,
            c::Terminator::Return {
                value: result,
                end_regions: vec![],
            },
        )
        .unwrap();
        execute_module(
            SourceModule {
                entry,
                module,
                data: c::StaticData::default(),
                kernels: vec![],
            },
            source,
            42,
        );
    }
}

#[test]
fn common_ptx_rejects_recursive_helpers_before_expansion() {
    let m = lower("#fn again : (n : i32) -> i32 #with PTX { again n } #fn run : (n : i32) -> i32 #with PTX { again n }").unwrap();
    let e = crate::codegen::ptx::inline_module(&c::verify(&m.module).unwrap(), m.entry)
        .unwrap_err()
        .to_string();
    assert!(
        e.contains("recursive helper") && e.contains("again") && e.contains("source declaration"),
        "{e}"
    );
}

#[test]
#[ignore = "requires a working CUDA device and driver"]
fn common_ptx_cfg_and_helpers_execute_on_cuda() {
    let source = format!(
        r#"{COMMON_PTX_SOURCE}
        #fn kernel : (view : DeviceView i32) -> DeviceView i32 #with PTX {{
            #let (view, old) <- device_get view tid_x;
            #let result <- run (i32_add (i32_mod tid_x 2i32) 3i32);
            #let view <- device_set view tid_x (i32_add result old);
            view
        }}
        #compile_ptx kernel #to ptx;
        #fn main : () #with IO {{ () }}
    "#
    );
    let packages = [package(&source)];
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let m = declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("main")
        .unwrap();
    let path = std::env::temp_dir().join(format!("common-ptx-cfg-{}.ptx", std::process::id()));
    std::fs::write(&path, &m.kernels[0].bytes).unwrap();
    let output = std::process::Command::new("python3")
        .arg(PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/ptx_driver_check.py"))
        .arg(&path)
        .arg("00000000010000000200000003000000")
        .arg("2a0000000a0000002c0000000c000000")
        .arg("4")
        .output()
        .unwrap();
    std::fs::remove_file(path).unwrap();
    assert!(
        output.status.success(),
        "{}",
        String::from_utf8_lossy(&output.stderr)
    );
}

#[test]
fn common_ptx_intrinsic_rejects_forged_signature_and_effects() {
    let m = lower("#fn run : (v : DeviceView i32) -> DeviceView i32 #with PTX { #let (v, x) <- device_get v tid_x; #let v <- device_set v tid_x x; v }").unwrap();
    let mut changed = m.module.clone();
    let get = changed
        .intrinsics
        .iter()
        .position(|i| i.name.starts_with("device_get:"))
        .unwrap();
    changed.intrinsics[get].effects.reads_memory = false;
    assert!(
        c::verify(&changed)
            .unwrap_err()
            .message
            .contains("PTX intrinsic contract")
    );
    let mut changed = m.module;
    changed.intrinsics[get].signature.result = changed.intrinsics[get].signature.parameters[0];
    assert!(
        c::verify(&changed)
            .unwrap_err()
            .message
            .contains("PTX intrinsic contract")
    );
}

#[test]
fn common_ptx_i64_shift_needs_no_logical_i32_type() {
    let m = lower("#fn run : (a : i64) -> () #with PTX { #loop (x : i64 = i64_shl (i64_shr a 129i64) 65i64) { #break; }; () }").unwrap();
    assert!(!m.module.types.contains(&c::Type::I32));
    let ptx = crate::codegen::ptx::compile(
        &c::verify(&m.module).unwrap(),
        m.entry,
        "kernel",
        "sm_52",
        None,
    )
    .unwrap();
    assert!(String::from_utf8(ptx.0).unwrap().contains("cvt.u32.u64"));
}

#[test]
fn common_ptx_does_not_initialize_or_capture_host_globals() {
    let source = "#use source_ssa::seed; #fn seed : ArrayVL i32 { arrayvl_new i32 1i32 } #fn kernel : (v : DeviceView i32) -> DeviceView i32 #with PTX { v } #compile_ptx kernel #to ptx; #fn run : i32 { array_free seed; 7i32 }";
    let packages = [package(source)];
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let mut declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    declarations
        .prepare_package_initialization(&packages[0], &symbols)
        .unwrap();
    let m = declarations
        .validate()
        .map(ValidatedSource)
        .unwrap()
        .lower_to_ssa("run")
        .unwrap();
    assert_eq!(m.kernels.len(), 1);
    execute_module(m, source, 7);
    // A CPU global scalar also cannot become an implicit device capture.
    let source = "#use source_ssa::seed; #fn seed : i32 { 7i32 } #fn run : (n : i32) -> i32 #with PTX { seed }";
    let packages = [package(source)];
    let symbols = crate::lowering::symbol::SymbolTable::build(&packages);
    let mut declarations =
        crate::lowering::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    declarations
        .prepare_package_initialization(&packages[0], &symbols)
        .unwrap();
    assert!(
        declarations
            .validate()
            .map(ValidatedSource)
            .unwrap()
            .lower_to_ssa("run")
            .is_err()
    );
}

#[test]
fn common_ptx_preserves_match_boundary_in_unused_and_unselected_bodies() {
    for body in [
        "#match n { x => x, }",
        "#if true { n } #else { #match n { x => x, } }",
    ] {
        let source = format!(
            "#fn unused : (n : i32) -> i32 #with PTX {{ {body} }} #fn run : i32 {{ 0i32 }}"
        );
        let error = lower(&source).err().unwrap().to_string();
        assert!(error.contains("PTX") && error.contains("#match"), "{error}");
    }
}

#[test]
fn common_ptx_preserves_generic_helper_boundary() {
    let error =
        lower("#fn generic : (t : Type[0]) -> (x : t) -> t #with PTX { x } #fn run : i32 { 0i32 }")
            .err()
            .unwrap()
            .to_string();
    assert!(
        error.contains("PTX") && error.contains("frontend type parameters"),
        "{error}"
    );
}

#[test]
fn common_ptx_preserves_metadata_aggregate_and_result_boundaries() {
    for source in [
        "#struct Meta : Type[0] { T : Type[0], x : i32, } #fn unused : (m : Meta) -> i32 #with PTX { m.x } #fn run : i32 { 0i32 }",
        "#struct Meta : Type[0] { T : Type[0], x : i32, } #fn unused : (m : Meta) -> Type[0] #with PTX { m.T } #fn run : i32 { 0i32 }",
    ] {
        let error = lower(source).err().unwrap().to_string();
        assert!(
            error.contains("PTX") && error.contains("frontend metadata"),
            "{error}"
        );
    }
}

#[test]
fn common_ptx_preserves_host_type_boundaries_in_unused_bodies() {
    for source in [
        "#fn unused : (a : ArrayVL i32) -> ArrayVL i32 #with PTX { a } #fn run : i32 { 0i32 }",
        "#fn unused : (n : i32) -> () #with PTX { #let _ = \"host bytes\"; () } #fn run : i32 { 0i32 }",
    ] {
        let error = lower(source).err().unwrap().to_string();
        assert!(error.contains("PTX") && error.contains("Target"), "{error}");
    }
}

#[test]
fn common_ptx_checks_unused_numeric_operations_and_cross_target_calls() {
    // 0211 made i32/F32 bit reinterpretation available on PTX. Check it
    // in an unselected, unused body as well as the actual-emission tests.
    lower("#fn unused : (n : i32) -> i32 #with PTX { #if true { n } #else { #let _ = f32_from_bits_i32 n; n } } #fn run : i32 { 0i32 }").unwrap();
    for body in [
        "#let _ = i64_eq 1i64 2i64; n",
        "#let _ = i64_mod 4i64 2i64; n",
        "#let _ = host n; n",
    ] {
        let source = format!(
            "#fn host : (n : i32) -> i32 {{ n }} #fn unused : (n : i32) -> i32 #with PTX {{ #if true {{ n }} #else {{ {body} }} }} #fn run : i32 {{ 0i32 }}"
        );
        let error = lower(&source).err().unwrap().to_string();
        assert!(
            error.contains("PTX")
                && (error.contains("numeric primitive") || error.contains("CPU helper")),
            "{error}"
        );
    }
}
