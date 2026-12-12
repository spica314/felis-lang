use super::*;

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_cpu_call_has_no_result_or_successor() {
    let source = r#"
        #bind_builtin "never" #as Bottom;
        #fn stop : (n : i32) -> Bottom #with IO {
            #let _ <- IO::sys_exit n;
            ()
        }
        #fn run : i32 #with IO {
            #let _ <- stop 37i32;
            99i32
        }
    "#;
    let m = execute(source, 37);
    let stop = m
        .module
        .functions
        .iter()
        .find(|f| f.name.contains("stop"))
        .unwrap();
    assert_eq!(m.module.types[stop.signature.result.0], c::Type::Never);
    assert!(
        stop.blocks
            .iter()
            .all(|b| !matches!(b.terminator, Some(c::Terminator::Return { .. })))
    );
    assert!(
        m.module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .any(|b| matches!(b.terminator, Some(c::Terminator::CallNever { .. })))
    );
}

#[test]
fn builtin_never_rejects_normal_completion_even_in_unused_functions() {
    for body in ["()", "1i32", "#return ();", "#return 1i32;"] {
        let source = format!(
            r#"#bind_builtin "never" #as Bottom;
            #fn unused : (u : ()) -> Bottom {{ {body} }}
            #fn run : (u : ()) -> i32 {{ 0i32 }}"#
        );
        let error = lower(&source)
            .err()
            .expect("normal return must fail")
            .to_string();
        assert!(error.contains("type mismatch"), "{body}: {error}");
    }
}

#[test]
fn builtin_never_breakless_loop_and_generic_result_keep_the_contract() {
    let source = r#"#bind_builtin "never" #as Bottom;
        #fn forever : (u : ()) -> Bottom { #loop { () } }
        #fn recurse : (T : Type[0]) -> (u : ()) -> T { recurse T u }
        #fn run : (u : ()) -> Bottom { recurse Bottom u }"#;
    let m = lower(source).unwrap();
    c::verify(&m.module).unwrap();
    c::verify_owned(&m.module).unwrap();
    assert!(
        m.module
            .functions
            .iter()
            .all(|f| m.module.types[f.signature.result.0] == c::Type::Never)
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_argument_stops_before_callee_and_later_operands() {
    execute(
        r#"#bind_builtin "never" #as Bottom;
        #fn stop : (u : ()) -> Bottom #with IO { #let _ <- IO::sys_exit 37i32; () }
        #fn absurd : (x : Bottom) -> (n : i32) -> i32 { x }
        #fn run : i32 #with IO {
            #let _ <- absurd (stop ()) (i32_div 1i32 0i32);
            0i32
        }"#,
        37,
    );
}

#[test]
fn builtin_never_does_not_abandon_linear_owners_or_hide_effects() {
    let owner = r#"#bind_builtin "never" #as Bottom;
        #fn forever : (u : ()) -> Bottom { #loop { () } }
        #fn run : i32 { #let a = arrayvl_new i32 1i32; forever () }"#;
    let error = lower(owner).err().unwrap().to_string();
    assert!(
        error.contains("unconsumed") || error.contains("not consumed"),
        "{error}"
    );
    let effect = r#"#bind_builtin "never" #as Bottom;
        #fn stop : (u : ()) -> Bottom #with IO { #let _ <- IO::sys_exit 37i32; () }
        #fn run : i32 { stop () }"#;
    assert!(lower(effect).err().unwrap().to_string().contains("IO"));
    let unused = r#"#bind_builtin "never" #as Bottom;
        #fn forever : (u:()) -> Bottom { #loop { () } }
        #fn unused : (u:()) -> i32 { #let a = arrayvl_new i32 1i32;
            #if false { forever () } #else { array_free a; 0i32 }
        } #fn run : i32 { 0i32 }"#;
    assert!(
        lower(unused)
            .err()
            .unwrap()
            .to_string()
            .contains("unconsumed")
    );
}

#[test]
fn builtin_never_name_is_bound_by_identity_and_ptx_boundary_is_explicit() {
    let error = lower("#fn bad : (u : ()) -> never { #loop { () } } #fn run : i32 { 0i32 }")
        .err()
        .unwrap()
        .to_string();
    assert!(error.contains("unknown type"), "{error}");
    lower("#struct never : Type[0] { value : i32, } #fn make : (u : ()) -> never { never { value = 1i32 } } #fn run : i32 { 0i32 }").unwrap();
    let error = lower(
        r#"#bind_builtin "never" #as Bottom;
        #fn kernel : (u : ()) -> Bottom #with PTX { #loop { () } }
        #fn run : i32 { 0i32 }"#,
    )
    .err()
    .unwrap()
    .to_string();
    assert!(error.contains("never") && error.contains("PTX"), "{error}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_branches_match_return_and_tuple_keep_control_flow() {
    let prefix = r#"#bind_builtin "never" #as Bottom;
        #fn stop : (n:i32) -> Bottom #with IO { #let _ <- IO::sys_exit n; () }
        #fn choose : (flag:bool) -> i32 #with IO {
            #if flag { #let _ <- stop 37i32; () } #else { 42i32 }
        }
        #fn matched : (flag:bool) -> i32 #with IO {
            #match flag { x #if x => { #let _ <- stop 37i32; () }, _ => 42i32, }
        }
        #fn returned : (u:()) -> i32 #with IO { #return { #let _ <- stop 37i32; }; }
        #fn both : (flag:bool) -> i32 #with IO {
            #match flag { x #if x => { #let _ <- stop 37i32; () }, _ => { #let _ <- stop 42i32; () }, }
        }
    "#;
    for (body, code) in [
        ("#let n <- choose false; n", 42),
        ("#let n <- choose true; n", 37),
        ("#let n <- matched false; n", 42),
        ("#let n <- matched true; n", 37),
        ("#let n <- returned (); n", 37),
        ("#let n <- both true; n", 37),
        ("#let n <- both false; n", 42),
        (
            "#let n <- #loop { #if false { #let _ <- stop 37i32; () }; #break 42i32; }; n",
            42,
        ),
        (
            "#let _ <- #loop { #break ({ #let _ <- stop 37i32; }); }; 0i32",
            37,
        ),
        (
            "#let b <- bool_and false ({ #let _ <- stop 37i32; true }); #if b { 1i32 } #else { 42i32 }",
            42,
        ),
        (
            "#let b <- bool_or true ({ #let _ <- stop 37i32; true }); #if b { 42i32 } #else { 1i32 }",
            42,
        ),
        (
            "#let b <- bool_and true ({ #let _ <- stop 37i32; true }); #if b { 1i32 } #else { 42i32 }",
            37,
        ),
        (
            "#let _ <- (1i32, ({ #let _ <- stop 37i32; () }), (i32_div 1i32 0i32)); 0i32",
            37,
        ),
        (
            "#if true { #let _ <- stop 37i32; () } #else { #let _ <- stop 42i32; () }",
            37,
        ),
    ] {
        execute(
            &format!("{prefix} #fn run : i32 #with IO {{ {body} }}"),
            code,
        );
    }
}

#[test]
fn builtin_never_type_values_and_unused_parameter_are_frontend_only() {
    let m = lower(
        r#"#bind_builtin "never" #as Bottom;
        #fn type_value : (u:()) -> Type[0] { Bottom }
        #fn absurd : (x:Bottom) -> i32 { x }
        #fn run : i32 { #let T : Type[0] = type_value (); 42i32 }"#,
    )
    .unwrap();
    c::verify(&m.module).unwrap();
    assert!(m.module.functions.iter().all(|f| f.name != "absurd"));
    let m = lower(
        r#"#bind_builtin "never" #as Bottom;
        #fn forever : (u:()) -> Bottom { #loop { () } }
        #fn run : i32 { forever () }"#,
    )
    .unwrap();
    c::verify(&m.module).unwrap();
    assert!(
        m.module
            .functions
            .iter()
            .any(|f| m.module.types[f.signature.result.0] == c::Type::Never)
    );
}

#[test]
fn builtin_never_rejects_fabrication_bad_kind_and_invalid_dead_syntax() {
    for source in [
        r#"#fn unused : (u:()) -> () { #let x : Bottom = (); () }"#,
        r#"#fn absurd : (x:Bottom) -> i32 { x } #fn unused : (u:()) -> i32 { absurd 1i32 }"#,
        r#"#fn accept : (T:Type[0] -> Type[0]) -> (u:()) -> () { () } #fn unused : (u:()) -> () { accept Bottom u }"#,
        r#"#fn forever : (u:()) -> Bottom { #loop { () } } #fn unused : (u:()) -> i32 { #if false { () } #else { forever () } }"#,
        r#"#fn forever : (u:()) -> Bottom { #loop { () } } #fn unused : (u:()) -> i32 { #let _ = forever (); missing }"#,
        r#"#fn forever : (u:()) -> Bottom { #loop { () } } #fn unused : (u:()) -> i32 { #match true { x #if forever () => 1i32, _ => 2i32, } }"#,
    ] {
        let source =
            format!(r#"#bind_builtin "never" #as Bottom; {source} #fn run : i32 {{ 0i32 }}"#);
        assert!(lower(&source).is_err(), "accepted invalid source: {source}");
    }
}

#[test]
fn builtin_never_composite_runtime_layout_is_diagnosed() {
    for declaration in [
        "#fn impossible : (u:()) -> (Bottom,i32) { forever () }",
        "#struct Wrap : Type[0] { value : Bottom, } #fn impossible : (u:()) -> Wrap { forever () }",
    ] {
        let source = format!(
            r#"#bind_builtin "never" #as Bottom;
            #fn forever : (u:()) -> Bottom {{ #loop {{ () }} }}
            {declaration}
            #fn run : i32 {{ #let _ = impossible (); 0i32 }}"#
        );
        let error = lower(&source).err().unwrap().to_string();
        assert!(
            error.contains("never") && error.contains("storage"),
            "{error}"
        );
    }
}

#[test]
fn builtin_never_generic_argument_propagates_after_specialization() {
    let source = r#"#bind_builtin "never" #as Bottom;
        #fn recurse : (T:Type[0])->(u:())->T { recurse T u }
        #fn id : (T:Type[0])->(x:T)->T { x }
        #fn forward : (T:Type[0])->(u:())->T { id T (recurse T u) }
        #fn run : i32 { forward Bottom () }
    "#;
    let m = lower(source).unwrap();
    c::verify(&m.module).unwrap();
    assert!(m.module.functions.iter().all(|f| !f.name.contains("id@")));
}

#[test]
fn builtin_never_temporary_owner_cannot_escape_in_tuple_prefix() {
    let source = r#"#bind_builtin "never" #as Bottom;
        #fn stop : (u:()) -> Bottom #with IO { #let _ <- IO::sys_exit 37i32; () }
        #fn run : i32 #with IO { #let _ <- (arrayvl_new i32 3i32, stop ()); 0i32 }"#;
    let error = lower(source).err().unwrap().to_string();
    assert!(error.contains("unconsumed"), "{error}");
}

#[test]
fn builtin_never_metadata_parameter_preserves_nonreturning_body() {
    let source = r#"#bind_builtin "never" #as Bottom;
        #struct Carrier : Type[0] { ty : Type[0], }
        #fn stop : (c:Carrier) -> Bottom { #loop { () } }
        #fn run : i32 { #let c = Carrier { ty = Bottom }; stop c }
    "#;
    let module = lower(source).unwrap();
    c::verify(&module.module).unwrap();
    c::verify_owned(&module.module).unwrap();
    let stop = module
        .module
        .functions
        .iter()
        .find(|f| f.name.contains("stop"))
        .unwrap();
    assert_eq!(module.module.types[stop.signature.result.0], c::Type::Never);
    assert!(
        module
            .module
            .functions
            .iter()
            .flat_map(|f| &f.blocks)
            .any(|b| matches!(b.terminator, Some(c::Terminator::CallNever { .. })))
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_metadata_aggregate_preserves_type_evidence_and_operand_order() {
    let prefix = r#"
        #bind_builtin "never" #as Bottom;
        #struct Carrier : Type[0] { ty : Type[0], code : i32, }
        #fn meta : (T:Type[0]) -> Type[0] { T }
        #fn stop : (c:Carrier) -> Bottom #with IO {
            #let T : Type[0] = c.ty;
            #let _ <- IO::sys_exit c.code;
            ()
        }
    "#;
    for body in [
        "#let _ <- stop c; 99i32",
        "#return { #let _ <- stop c; };",
        "#if true { #let _ <- stop c; () } #else { 99i32 }",
        "#match false { x #if x => 99i32, _ => { #let _ <- stop c; () }, }",
        "#let _ <- (1i32, stop c, i32_div 1i32 0i32); 99i32",
        "#let _ <- #loop { #break (stop c); }; 99i32",
    ] {
        execute(
            &format!(
                "{prefix} #fn run : i32 #with IO {{ #let c = Carrier {{ ty = Bottom, code = 37i32 }}; {body} }}"
            ),
            37,
        );
    }
}

#[test]
fn builtin_never_self_recursion_restores_symbolic_metadata_inputs() {
    let module = lower(
        r#"
        #bind_builtin "never" #as Bottom;
        #struct Carrier : Type[0] { ty : Type[0], code : i32, }
        #fn recur : (c:Carrier) -> Bottom {
            #let T : Type[0] = c.ty;
            recur (Carrier { ty = T, code = c.code })
        }
        #fn run : i32 { recur (Carrier { ty = Bottom, code = 3i32 }) }
    "#,
    )
    .unwrap();
    c::verify(&module.module).unwrap();
    c::verify_owned(&module.module).unwrap();
    let (index, recursive) = module
        .module
        .functions
        .iter()
        .enumerate()
        .find(|(_, f)| f.name.contains("recur"))
        .unwrap();
    assert_eq!(
        module.module.types[recursive.signature.result.0],
        c::Type::Never
    );
    let [carrier] = recursive.signature.parameters.as_slice() else {
        panic!("expected one runtime parameter");
    };
    assert!(matches!(
        &module.module.types[carrier.0],
        c::Type::Struct { fields, .. }
            if fields.len() == 1 && module.module.types[fields[0].0] == c::Type::I32
    ));
    assert!(recursive.blocks.iter().any(|block| matches!(
        &block.terminator,
        Some(c::Terminator::CallNever { function, arguments, .. })
            if *function == c::FunctionId(index) && arguments.len() == 1
    )));
    assert!(
        recursive
            .blocks
            .iter()
            .all(|block| !matches!(block.terminator, Some(c::Terminator::Return { .. })))
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_recursive_metadata_transfers_owner_on_both_startups() {
    let source = r#"
        #bind_builtin "never" #as Bottom;
        #struct Carrier : Type[0] { ty : Type[0], code : i32, }
        #fn recur : (c:Carrier) -> (a:ArrayVL i32) -> (n:i32) -> Bottom {
            #let T : Type[0] = c.ty;
            #if i32_eq n 0i32 {
                array_free a;
                #let bad = arrayvl_new i32 (i32_sub n 1i32);
                array_free bad;
                #loop { () }
            } #else {
                recur (Carrier { ty = T, code = c.code }) a (i32_sub n c.code)
            }
        }
        #entrypoint main;
        #fn main : () #with IO {
            #let a = arrayvl_new i32 3i32;
            #let stdout <- IO::stdout;
            #let _ <- IO::sys_write stdout "a" 1i32;
            #let _ = recur (Carrier { ty = Bottom, code = 1i32 }) a 3i32;
            #let _ <- IO::sys_write stdout "b" 1i32;
            ()
        }
    "#;
    for mode in [NativeLinkMode::KernelStart, NativeLinkMode::LibcStart] {
        let mut p = package(source);
        p.manifest.native_link_mode = mode;
        let bytes = normal_package_bytes(&p).unwrap();
        let (status, stdout, stderr) =
            source_audit_run(&bytes, "never-recursive-metadata").unwrap();
        // The base branch frees the transferred array before the negative
        // length trap. The runner bounds execution if the countdown stalls.
        assert_eq!(status.signal(), Some(4), "{mode:?}: {status:?}");
        assert_eq!(stdout, b"a", "{mode:?}");
        assert!(stderr.is_empty(), "{mode:?}: {stderr:?}");
    }
}

#[test]
fn builtin_never_recursive_metadata_boundary_and_static_checks_remain_explicit() {
    let prefix = r#"
        #bind_builtin "never" #as Bottom;
        #struct Carrier : Type[0] { ty : Type[0], code : i32, }
        #fn meta : (T:Type[0]) -> Type[0] { T }
    "#;
    for (definitions, assignment, diagnostic) in [
        (
            "#fn recur : (c:Carrier) -> Bottom { #let T : Type[0] = c.ty; other c }
             #fn other : (c:Carrier) -> Bottom { #let T : Type[0] = c.ty; recur c }",
            "=",
            "recursive never calls with frontend metadata parameters or captures",
        ),
        (
            "#use source_ssa::seed;
             #fn seed : Carrier { Carrier { ty = Bottom, code = 1i32 } }
             #fn recur : (c:Carrier) -> Bottom { #let T : Type[0] = c.ty; recur seed }",
            "=",
            "recursive never calls with frontend metadata parameters or captures",
        ),
        (
            "#fn recur : (c:Carrier) -> Bottom { #let x = id c.ty c.code; recur c }
             #fn id : (T:Type[0]) -> (x:T) -> T { x }",
            "=",
            "field type argument requires static frontend value provenance",
        ),
        (
            "#fn recur : (c:Carrier) -> Bottom {
                #let T : Type[0] = c.ty; #let a = arrayvl_new i32 1i32; recur c
             }",
            "=",
            "unconsumed",
        ),
        (
            "#fn recur : (c:Carrier) -> Bottom #with IO {
                #let T : Type[0] = c.ty; #let _ <- recur c; ()
             }",
            "<-",
            "recursive statement function calls are not supported",
        ),
    ] {
        let source = format!(
            "{prefix} {definitions} #entrypoint main;
             #fn main : () #with IO {{
                #let _ {assignment} recur (Carrier {{ ty = Bottom, code = 1i32 }}); ()
             }}"
        );
        let error = match crate::compiler_pipeline::lower_package_to_ssa(&package(&source)) {
            Ok(_) => panic!("unexpected acceptance: {definitions}"),
            Err(error) => error.to_string(),
        };
        assert!(error.contains(diagnostic), "{diagnostic}: {error}");
    }
    for declarations in [
        "#fn stop : (c:Carrier) -> Bottom { () } #fn run : i32 { 0i32 }",
        "#fn stop : (c:Carrier) -> Bottom #with IO { #let _ <- IO::sys_exit c.code; () } #fn run : i32 { stop (Carrier { ty = Bottom, code = 37i32 }) }",
        "#fn stop : (c:Carrier) -> Bottom { #loop { () } } #fn run : i32 { #let a = arrayvl_new i32 1i32; stop (Carrier { ty = Bottom, code = 0i32 }) }",
        "#fn stop : (c:Carrier) -> Bottom { #loop { () } } #fn run : i32 { #match true { x #if stop (Carrier { ty = Bottom, code = 0i32 }) => 1i32, _ => 0i32, } }",
    ] {
        assert!(
            lower(&format!("{prefix}{declarations}")).is_err(),
            "{declarations}"
        );
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_process_argument_has_terminal_descriptor_abi() {
    let source = r#"
        #bind_builtin "never" #as Bottom;
        #use source_ssa::seed;
        #fn seed : ArrayVL i32 { arrayvl_new i32 3i32 }
        #fn stop : (a:ArrayVL i32) -> (n:i32) -> Bottom #with IO {
            #let (a,len) = array_len a;
            array_free a;
            #let _ <- IO::sys_exit (i32_add len 34i32);
            ()
        }
        #entrypoint main;
        #fn main : () #with IO { #let _ <- stop seed 3i32; () }
    "#;
    let p = package(source);
    let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    let (index, specialized) = module
        .module
        .functions
        .iter()
        .enumerate()
        .find(|(_, f)| f.name.contains("stop") && f.name.contains("@process"))
        .unwrap();
    assert_eq!(
        module.module.types[specialized.signature.result.0],
        c::Type::Never
    );
    assert!(matches!(
        module.module.types[specialized.signature.parameters[0].0],
        c::Type::ProcessAlias { .. }
    ));
    assert!(module.module.functions.iter().flat_map(|f| &f.blocks).any(|b| matches!(b.terminator, Some(c::Terminator::CallNever { function, .. }) if function == c::FunctionId(index))));
    execute_module(module, source, 37);
}

#[test]
fn builtin_never_recursive_process_argument_keeps_registered_graph() {
    let source = r#"
        #bind_builtin "never" #as Bottom;
        #use source_ssa::seed;
        #fn seed : ArrayVL i32 { arrayvl_new i32 3i32 }
        #fn stop : (a:ArrayVL i32) -> Bottom { stop a }
        #entrypoint main;
        #fn main : () { #let _ = stop seed; () }
    "#;
    let p = package(source);
    let module = crate::compiler_pipeline::lower_package_to_ssa(&p).unwrap();
    c::verify(&module.module).unwrap();
    c::verify_owned(&module.module).unwrap();
    let (index, specialized) = module
        .module
        .functions
        .iter()
        .enumerate()
        .find(|(_, f)| f.name.contains("stop") && f.name.contains("@process"))
        .unwrap();
    assert_eq!(
        module.module.types[specialized.signature.result.0],
        c::Type::Never
    );
    assert!(matches!(
        module.module.types[specialized.signature.parameters[0].0],
        c::Type::ProcessAlias { .. }
    ));
    assert!(specialized.blocks.iter().any(|b| matches!(b.terminator, Some(c::Terminator::CallNever { function, .. }) if function == c::FunctionId(index))));
}

#[test]
fn builtin_never_dependent_metadata_arguments_keep_checked_evidence() {
    let declarations = r#"
        #bind_builtin "never" #as Bottom;
        #struct Info : Type[0] { kind : Type[0], }
        #fn meta : (T:Type[0]) -> Type[0] { T }
        #fn sink : (T:Type[0]) -> (x:T) -> Bottom { sink T x }
        #fn stop : (info:Info) -> (x:info.kind) -> Bottom { sink info.kind x }
    "#;
    let module = lower(&format!(
        r#"{declarations}
        #fn run : i32 {{ stop (Info {{ kind = meta i32 }}) 37i32 }}
    "#
    ))
    .unwrap();
    c::verify(&module.module).unwrap();
    c::verify_owned(&module.module).unwrap();
    let error = lower(&format!(
        r#"{declarations}
        #fn run : i32 {{ stop (Info {{ kind = meta u8 }}) 37i32 }}
    "#
    ))
    .err()
    .unwrap()
    .to_string();
    assert!(error.contains("type mismatch"), "{error}");
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_metadata_tuple_and_return_operand_do_not_materialize_results() {
    execute(
        r#"#bind_builtin "never" #as Bottom;
        #fn stop : (pair:(Type[0],i32)) -> Bottom #with IO {
            #let (T,n) = pair;
            #return { #let _ <- IO::sys_exit n; };
        }
        #fn run : i32 #with IO {
            #let _ <- stop (Bottom,37i32);
            99i32
        }"#,
        37,
    );
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn builtin_never_argument_metadata_checks_preserve_prior_scalar_traps() {
    for (fields, initializer) in [
        ("code:i32", "code = i32_div 1i32 0i32"),
        (
            "kind:Type[0], code:i32",
            "kind = Bottom, code = i32_div 1i32 0i32",
        ),
    ] {
        let source = format!(
            r#"
            #bind_builtin "never" #as Bottom;
            #struct Info : Type[0] {{ {fields}, }}
            #fn stop : (info:Info) -> (n:i32) -> Bottom #with IO {{
                #let _ <- IO::sys_exit n; ()
            }}
            #fn run : i32 #with IO {{
                #let _ <- stop (Info {{ {initializer} }}) ({{
                    #let stdout <- IO::stdout;
                    #let _ <- IO::sys_write stdout "b" 1i32;
                    37i32
                }});
                99i32
            }}
        "#
        );
        let module = lower(&source).unwrap();
        let bytes = module.package_elf(&package(&source).manifest).unwrap();
        let (status, stdout, stderr) = source_audit_run(&bytes, "never-argument-order").unwrap();
        assert_eq!(status.signal(), Some(8), "{status:?}");
        assert!(
            stdout.is_empty() && stderr.is_empty(),
            "{stdout:?} {stderr:?}"
        );
        let control = source.replace("i32_div 1i32 0i32", "i32_div 1i32 1i32");
        let module = lower(&control).unwrap();
        let bytes = module.package_elf(&package(&control).manifest).unwrap();
        let (status, stdout, stderr) =
            source_audit_run(&bytes, "never-argument-order-control").unwrap();
        assert_eq!(status.code(), Some(37), "{status:?} {stderr:?}");
        assert_eq!(stdout, b"b");
        assert!(stderr.is_empty(), "{stderr:?}");
    }
}
