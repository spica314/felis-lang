use super::source_types::{ConcreteType, ConcreteTypes, TypeDeclarations};
use super::symbol::SymbolTable;
use crate::core_ir::{Type, verify, verify_owned};
use neco_rs_parser::Term;
use std::path::PathBuf;

fn term(source: &str) -> Term {
    let (_, syntax) = neco_rs_parser::parse_source(&format!("#fn f : {source} {{ () }}")).unwrap();
    let neco_rs_parser::Item::Function(f) = syntax.unwrap().items.remove(0) else {
        panic!()
    };
    f.ty
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn source_interned_nominal_payload_and_callbacks_execute_in_the_cpu_backend() {
    use crate::core_ir::{
        ArrayIntrinsic, Constant, FunctionBuilder, Operation, Origin, Signature, Target, Terminator,
    };
    let packages = [super::source_ssa::tests::package(
        "#type Payload : Type[0] { empty : Payload, data : ArrayVL i32 -> i32 -> Payload, }",
    )];
    let d = TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap();
    let payload = d.resolve_term(&term("Payload")).unwrap();
    let rc = ConcreteType::Rc(Box::new(payload.clone()));
    let mut c = ConcreteTypes::new(d);
    let p = c.intern(&payload).unwrap();
    let r = c.intern(&rc).unwrap();
    let callbacks = c.payload_functions(&payload).unwrap();
    let i = c.intern(&ConcreteType::Scalar("i32".into())).unwrap();
    let u = c.intern(&ConcreteType::Unit).unwrap();
    let array = c
        .intern(&ConcreteType::Array(
            Box::new(ConcreteType::Scalar("i32".into())),
            None,
        ))
        .unwrap();
    let mut m = c.into_module();
    let pair = m.intern_type(Type::Tuple(vec![r, p]));
    let fields = m.intern_type(Type::Tuple(vec![array, i]));
    let new = m
        .owned_array_intrinsic(ArrayIntrinsic::New, array, i)
        .unwrap();
    let free = m
        .owned_array_intrinsic(ArrayIntrinsic::Free, array, i)
        .unwrap();
    let zero = m.constant(Constant::I32(0));
    let value = m.constant(Constant::I32(37));
    let entry = m.function(
        "main",
        Signature {
            parameters: vec![],
            result: i,
        },
        Target::Cpu,
    );
    let mut b = FunctionBuilder::new(&mut m, entry).unwrap();
    let block = b
        .block(&[], Origin::generated("source type execution"))
        .unwrap();
    let mut append = |ty, op| {
        b.append(block, ty, op, Origin::generated("source type execution"))
            .unwrap()
    };
    let zero = append(i, Operation::Constant(zero));
    let value = append(i, Operation::Constant(value));
    let a = append(
        array,
        Operation::Intrinsic {
            intrinsic: new,
            arguments: vec![zero],
        },
    );
    let value = append(
        p,
        Operation::Variant {
            variant: 1,
            fields: vec![a, value],
        },
    );
    let owner = append(
        r,
        Operation::RcNew {
            payload: value,
            clone: callbacks.clone,
            drop: callbacks.drop,
        },
    );
    let read = append(
        pair,
        Operation::RcRead {
            value: owner,
            clone: callbacks.clone,
        },
    );
    let owner = append(
        r,
        Operation::Project {
            aggregate: read,
            field: 0,
        },
    );
    let value = append(
        p,
        Operation::Project {
            aggregate: read,
            field: 1,
        },
    );
    let unpacked = append(fields, Operation::VariantUnpack { value, variant: 1 });
    let array_value = append(
        array,
        Operation::Project {
            aggregate: unpacked,
            field: 0,
        },
    );
    let value = append(
        i,
        Operation::Project {
            aggregate: unpacked,
            field: 1,
        },
    );
    append(
        u,
        Operation::Intrinsic {
            intrinsic: free,
            arguments: vec![array_value],
        },
    );
    append(
        u,
        Operation::RcRelease {
            value: owner,
            drop: callbacks.drop,
        },
    );
    b.terminate(
        block,
        Terminator::Return {
            value,
            end_regions: vec![],
        },
    )
    .unwrap();
    verify_owned(&m).unwrap();
    let bytes = crate::compile_core_ir_to_elf(&verify(&m).unwrap(), entry).unwrap();
    assert_eq!(
        bytes,
        crate::compile_core_ir_to_elf(&verify(&m).unwrap(), entry).unwrap()
    );
    let path = std::env::temp_dir().join(format!("neco-source-types-{}.elf", std::process::id()));
    std::fs::write(&path, bytes).unwrap();
    use std::os::unix::fs::PermissionsExt;
    std::fs::set_permissions(&path, std::fs::Permissions::from_mode(0o755)).unwrap();
    assert_eq!(crate::run_output(&path).unwrap(), 37);
    // Measure the source-resolved type/callback integration independently of
    // source expression generation. The existing tracer injects real ENOMEM.
    for fail in 0..=5 {
        let output = std::process::Command::new("python3")
            .arg(
                std::path::Path::new(env!("CARGO_MANIFEST_DIR"))
                    .join("../../tests/testcases/owned-memory/trace.py"),
            )
            .arg(&path)
            .arg(fail.to_string())
            .arg("0")
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let observed = String::from_utf8(output.stdout).unwrap();
        eprintln!("source-resolved payload fail={fail}: {observed}");
        if fail == 0 {
            for expected in [
                "\"exit\": 37",
                "\"allocations\": 5",
                "\"frees\": 5",
                "\"live\": 0",
            ] {
                assert!(observed.contains(expected), "{observed}");
            }
        } else {
            assert!(observed.contains("\"signal\": 4"), "{observed}");
        }
    }
    std::fs::remove_file(&path).unwrap();
}

#[test]
fn public_standard_library_functions_have_checked_frontend_trees() {
    let root = PathBuf::from(env!("CARGO_MANIFEST_DIR"))
        .join("../../tests/testcases/std-safetensors-batch");
    let neco_rs_parser::ParsedRoot::Package(package) = neco_rs_parser::parse_root(root).unwrap()
    else {
        panic!()
    };
    let packages = super::package::collect_owned_packages(&package, None).unwrap();
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let proof = declarations.validate().unwrap();
    let mut names = declarations.checkable_function_names().collect::<Vec<_>>();
    names.sort();
    let mut nodes = 0;
    for name in &names {
        let checked = proof
            .checked_function(name)
            .unwrap_or_else(|e| panic!("{name}: {e}"));
        assert!(!checked.nodes().is_empty());
        nodes += checked.nodes().len();
    }
    eprintln!(
        "checked public library/source functions={} nodes={nodes}",
        names.len()
    );
    assert!(names.len() > 50);
    let mut c = ConcreteTypes::new(proof.type_declarations().clone());
    for name in [
        "Json",
        "JsonString",
        "JsonArray",
        "JsonObject",
        "SafetensorsTensorIndex",
        "SafetensorsF32Batch",
        "SafetensorsF32Tensor",
        "String",
        "PathBuf",
    ] {
        let source = proof.type_declarations().resolve_term(&term(name)).unwrap();
        let id = c.intern(&source).unwrap_or_else(|e| panic!("{name}: {e}"));
        c.payload_functions(&source)
            .unwrap_or_else(|e| panic!("{name} callbacks: {e}"));
        assert!(matches!(
            c.module().types[id.0],
            Type::Adt { .. } | Type::Struct { .. }
        ));
    }
    verify_owned(c.module()).unwrap();
}

#[test]
fn declaring_copy_does_not_copy_linear_values() {
    let mut package = super::source_ssa::tests::package(
        r#"
        #use std_core::primitive::rc::Rc;
        #use std_core::primitive::rc::rc_new;
        #use std_core::primitive::rc::rc_release;
        #use std_core::primitive::i32::i32;
        #trait Copy : (t : Type[0]) -> Type[0] { copy : t -> (t, t), }
        #entrypoint main;
        #fn main : () #with IO {
            #let owner = rc_new i32 37i32;
            #let _ = rc_release i32 owner;
            #let _ = rc_release i32 owner;
            ()
        }
    "#,
    );
    package.root_dir =
        PathBuf::from(env!("CARGO_MANIFEST_DIR")).join("../../tests/testcases/trait-declarations");
    package.manifest_path = package.root_dir.join("neco-package.json");
    package.source_files[0].path = package.root_dir.join("src/main.fe");
    package.source_files[0].role = neco_rs_parser::SourceFileRole::BinaryEntrypoint;
    let error = match crate::compiler_pipeline::lower_package_to_ssa(&package) {
        Ok(_) => panic!("trait declaration made Rc copyable"),
        Err(error) => error.to_string(),
    };
    assert!(error.contains("reused"), "{error}");
}
