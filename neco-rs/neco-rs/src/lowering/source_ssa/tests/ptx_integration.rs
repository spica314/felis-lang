use super::*;

#[test]
fn common_ptx_refactor_nested_returns_linear_carry_and_artifact_snapshots() {
    fn emit(
        b: &mut c::FunctionBuilder<'_>,
        block: c::BlockId,
        ty: c::TypeId,
        operation: c::Operation,
        marker: &str,
    ) -> c::ValueId {
        b.append(block, ty, operation, c::Origin::generated(marker))
            .unwrap()
    }
    fn edge(block: c::BlockId, arguments: Vec<c::ValueId>) -> c::Edge {
        c::Edge {
            block,
            arguments,
            end_regions: vec![],
        }
    }
    fn ret(value: c::ValueId) -> c::Terminator {
        c::Terminator::Return {
            value,
            end_regions: vec![],
        }
    }
    let mut module = c::Module::default();
    let int = module.intern_type(c::Type::I32);
    let boolean = module.intern_type(c::Type::Bool);
    let view = module.intern_type(c::Type::Resource {
        kind: c::ResourceKind::DeviceView,
        arguments: vec![int],
    });
    let zero = module.constant(c::Constant::I32(0));
    let one = module.constant(c::Constant::I32(1));
    let leaf = module.function(
        "leaf",
        c::Signature {
            parameters: vec![int],
            result: int,
        },
        c::Target::Ptx,
    );
    let mut b = c::FunctionBuilder::new(&mut module, leaf).unwrap();
    let entry = b.block(&[int], c::Origin::generated("leaf entry")).unwrap();
    let yes = b
        .block(&[], c::Origin::generated("leaf zero return"))
        .unwrap();
    let no = b
        .block(&[], c::Origin::generated("leaf other return"))
        .unwrap();
    let n = b.parameters(entry).unwrap()[0];
    let z = emit(
        &mut b,
        entry,
        int,
        c::Operation::Constant(zero),
        "leaf zero",
    );
    let test = emit(
        &mut b,
        entry,
        boolean,
        c::Operation::Compare {
            op: c::Comparison::Eq,
            lhs: n,
            rhs: z,
        },
        "leaf comparison",
    );
    b.terminate(
        entry,
        c::Terminator::CondBr {
            condition: test,
            yes: edge(yes, vec![]),
            no: edge(no, vec![]),
        },
    )
    .unwrap();
    b.terminate(yes, ret(n)).unwrap();
    let o = emit(&mut b, no, int, c::Operation::Constant(one), "leaf one");
    let sum = emit(
        &mut b,
        no,
        int,
        c::Operation::Binary {
            op: c::BinaryOp::Add,
            lhs: n,
            rhs: o,
        },
        "leaf addition",
    );
    b.terminate(no, ret(sum)).unwrap();
    let nested = module.function(
        "nested",
        c::Signature {
            parameters: vec![int],
            result: int,
        },
        c::Target::Ptx,
    );
    let mut b = c::FunctionBuilder::new(&mut module, nested).unwrap();
    let entry = b
        .block(&[int], c::Origin::generated("nested entry"))
        .unwrap();
    let n = b.parameters(entry).unwrap()[0];
    let n = emit(
        &mut b,
        entry,
        int,
        c::Operation::Call {
            function: leaf,
            arguments: vec![n],
        },
        "nested helper call",
    );
    b.terminate(entry, ret(n)).unwrap();
    let kernel = module.function(
        "kernel",
        c::Signature {
            parameters: vec![view, int],
            result: view,
        },
        c::Target::Ptx,
    );
    let mut b = c::FunctionBuilder::new(&mut module, kernel).unwrap();
    let entry = b
        .block(&[view, int], c::Origin::generated("kernel entry"))
        .unwrap();
    let header = b
        .block(&[view, int], c::Origin::generated("loop header"))
        .unwrap();
    let step = b
        .block(&[view, int], c::Origin::generated("loop step"))
        .unwrap();
    let exit = b.block(&[view], c::Origin::generated("loop exit")).unwrap();
    let args = b.parameters(entry).unwrap();
    // DeviceView remains live across both nested calls and every helper return.
    let count = emit(
        &mut b,
        entry,
        int,
        c::Operation::Call {
            function: nested,
            arguments: vec![args[1]],
        },
        "kernel helper call",
    );
    b.terminate(entry, c::Terminator::Br(edge(header, vec![args[0], count])))
        .unwrap();
    let state = b.parameters(header).unwrap();
    let z = emit(
        &mut b,
        header,
        int,
        c::Operation::Constant(zero),
        "loop zero",
    );
    let done = emit(
        &mut b,
        header,
        boolean,
        c::Operation::Compare {
            op: c::Comparison::Eq,
            lhs: state[1],
            rhs: z,
        },
        "loop condition",
    );
    b.terminate(
        header,
        c::Terminator::CondBr {
            condition: done,
            yes: edge(exit, vec![state[0]]),
            no: edge(step, state),
        },
    )
    .unwrap();
    let state = b.parameters(step).unwrap();
    let o = emit(&mut b, step, int, c::Operation::Constant(one), "loop one");
    let next = emit(
        &mut b,
        step,
        int,
        c::Operation::Binary {
            op: c::BinaryOp::Sub,
            lhs: state[1],
            rhs: o,
        },
        "loop decrement",
    );
    b.terminate(step, c::Terminator::Br(edge(header, vec![state[0], next])))
        .unwrap();
    let owner = b.parameters(exit).unwrap()[0];
    b.terminate(exit, ret(owner)).unwrap();

    let original = format!("{module:?}");
    let verified = c::verify(&module).unwrap();
    c::verify_owned(&module).unwrap();
    let expanded = crate::codegen::ptx::inline_module(&verified, kernel).unwrap();
    let checked = c::verify(&expanded).unwrap();
    c::verify_owned(&expanded).unwrap();
    assert_eq!(
        format!("{module:?}"),
        original,
        "expansion must leave input unchanged"
    );
    let blocks = &expanded.functions[kernel.0].blocks;
    assert!(
        blocks
            .iter()
            .flat_map(|b| &b.instructions)
            .all(|i| !matches!(i.operation, c::Operation::Call { .. }))
    );
    assert!(
        blocks
            .iter()
            .flat_map(|b| &b.instructions)
            .any(|i| i.origin.operation == "leaf comparison")
    );
    assert!(
        blocks
            .iter()
            .flat_map(|b| &b.parameters)
            .filter(|p| p.ty == view)
            .count()
            > 4,
        "live owner must travel through helper blocks and continuation"
    );
    let snapshot = std::env::var_os("FELIS_PTX_SNAPSHOT").map(std::path::PathBuf::from);
    if let Some(dir) = &snapshot {
        std::fs::create_dir_all(dir).unwrap();
        std::fs::write(
            dir.join("expanded.dump"),
            checked.dump_with_origins().unwrap(),
        )
        .unwrap();
    }
    for target in ["sm_52", "sm_80"] {
        let (bytes, mma_block_x) =
            crate::codegen::ptx::compile(&verified, kernel, "kernel", target, None).unwrap();
        assert_eq!(mma_block_x, None);
        assert_eq!(bytes.last(), Some(&0));
        assert!(!bytes[..bytes.len() - 1].contains(&0));
        if let Some(dir) = &snapshot {
            std::fs::write(dir.join(format!("{target}.embedded.ptx")), &bytes).unwrap();
            std::fs::write(
                dir.join(format!("{target}.published.ptx")),
                &bytes[..bytes.len() - 1],
            )
            .unwrap();
        }
    }
    let unsupported = crate::codegen::ptx::compile(&verified, kernel, "kernel", "sm_70", None)
        .unwrap_err()
        .to_string();
    assert!(unsupported.contains("PTX IR: unsupported PTX artifact target"));
    let recursive = lower("#fn again : (n : i32) -> i32 #with PTX { again n } #fn run : (n : i32) -> i32 #with PTX { again n }").unwrap();
    let recursion =
        crate::codegen::ptx::inline_module(&c::verify(&recursive.module).unwrap(), recursive.entry)
            .unwrap_err()
            .to_string();
    assert!(
        recursion.contains("PTX IR: recursive helper") && recursion.contains("source declaration")
    );
    if let Some(dir) = &snapshot {
        std::fs::write(
            dir.join("rejections.txt"),
            format!("{unsupported}\n{recursion}\n"),
        )
        .unwrap();
    }

    let source = "#fn kernel : (v : DeviceView i32) -> DeviceView i32 #with PTX { v } #compile_ptx kernel #to blob; #entrypoint run; #fn run : () #with IO { #let _ : () <- IO::sys_exit (i32_from_u8 (static_bytes_get blob 0i32)); () }";
    let package = package(source);
    let compiled = crate::compiler_pipeline::lower_package_to_ssa(&package).unwrap();
    let elf = compiled.package_elf(&package.manifest).unwrap();
    let kernel = &compiled.kernels[0];
    assert_eq!(kernel.bytes.last(), Some(&0));
    assert!(
        elf.windows(kernel.bytes.len())
            .any(|part| part == kernel.bytes),
        "ELF must embed PTX including its terminator"
    );
    if let Some(dir) = &snapshot {
        std::fs::write(dir.join("artifact.elf"), elf).unwrap();
        std::fs::write(dir.join("artifact.ptx"), &kernel.bytes).unwrap();
        std::fs::write(
            dir.join("artifact-full-warp.txt"),
            format!("{}\n", kernel.mma_block_x.is_some()),
        )
        .unwrap();
    }
}
