use super::*;

#[test]
fn forwarding_edges_keep_argument_order_and_escaping_snapshots() {
    for escaping_parameter in [false, true] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let unit = m.intern_type(Type::Unit);
        let left = m.constant(Constant::I32(7));
        let right = m.constant(Constant::I32(41));
        let empty = m.constant(Constant::Unit);
        let f = function(&mut m, "forwarding edge", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let forward = b.block(&[int, int], origin()).unwrap();
        let exit = b.block(&[unit, int, int], origin()).unwrap();
        let left = append(&mut b, entry, int, Operation::Constant(left));
        let right = append(&mut b, entry, int, Operation::Constant(right));
        b.terminate(entry, Terminator::Br(edge(forward, vec![left, right])))
            .unwrap();
        let parameters = b.parameters(forward).unwrap();
        let (forwarded_left, forwarded_right) = (parameters[0], parameters[1]);
        let empty = append(&mut b, forward, unit, Operation::Constant(empty));
        b.terminate(
            forward,
            Terminator::Br(edge(exit, vec![empty, forwarded_right, forwarded_left])),
        )
        .unwrap();
        let parameters = b.parameters(exit).unwrap();
        let (lhs, rhs) = (parameters[1], parameters[2]);
        let result = append(
            &mut b,
            exit,
            int,
            Operation::Binary {
                op: BinaryOp::Sub,
                lhs,
                rhs: if escaping_parameter {
                    forwarded_left
                } else {
                    rhs
                },
            },
        );
        b.terminate(exit, ret(result)).unwrap();
        verify_owned(&m).unwrap();
        assert_eq!(run(&m, f), 34, "escaping parameter: {escaping_parameter}");
    }
}

#[test]
fn direct_cfg_with_two_loop_entries_and_nonzero_entry_index() {
    for start_left in [false, true] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let zero = m.constant(Constant::I32(0));
        let one = m.constant(Constant::I32(1));
        let limit = m.constant(Constant::I32(5));
        let condition = m.constant(Constant::Bool(start_left));
        let f = function(&mut m, "two-entry-cycle", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        // A and B form an SCC with independent entry edges, without a single header.
        let left = b.block(&[int], origin()).unwrap();
        let right = b.block(&[int], origin()).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let end = b.block(&[int], origin()).unwrap();
        b.set_entry(entry).unwrap();
        let zero = append(&mut b, entry, int, Operation::Constant(zero));
        let one = append(&mut b, entry, int, Operation::Constant(one));
        let limit = append(&mut b, entry, int, Operation::Constant(limit));
        let condition = append(&mut b, entry, boolean, Operation::Constant(condition));
        b.terminate(
            entry,
            Terminator::CondBr {
                condition,
                yes: edge(left, vec![zero]),
                no: edge(right, vec![zero]),
            },
        )
        .unwrap();
        for (block, other) in [(left, right), (right, left)] {
            let n = b.parameters(block).unwrap()[0];
            let next = append(
                &mut b,
                block,
                int,
                Operation::Binary {
                    op: BinaryOp::Add,
                    lhs: n,
                    rhs: one,
                },
            );
            let done = append(
                &mut b,
                block,
                boolean,
                Operation::Compare {
                    op: Comparison::Eq,
                    lhs: next,
                    rhs: limit,
                },
            );
            b.terminate(
                block,
                Terminator::CondBr {
                    condition: done,
                    yes: edge(end, vec![next]),
                    no: edge(other, vec![next]),
                },
            )
            .unwrap();
        }
        let result = b.parameters(end).unwrap()[0];
        b.terminate(end, ret(result)).unwrap();
        assert_eq!(run(&m, f), 5);
    }
}

#[test]
fn unselected_block_does_not_evaluate_division() {
    let mut m = Module::default();
    let int = m.intern_type(Type::I32);
    let boolean = m.intern_type(Type::Bool);
    let false_c = m.constant(Constant::Bool(false));
    let zero = m.constant(Constant::I32(0));
    let seven = m.constant(Constant::I32(7));
    let f = function(&mut m, "main", vec![], int);
    let mut b = FunctionBuilder::new(&mut m, f).unwrap();
    let e = b.block(&[], origin()).unwrap();
    let fail = b.block(&[], origin()).unwrap();
    let pass = b.block(&[], origin()).unwrap();
    let c = append(&mut b, e, boolean, Operation::Constant(false_c));
    let zero = append(&mut b, e, int, Operation::Constant(zero));
    let seven = append(&mut b, e, int, Operation::Constant(seven));
    b.terminate(
        e,
        Terminator::CondBr {
            condition: c,
            yes: edge(fail, vec![]),
            no: edge(pass, vec![]),
        },
    )
    .unwrap();
    let bad = append(
        &mut b,
        fail,
        int,
        Operation::Binary {
            op: BinaryOp::Div,
            lhs: seven,
            rhs: zero,
        },
    );
    b.terminate(fail, ret(bad)).unwrap();
    b.terminate(pass, ret(seven)).unwrap();
    assert_eq!(run(&m, f), 7);
}

// Compare generated results in their original type, avoiding exit-code truncation.
#[test]
fn loop_edges_preserve_identity_fanout_chains_and_cycles() {
    // Every mapping of three destinations to three old parameters or a fresh
    // instruction result. This covers direct copies, identities, fanout,
    // dependent chains and cycles, including mixtures on the same edge.
    for mapping in 0..64usize {
        let choices = [mapping % 4, (mapping / 4) % 4, mapping / 16];
        let mut expected = [1, 2, 3];
        for _ in 0..3 {
            let old = [expected[0], expected[1], expected[2], 4];
            expected = choices.map(|i| old[i]);
        }
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let constants = [0, 1, 2, 3, 4, 1, 3, 5, 25].map(|v| m.constant(Constant::I32(v)));
        let f = function(&mut m, "parallel-mappings", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let header = b.block(&[int, int, int, int], origin()).unwrap();
        let end = b.block(&[int, int, int], origin()).unwrap();
        let values = constants.map(|c| append(&mut b, entry, int, Operation::Constant(c)));
        b.terminate(entry, Terminator::Br(edge(header, values[..4].to_vec())))
            .unwrap();
        let state = b.parameters(header).unwrap();
        let fresh = append(&mut b, header, int, Operation::Constant(constants[4]));
        let next = append(
            &mut b,
            header,
            int,
            Operation::Binary {
                op: BinaryOp::Add,
                lhs: state[0],
                rhs: values[5],
            },
        );
        let done = append(
            &mut b,
            header,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: state[0],
                rhs: values[6],
            },
        );
        let sources = [state[1], state[2], state[3], fresh];
        b.terminate(
            header,
            Terminator::CondBr {
                condition: done,
                yes: edge(end, state[1..].to_vec()),
                no: edge(
                    header,
                    vec![
                        next,
                        sources[choices[0]],
                        sources[choices[1]],
                        sources[choices[2]],
                    ],
                ),
            },
        )
        .unwrap();
        let result = b.parameters(end).unwrap();
        // Base-five encoding is injective for all triples of values 1..=4
        // and fits the process exit code without truncation.
        let second = append(
            &mut b,
            end,
            int,
            Operation::Binary {
                op: BinaryOp::Mul,
                lhs: result[1],
                rhs: values[7],
            },
        );
        let third = append(
            &mut b,
            end,
            int,
            Operation::Binary {
                op: BinaryOp::Mul,
                lhs: result[2],
                rhs: values[8],
            },
        );
        let sum = append(
            &mut b,
            end,
            int,
            Operation::Binary {
                op: BinaryOp::Add,
                lhs: result[0],
                rhs: second,
            },
        );
        let sum = append(
            &mut b,
            end,
            int,
            Operation::Binary {
                op: BinaryOp::Add,
                lhs: sum,
                rhs: third,
            },
        );
        b.terminate(end, ret(sum)).unwrap();
        assert_eq!(
            run(&m, f),
            expected[0] + 5 * expected[1] + 25 * expected[2],
            "mapping {choices:?}"
        );
    }
}

#[test]
fn loop_parallel_swap_and_edge_specific_copies() {
    for iterations in [0, 1, 2, 3, 10, 11] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let zero = m.constant(Constant::I32(0));
        let one = m.constant(Constant::I32(1));
        let a = m.constant(Constant::I32(17));
        let z = m.constant(Constant::I32(29));
        let limit = m.constant(Constant::I32(iterations));
        let f = function(&mut m, "swap", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let header = b.block(&[int, int, int], origin()).unwrap();
        let step = b.block(&[], origin()).unwrap();
        let end = b.block(&[int], origin()).unwrap();
        let zero = append(&mut b, entry, int, Operation::Constant(zero));
        let one = append(&mut b, entry, int, Operation::Constant(one));
        let a = append(&mut b, entry, int, Operation::Constant(a));
        let z = append(&mut b, entry, int, Operation::Constant(z));
        let limit = append(&mut b, entry, int, Operation::Constant(limit));
        b.terminate(entry, Terminator::Br(edge(header, vec![zero, a, z])))
            .unwrap();
        let state = b.parameters(header).unwrap();
        let done = append(
            &mut b,
            header,
            boolean,
            Operation::Compare {
                op: Comparison::Eq,
                lhs: state[0],
                rhs: limit,
            },
        );
        b.terminate(
            header,
            Terminator::CondBr {
                condition: done,
                yes: edge(end, vec![state[1]]),
                no: edge(step, vec![]),
            },
        )
        .unwrap();
        let next = append(
            &mut b,
            step,
            int,
            Operation::Binary {
                op: BinaryOp::Add,
                lhs: state[0],
                rhs: one,
            },
        );
        b.terminate(
            step,
            Terminator::Br(edge(header, vec![next, state[2], state[1]])),
        )
        .unwrap();
        let result = b.parameters(end).unwrap()[0];
        b.terminate(end, ret(result)).unwrap();
        assert_eq!(run(&m, f), if iterations % 2 == 0 { 17 } else { 29 });
    }
    // Both conditional edges target the same block with different arguments.
    for condition in [false, true] {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let boolean = m.intern_type(Type::Bool);
        let c = m.constant(Constant::Bool(condition));
        let yes = m.constant(Constant::I32(42));
        let no = m.constant(Constant::I32(73));
        let f = function(&mut m, "choose", vec![], int);
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let entry = b.block(&[], origin()).unwrap();
        let end = b.block(&[int], origin()).unwrap();
        let c = append(&mut b, entry, boolean, Operation::Constant(c));
        let yes = append(&mut b, entry, int, Operation::Constant(yes));
        let no = append(&mut b, entry, int, Operation::Constant(no));
        b.terminate(
            entry,
            Terminator::CondBr {
                condition: c,
                yes: edge(end, vec![yes]),
                no: edge(end, vec![no]),
            },
        )
        .unwrap();
        let result = b.parameters(end).unwrap()[0];
        b.terminate(end, ret(result)).unwrap();
        assert_eq!(run(&m, f), if condition { 42 } else { 73 });
    }
}

#[test]
fn adjacent_integer_results_preserve_order_width_and_additional_users() {
    for kind in [Type::I32, Type::I64] {
        let wide = kind == Type::I64;
        for usage in 0..4 {
            let mut m = Module::default();
            let ty = m.intern_type(kind.clone());
            let int = m.intern_type(Type::I32);
            let boolean = m.intern_type(Type::Bool);
            let start = if wide { i64::MAX } else { i64::from(i32::MAX) };
            let product = start.wrapping_mul(3);
            let difference = match usage {
                0 => product.wrapping_sub(97),
                1 => 97_i64.wrapping_sub(product),
                2 => 0,
                3 => product.wrapping_sub(97).wrapping_add(product),
                _ => unreachable!(),
            };
            let constants = [start, 3, 97, difference].map(|value| {
                m.constant(if wide {
                    Constant::I64(value)
                } else {
                    Constant::I32(value as i32)
                })
            });
            let zero = m.constant(Constant::I32(0));
            let one = m.constant(Constant::I32(1));
            let f = function(&mut m, "adjacent arithmetic", vec![], int);
            let mut b = FunctionBuilder::new(&mut m, f).unwrap();
            let entry = b.block(&[], origin()).unwrap();
            let next = b.block(&[], origin()).unwrap();
            let pass = b.block(&[], origin()).unwrap();
            let fail = b.block(&[], origin()).unwrap();
            let [start, factor, other, expected] =
                constants.map(|c| append(&mut b, entry, ty, Operation::Constant(c)));
            let product = append(
                &mut b,
                entry,
                ty,
                Operation::Binary {
                    op: BinaryOp::Mul,
                    lhs: start,
                    rhs: factor,
                },
            );
            let (lhs, rhs) = match usage {
                0 | 3 => (product, other),
                1 => (other, product),
                2 => (product, product),
                _ => unreachable!(),
            };
            let difference = append(
                &mut b,
                entry,
                ty,
                Operation::Binary {
                    op: BinaryOp::Sub,
                    lhs,
                    rhs,
                },
            );
            b.terminate(entry, Terminator::Br(edge(next, vec![])))
                .unwrap();
            let result = if usage == 3 {
                append(
                    &mut b,
                    next,
                    ty,
                    Operation::Binary {
                        op: BinaryOp::Add,
                        lhs: difference,
                        rhs: product,
                    },
                )
            } else {
                difference
            };
            let condition = append(
                &mut b,
                next,
                boolean,
                Operation::Compare {
                    op: Comparison::Eq,
                    lhs: result,
                    rhs: expected,
                },
            );
            b.terminate(
                next,
                Terminator::CondBr {
                    condition,
                    yes: edge(pass, vec![]),
                    no: edge(fail, vec![]),
                },
            )
            .unwrap();
            let code = append(&mut b, pass, int, Operation::Constant(zero));
            b.terminate(pass, ret(code)).unwrap();
            let code = append(&mut b, fail, int, Operation::Constant(one));
            b.terminate(fail, ret(code)).unwrap();
            assert_eq!(run(&m, f), 0, "{kind:?} use {usage}");
        }
    }
}
