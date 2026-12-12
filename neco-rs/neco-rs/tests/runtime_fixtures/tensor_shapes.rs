use super::support::*;
use std::fs;

#[test]
fn std_tensor_shape_boundaries_both_startups() {
    let mut body = String::new();
    for (args, expected) in [
        ([3, 7, 2, 21, 14, 6], true),
        ([1, 1, 1, 2, 2, 2], true),
        ([0, 7, 2, 21, 14, 6], false),
        ([-1, 7, 2, 21, 14, 6], false),
        ([3, 0, 2, 21, 14, 6], false),
        ([3, 7, -1, 21, 14, 6], false),
        ([3, 7, 2, 20, 14, 6], false),
        ([3, 7, 2, 21, 13, 6], false),
        ([3, 7, 2, 21, 14, 5], false),
        ([3, 7, 2, -1, 14, 6], false),
        ([2147483647, 1, 1, 2147483647, 1, 2147483647], true),
        ([2147483647, 2, 1, 2147483647, 2, 2147483647], false),
        ([1, 2, 2147483647, 2, 2147483647, 2147483647], false),
        ([46341, 1, 46341, 46341, 46341, 2147483647], false),
    ] {
        let args = args.map(|n| format!("{n}i32")).join(" ");
        body += &format!(
            "#if matmul_rhs_rows_f32_valid {args} {{ #if {} {{ #let _ <- IO::panic \"matmul\"; }}; }} #else {{ #if {expected} {{ #let _ <- IO::panic \"matmul\"; }}; }};\n",
            !expected
        );
    }
    for (args, expected) in [
        ([1, 2, 2, 2], true),
        ([3, 8, 72, 72], true),
        ([3, 8, 73, 73], true),
        ([0, 2, 2, 2], false),
        ([-1, 2, 2, 2], false),
        ([3, 0, 72, 72], false),
        ([3, -1, 72, 72], false),
        ([3, 8, 71, 72], false),
        ([3, 8, 72, 71], false),
        ([2147483647, 2, 2147483647, 2147483647], false),
        ([46341, 1, 2147483647, 2147483647], false),
        ([1, 2147483647, 2147483647, 2147483647], true),
    ] {
        let args = args.map(|n| format!("{n}i32")).join(" ");
        body += &format!(
            "#if causal_softmax_f32_valid {args} {{ #if {} {{ #let _ <- IO::panic \"softmax\"; }}; }} #else {{ #if {expected} {{ #let _ <- IO::panic \"softmax\"; }}; }};\n",
            !expected
        );
    }
    for mode in ["kernel-start", "libc-start"] {
        let dir = runtime_temp_dir("std-tensor-shapes");
        std::os::unix::fs::symlink(repo_root().join("std"), dir.join("std")).unwrap();
        fs::write(dir.join("neco-package.json"), format!(r#"{{"name":"tensor-shapes","native-link-mode":"{mode}","felis-bin-entrypoints":["main.fe"]}}"#)).unwrap();
        fs::write(dir.join("main.fe"), format!("#use std_tensor::shape::matmul_rhs_rows_f32_valid;\n#use std_tensor::shape::causal_softmax_f32_valid;\n#use std_core::io::IO;\n#entrypoint main;\n#fn main : () #with IO {{ {body} () }}")).unwrap();
        let result = run_fixture_output(&dir, "std-tensor-shapes");
        assert!(result.status.success(), "{mode}: {result:?}");
        assert!(result.stdout.is_empty() && result.stderr.is_empty());
        fs::remove_dir_all(dir).unwrap();
    }
}
