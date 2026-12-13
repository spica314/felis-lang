#[path = "runtime_fixtures/bf16.rs"]
mod bf16;
#[path = "runtime_fixtures/book.rs"]
mod book;
#[path = "runtime_fixtures/checked_integer.rs"]
mod checked_integer;
#[path = "runtime_fixtures/control_flow.rs"]
mod control_flow;
#[path = "runtime_fixtures/generic_rc.rs"]
mod generic_rc;
#[path = "runtime_fixtures/hello_http.rs"]
mod hello_http;
#[path = "runtime_fixtures/http_client.rs"]
mod http_client;
#[path = "runtime_fixtures/i64_bits.rs"]
mod i64_bits;
#[path = "runtime_fixtures/io.rs"]
mod io;
#[path = "runtime_fixtures/neco_sat_masks.rs"]
mod neco_sat_masks;
#[path = "runtime_fixtures/rc_array_owner_graphs.rs"]
mod rc_array_owner_graphs;
#[path = "runtime_fixtures/resolved_identities.rs"]
mod resolved_identities;
#[path = "runtime_fixtures/safetensors_checked.rs"]
mod safetensors_checked;
#[path = "runtime_fixtures/signed_numeric.rs"]
mod signed_numeric;
#[path = "runtime_fixtures/string_append.rs"]
mod string_append;
#[path = "runtime_fixtures/support.rs"]
mod support;
#[path = "runtime_fixtures/traits.rs"]
mod traits;
#[path = "runtime_fixtures/unsigned.rs"]
mod unsigned;
#[path = "runtime_fixtures/vec_reserve.rs"]
mod vec_reserve;
#[path = "runtime_fixtures/weight_lookup.rs"]
mod weight_lookup;
#[path = "runtime_fixtures/xorshift.rs"]
mod xorshift;

#[path = "runtime_fixtures/type_aliases.rs"]
mod type_aliases;

use std::fs;
use std::process::Command;
use support::*;

#[test]
fn compiles_and_runs_i32_ops_fixture() {
    let root = repo_root().join("tests/testcases/i32-ops");
    let status = run_fixture_status(&root, "i32-ops");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_libc_start_fixture() {
    let root = repo_root().join("tests/testcases/libc-start-hello");
    let output = run_fixture_output(&root, "libc-start-hello");
    assert!(output.status.success());
    assert_eq!(output.stdout, b"Hello from libc start\n");
}

#[test]
fn compiles_and_runs_panic_basic_fixture() {
    let root = repo_root().join("tests/testcases/panic-basic");
    let output = run_fixture_output(&root, "panic-basic");
    assert_eq!(output.status.code(), Some(101));
    assert!(output.stdout.is_empty());
    assert_eq!(output.stderr, b"panic-basic\n");
}

#[test]
fn libc_start_fixture_links_requested_shared_libraries() {
    let root = repo_root().join("tests/testcases/libc-start-hello");
    let output = compile_fixture(&root, "libc-start-hello");
    let dynamic = Command::new("readelf")
        .arg("-d")
        .arg(&output)
        .output()
        .expect("run readelf");
    cleanup_fixture_binary(&output);

    assert!(dynamic.status.success());
    let dynamic = String::from_utf8_lossy(&dynamic.stdout);
    assert!(dynamic.contains("Shared library: [libc.so.6]"));
    assert!(dynamic.contains("Shared library: [libm.so.6]"));
}

#[test]
fn libc_start_fixture_uses_generated_startup_and_dynamic_import() {
    let root = repo_root().join("tests/testcases/libc-start-hello");
    let output = compile_fixture(&root, "libc-start-hello");
    let inspection = Command::new("readelf")
        .args(["-W", "-h", "-l", "--dyn-syms"])
        .arg(&output)
        .output()
        .expect("run readelf");
    let bytes = fs::read(&output).unwrap();
    cleanup_fixture_binary(&output);
    assert!(inspection.status.success());
    let text = String::from_utf8_lossy(&inspection.stdout);
    let entry = readelf_entry_address(&text);
    assert!(text.contains("/lib64/ld-linux-x86-64.so.2"));
    assert!(text.contains("__libc_start_main"));
    // Resolve the entry through an executable PT_LOAD and check our startup prefix.
    let phoff = u64::from_le_bytes(bytes[32..40].try_into().unwrap()) as usize;
    let count = u16::from_le_bytes(bytes[56..58].try_into().unwrap()) as usize;
    let offset = (0..count)
        .find_map(|i| {
            let ph = &bytes[phoff + i * 56..phoff + (i + 1) * 56];
            let word = |n| u64::from_le_bytes(ph[n..n + 8].try_into().unwrap());
            let address = word(16);
            (u32::from_le_bytes(ph[..4].try_into().unwrap()) == 1
                && u32::from_le_bytes(ph[4..8].try_into().unwrap()) & 1 != 0
                && entry >= address
                && entry - address < word(32))
            .then(|| (word(8) + entry - address) as usize)
        })
        .expect("startup in executable load segment");
    assert_eq!(&bytes[offset..offset + 5], &[0x31, 0xed, 0x49, 0x89, 0xd1]);
}

#[test]
fn selected_binary_ignores_unselected_private_modules() {
    let root = repo_root().join("tests/testcases/multi-bin-private-modules");

    let server = run_fixture_status(&root, "server");
    assert_eq!(server.code(), Some(42));

    let tool = run_fixture_status(&root, "tool");
    assert_eq!(tool.code(), Some(7));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_cu_init_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-cu-init");
    let status = run_fixture_status(&root, "cuda-cu-init");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_cu_device_ctx_create_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-cu-device-ctx-create");
    let status = run_fixture_status(&root, "cuda-cu-device-ctx-create");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_module_load_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-module-load");
    let status = run_fixture_status(&root, "cuda-compile-ptx-module-load");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_arithmetic_module_load_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-arithmetic-module-load");
    let status = run_fixture_status(&root, "cuda-compile-ptx-arithmetic-module-load");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_f32_launch_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-f32-launch");
    let status = run_fixture_status(&root, "cuda-compile-ptx-f32-launch");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_render_launch_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-render-launch");
    let status = run_fixture_status(&root, "cuda-compile-ptx-render-launch");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_struct_module_load_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-struct-module-load");
    let status = run_fixture_status(&root, "cuda-compile-ptx-struct-module-load");
    assert_eq!(status.code(), Some(0));
}

#[test]
#[ignore = "requires a working CUDA device and libcuda.so.1 driver"]
fn compiles_and_runs_cuda_compile_ptx_special_registers_module_load_fixture() {
    if std::env::var_os("NECO_RS_TEST_CUDA").is_none() {
        return;
    }

    let root = repo_root().join("tests/testcases/cuda-compile-ptx-special-registers-module-load");
    let status = run_fixture_status(&root, "cuda-compile-ptx-special-registers-module-load");
    assert_eq!(status.code(), Some(0));
}

#[test]
fn compiles_and_runs_compile_ptx_function_call_fixture() {
    let root = repo_root().join("tests/testcases/compile-ptx-function-call");
    let status = run_fixture_status(&root, "compile-ptx-function-call");
    assert_eq!(status.code(), Some(0));
}

#[test]
fn compiles_and_runs_neco_sat_test_binaries() {
    let root = repo_root().join("projects/neco-sat");
    assert_eq!(run_neco_test(&root), 0);
}

#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
#[test]
fn compiles_and_runs_finite_model_checking_tests() {
    use std::os::unix::fs::symlink;

    let root = repo_root().join("projects/finite-model-checking");
    let temp = runtime_temp_dir("finite-model-checking");
    symlink(repo_root().join("std"), temp.join("std")).unwrap();
    fs::copy(root.join("neco-package.json"), temp.join("neco-package.json")).unwrap();
    for member in ["finite-model", "mutex-example", "queue-example", "counter-example"] {
        let source = root.join(member);
        let destination = temp.join(member);
        fs::create_dir(&destination).unwrap();
        fs::copy(
            source.join("neco-package.json"),
            destination.join("neco-package.json"),
        )
        .unwrap();
        symlink(source.join("src"), destination.join("src")).unwrap();
    }
    let result = neco_rs::run_cli(vec![
        "neco-rs".into(),
        "test".into(),
        temp.display().to_string(),
    ]);
    let mutex_emitted = temp.join("mutex-example/.neco/test/check-test").is_file();
    let queue_emitted = temp.join("queue-example/.neco/test/queue-test").is_file();
    let counter_emitted = temp
        .join("counter-example/.neco/test/counter-test")
        .is_file();
    fs::remove_dir_all(temp).unwrap();
    assert_eq!(result.expect("run finite-model tests"), 0);
    assert!(
        mutex_emitted && queue_emitted && counter_emitted,
        "all finite-model examples must be selected"
    );
}

#[test]
fn compiles_and_runs_neco_sat_main_with_dimacs_file_input() {
    let root = repo_root().join("projects/neco-sat");
    let input = fs::read(root.join("fixtures/sat.cnf")).expect("read DIMACS fixture");

    let output = run_fixture_with_input(&root, "neco-sat-main", &input);
    assert_eq!(output.status.code(), Some(10));
    assert_eq!(output.stdout, b"SAT\n");
    assert!(output.stderr.is_empty());
}

fn readelf_entry_address(output: &str) -> u64 {
    output
        .lines()
        .find_map(|line| {
            line.trim()
                .strip_prefix("Entry point address:")
                .and_then(|value| {
                    u64::from_str_radix(value.trim().trim_start_matches("0x"), 16).ok()
                })
        })
        .expect("readelf entry address")
}

#[test]
fn compiles_and_runs_f32_ops_fixture() {
    let root = repo_root().join("tests/testcases/f32-ops");
    let status = run_fixture_status(&root, "f32-ops");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_function_generics_fixture() {
    let root = repo_root().join("tests/testcases/function-generics");
    let status = run_fixture_status(&root, "function-generics");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_vec_generic_get_fixture() {
    let root = repo_root().join("tests/testcases/vec-generic-get");
    let status = run_fixture_status(&root, "vec-generic-get");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_vec_generic_push_fixture() {
    let root = repo_root().join("tests/testcases/vec-generic-push");
    let status = run_fixture_status(&root, "vec-generic-push");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn invalid_public_vec_length_traps_before_use() {
    let root = repo_root().join("tests/testcases/vec-invalid-length");
    let status = run_fixture_status(&root, "vec-invalid-length");
    assert!(!status.success(), "invalid length must trap");
}

#[test]
fn vec_copy_into_insufficient_capacity_traps() {
    let root = repo_root().join("tests/testcases/vec-copy-capacity");
    let status = run_fixture_status(&root, "vec-copy-capacity");
    assert!(!status.success(), "insufficient capacity must trap");
}

#[test]
fn vec_copy_into_preserves_scalar_values() {
    let root = repo_root().join("tests/testcases/vec-copy-into");
    let status = run_fixture_status(&root, "vec-copy-into");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_generics_some_fixture() {
    let root = repo_root().join("tests/testcases/type-generics");
    let status = run_fixture_status(&root, "type-generics-some");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_generics_none_fixture() {
    let root = repo_root().join("tests/testcases/type-generics");
    let status = run_fixture_status(&root, "type-generics-none");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_generics_ok_fixture() {
    let root = repo_root().join("tests/testcases/type-generics");
    let status = run_fixture_status(&root, "type-generics-ok");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_generics_err_fixture() {
    let root = repo_root().join("tests/testcases/type-generics");
    let status = run_fixture_status(&root, "type-generics-err");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_option_some_fixture() {
    let root = repo_root().join("tests/testcases/std-option-result");
    let status = run_fixture_status(&root, "std-option-some");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_option_none_fixture() {
    let root = repo_root().join("tests/testcases/std-option-result");
    let status = run_fixture_status(&root, "std-option-none");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_result_ok_fixture() {
    let root = repo_root().join("tests/testcases/std-option-result");
    let status = run_fixture_status(&root, "std-result-ok");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_result_err_fixture() {
    let root = repo_root().join("tests/testcases/std-option-result");
    let status = run_fixture_status(&root, "std-result-err");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_json_fixture() {
    let root = repo_root().join("tests/testcases/std-json");
    for name in [
        "std-json-1",
        "std-json-2",
        "std-json-3",
        "std-json-4",
        "std-json-5",
        "std-json-6",
        "std-json-7",
    ] {
        let status = run_fixture_status(&root, name);
        assert_eq!(status.code(), Some(251), "{name} failed: {status}");
    }
}

#[test]
fn compiles_and_runs_std_json_boundary_fixture() {
    let root = repo_root().join("tests/testcases/std-json");
    let status = run_fixture_status(&root, "std-json-8");
    assert_eq!(status.code(), Some(251));
}

#[test]
fn compiles_and_runs_std_json_input_limit_fixture() {
    let root = repo_root().join("tests/testcases/std-json");
    let status = run_fixture_status(&root, "std-json-9");
    assert_eq!(status.code(), Some(251));
}

#[test]
fn compiles_and_runs_std_json_value_limit_fixture() {
    let root = repo_root().join("tests/testcases/std-json");
    let status = run_fixture_status(&root, "std-json-10");
    assert_eq!(status.code(), Some(251));
}

#[test]
fn compiles_and_runs_std_json_string_budget_fixture() {
    let root = repo_root().join("tests/testcases/std-json");
    let status = run_fixture_status(&root, "std-json-11");
    assert_eq!(status.code(), Some(251));
}

#[test]
fn compiles_and_runs_i64_ops_fixture() {
    let root = repo_root().join("tests/testcases/i64-ops");
    let status = run_fixture_status(&root, "i64-ops");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_negative_i64_literal_fixture() {
    let root = repo_root().join("tests/testcases/negative-i64-literal");
    let status = run_fixture_status(&root, "negative-i64-literal");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_i64_reference_annotation_fixture() {
    let root = repo_root().join("tests/testcases/i64-reference-annotation");
    let status = run_fixture_status(&root, "i64-reference-annotation");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_i64_array_fixture() {
    let root = repo_root().join("tests/testcases/i64-array");
    let status = run_fixture_status(&root, "i64-array");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_u8_ops_fixture() {
    let root = repo_root().join("tests/testcases/u8-ops");
    let status = run_fixture_status(&root, "u8-ops");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_u8_reference_set_fixture() {
    let root = repo_root().join("tests/testcases/primitive-reference-values");
    let status = run_fixture_status(&root, "u8-ref-set");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_bool_reference_set_fixture() {
    let root = repo_root().join("tests/testcases/primitive-reference-values");
    let status = run_fixture_status(&root, "bool-ref-set");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_primitive_conversions_fixture() {
    let root = repo_root().join("tests/testcases/primitive-conversions");
    let status = run_fixture_status(&root, "primitive-conversions");
    assert_eq!(status.code(), Some(112));
}

#[test]
fn compiles_and_runs_bool_basic_fixture() {
    let root = repo_root().join("tests/testcases/bool-basic");
    let status = run_fixture_status(&root, "bool-basic");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_exit_0_fixture() {
    let root = repo_root().join("tests/testcases/exit-0");
    let status = run_fixture_status(&root, "exit-0");
    assert_eq!(status.code(), Some(0));
}

#[test]
fn compiles_and_runs_nested_user_call_argument_fixture() {
    let root = repo_root().join("tests/testcases/compiler-expression-limits");
    let status = run_fixture_status(&root, "nested-user-call-argument");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_nested_conversion_argument_fixture() {
    let root = repo_root().join("tests/testcases/compiler-expression-limits");
    let status = run_fixture_status(&root, "nested-conversion-argument");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_equality_true_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "enum-eq-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_equality_false_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "enum-eq-false");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_payload_equality_true_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "enum-payload-eq-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_payload_equality_false_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "enum-payload-eq-false");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_equality_true_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "struct-eq-true");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_equality_false_fixture() {
    let root = repo_root().join("tests/testcases/equality-basic");
    let status = run_fixture_status(&root, "struct-eq-false");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_array_basic_fixture() {
    let root = repo_root().join("tests/testcases/array-basic");
    let status = run_fixture_status(&root, "array-basic");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_array_type_annotation_fixture() {
    let root = repo_root().join("tests/testcases/array-type-annotation");
    let status = run_fixture_status(&root, "array-type-annotation");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_vec_type_annotation_fixture() {
    let root = repo_root().join("tests/testcases/vec-type-annotation");
    let status = run_fixture_status(&root, "vec-type-annotation");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_vec_u8_helpers_fixture() {
    let root = repo_root().join("tests/testcases/vec-u8-helpers");
    let status = run_fixture_status(&root, "vec-u8-helpers");
    assert_eq!(status.code(), Some(99));
}

#[test]
fn compiles_and_runs_arrayvl_len_fixture() {
    let root = repo_root().join("tests/testcases/arrayvl-len");
    let status = run_fixture_status(&root, "arrayvl-len");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_string_basic_fixture() {
    let root = repo_root().join("tests/testcases/string-basic");
    let status = run_fixture_status(&root, "string-basic");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_array_byte_scan_fixture() {
    let root = repo_root().join("tests/testcases/array-byte-scan");
    let status = run_fixture_status(&root, "array-byte-scan");
    assert_eq!(status.code(), Some(3));
}

#[test]
fn compiles_and_runs_workspace_runtime_dependency_fixture() {
    let root = repo_root().join("tests/testcases/workspace-runtime-dependency/workspace-app");
    let status = run_fixture_status(&root, "workspace-runtime-dependency");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_workspace_type_dependency_fixture() {
    let root = repo_root().join("tests/testcases/workspace-type-dependency/workspace-app");
    let status = run_fixture_status(&root, "workspace-type-dependency");
    assert_eq!(status.code(), Some(101));
}

#[test]
fn compiles_and_runs_i32_reference_annotation_fixture() {
    let root = repo_root().join("tests/testcases/i32-reference-annotation");
    let status = run_fixture_status(&root, "i32-reference-annotation");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_reference_builtins_fixture() {
    let root = repo_root().join("tests/testcases/reference-builtins");
    let status = run_fixture_status(&root, "reference-builtins");
    assert_eq!(status.code(), Some(82));
}

#[test]
fn rejects_shared_primitive_ref_set_fixture() {
    let root = repo_root().join("tests/testcases/primitive-reference-mutability");
    let error = compile_fixture_error(&root, "shared-ref-set");
    assert!(error.contains("`#letref` has been removed"));
}

#[test]
fn rejects_struct_ref_set_replacement_type_mismatch_fixture() {
    let root = repo_root().join("tests/testcases/ref-set-validation");
    let error = compile_fixture_error(&root, "struct-replacement-type-mismatch");
    assert!(error.contains("expected Span, got Point"), "{error}");
}

#[test]
fn rejects_constructor_ref_set_replacement_type_mismatch_fixture() {
    let root = repo_root().join("tests/testcases/ref-set-validation");
    let error = compile_fixture_error(&root, "constructor-replacement-type-mismatch");
    assert!(
        error.contains("expected LocalOption, got LocalResult"),
        "{error}"
    );
}

#[test]
fn rejects_shared_primitive_reference_exclusive_parameter_fixture() {
    let root = repo_root().join("tests/testcases/primitive-reference-mutability");
    let error = compile_fixture_error(&root, "shared-ref-exclusive-parameter");
    assert!(error.contains("`#letref` has been removed"), "{error}");
}

#[test]
fn rejects_entrypoint_parameter_fixture() {
    let root = repo_root().join("tests/testcases/entrypoint-validation");
    let error = compile_fixture_error(&root, "entrypoint-parameter");
    assert!(error.contains("entrypoint `main` must not declare parameters"));
}

#[test]
fn rejects_entrypoint_non_unit_result_fixture() {
    let root = repo_root().join("tests/testcases/entrypoint-validation");
    let error = compile_fixture_error(&root, "entrypoint-non-unit-result");
    assert!(error.contains("entrypoint `main` must declare result type `()`"));
}

#[test]
fn rejects_multiple_entrypoints_fixture() {
    let root = repo_root().join("tests/testcases/entrypoint-validation");
    let error = compile_fixture_error(&root, "multiple-entrypoints");
    assert!(error.contains("multiple #entrypoint declarations are not supported: main, fallback"));
}

#[test]
fn rejects_unknown_type_modifier_fixture() {
    let root = repo_root().join("tests/testcases/modifier-validation");
    let error = compile_fixture_error(&root, "unknown-type-modifier");
    assert!(error.contains("unknown type modifier `refcounted` on `Token`"));
}

#[test]
fn rejects_unknown_struct_modifier_fixture() {
    let root = repo_root().join("tests/testcases/modifier-validation");
    let error = compile_fixture_error(&root, "unknown-struct-modifier");
    assert!(error.contains("unknown struct modifier `refcounted` on `Point`"));
}

#[test]
fn rejects_unknown_function_effect_fixture() {
    let root = repo_root().join("tests/testcases/effect-validation");
    let error = compile_fixture_error(&root, "unknown-function-effect");
    assert!(error.contains("function `helper` effect must be `IO`"));
}

#[test]
fn rejects_effectful_call_bound_with_equals_fixture() {
    let root = repo_root().join("tests/testcases/effect-validation");
    let error = compile_fixture_error(&root, "effectful-call-equals");
    assert!(
        error.contains("IO expression must be bound with <-"),
        "{error}"
    );
}

#[test]
fn rejects_effectful_reference_helper_bound_with_equals_fixture() {
    let root = repo_root().join("tests/testcases/effect-validation");
    let error = compile_fixture_error(&root, "effectful-reference-helper-equals");
    assert!(
        error.contains("IO expression must be bound with <-"),
        "{error}"
    );
}

#[test]
fn rejects_effectful_array_helper_bound_with_equals_fixture() {
    let root = repo_root().join("tests/testcases/effect-validation");
    let error = compile_fixture_error(&root, "effectful-array-helper-equals");
    assert!(
        error.contains("IO expression must be bound with <-"),
        "{error}"
    );
}

#[test]
fn rejects_invalid_struct_kind_fixture() {
    let root = repo_root().join("tests/testcases/type-kind-validation");
    let error = compile_fixture_error(&root, "invalid-struct-kind");
    assert!(error.contains("struct `Point` kind must end in `Type[0]`"));
}

#[test]
fn rejects_invalid_type_kind_fixture() {
    let root = repo_root().join("tests/testcases/type-kind-validation");
    let error = compile_fixture_error(&root, "invalid-type-kind");
    assert!(error.contains("type `Value` kind must end in `Type[0]`"));
}

#[test]
fn rejects_invalid_constructor_result_type_fixture() {
    let root = repo_root().join("tests/testcases/constructor-validation");
    let error = compile_fixture_error(&root, "invalid-constructor-result-type");
    assert!(error.contains("constructor `single` result type must be `Value`"));
}

#[test]
fn rejects_struct_and_type_name_collision_fixture() {
    let root = repo_root().join("tests/testcases/type-name-collision");
    let error = compile_fixture_error(&root, "type-name-collision");
    assert!(error.contains("type name `Token` is already used by an algebraic type"));
}

#[test]
fn rejects_duplicate_pure_function_parameters_fixture() {
    let root = repo_root().join("tests/testcases/parameter-validation");
    let error = compile_fixture_error(&root, "duplicate-pure-function-parameters");
    assert!(error.contains("duplicate parameter `value` in function `pick`"));
}

#[test]
fn rejects_duplicate_io_function_parameters_fixture() {
    let root = repo_root().join("tests/testcases/parameter-validation");
    let error = compile_fixture_error(&root, "duplicate-io-function-parameters");
    assert!(error.contains("duplicate parameter `value` in function `write_value`"));
}

#[test]
fn rejects_duplicate_constructor_parameters_fixture() {
    let root = repo_root().join("tests/testcases/parameter-validation");
    let error = compile_fixture_error(&root, "duplicate-constructor-parameters");
    assert!(error.contains("duplicate parameter `value` in constructor `pair`"));
}

#[test]
fn rejects_pure_function_local_let_type_mismatch_fixture() {
    let root = repo_root().join("tests/testcases/local-let-validation");
    let error = compile_fixture_error(&root, "pure-let-type-mismatch");
    assert!(error.contains("expected bool"), "{error}");
}

#[test]
fn rejects_statement_after_break_fixture() {
    let root = repo_root().join("tests/testcases/loop-control-validation");
    let error = compile_fixture_error(&root, "statement-after-break");
    assert!(error.contains("statements after loop control are not supported"));
}

#[test]
fn rejects_statement_after_continue_fixture() {
    let root = repo_root().join("tests/testcases/loop-control-validation");
    let error = compile_fixture_error(&root, "statement-after-continue");
    assert!(error.contains("statements after loop control are not supported"));
}

#[test]
fn rejects_if_tail_expression_fixture() {
    let root = repo_root().join("tests/testcases/control-flow-tail-validation");
    let error = compile_fixture_error(&root, "if-tail-expression");
    assert!(error.contains("expected ()"), "{error}");
}

#[test]
fn rejects_else_tail_expression_fixture() {
    let root = repo_root().join("tests/testcases/control-flow-tail-validation");
    let error = compile_fixture_error(&root, "else-tail-expression");
    assert!(error.contains("expected i32"), "{error}");
}

#[test]
fn rejects_loop_tail_expression_fixture() {
    let root = repo_root().join("tests/testcases/control-flow-tail-validation");
    let error = compile_fixture_error(&root, "loop-tail-expression");
    assert!(error.contains("tail expressions in `#loop` statement blocks are not supported"));
}

#[test]
fn rejects_statement_after_exit_in_if_fixture() {
    let root = repo_root().join("tests/testcases/exit-control-validation");
    let error = compile_fixture_error(&root, "statement-after-exit-in-if");
    assert!(
        error.contains("statements after `IO::sys_exit` are not supported"),
        "{error}"
    );
}

#[test]
fn rejects_statement_after_exit_in_else_fixture() {
    let root = repo_root().join("tests/testcases/exit-control-validation");
    let error = compile_fixture_error(&root, "statement-after-exit-in-else");
    assert!(error.contains("statements after `IO::sys_exit` are not supported"));
}

#[test]
fn rejects_statement_after_exit_in_loop_fixture() {
    let root = repo_root().join("tests/testcases/exit-control-validation");
    let error = compile_fixture_error(&root, "statement-after-exit-in-loop");
    assert!(error.contains("statements after `IO::sys_exit` are not supported"));
}

#[test]
fn rejects_statement_after_exit_in_block_fixture() {
    let root = repo_root().join("tests/testcases/exit-control-validation");
    let error = compile_fixture_error(&root, "statement-after-exit-in-block");
    assert!(error.contains("statements after `IO::sys_exit` are not supported"));
}

#[test]
fn compiles_and_runs_partial_exit_match_fixture() {
    let root = repo_root().join("tests/testcases/exit-control-validation");
    let status = run_fixture_status(&root, "statement-after-exit-in-match");
    assert_eq!(status.code(), Some(1));
}

#[test]
fn rejects_unknown_applied_type_annotation_fixture() {
    let root = repo_root().join("tests/testcases/type-application-validation");
    let error = compile_fixture_error(&root, "unknown-applied-type");
    assert!(error.contains("expected (Missing i32), got i32"), "{error}");
}

#[test]
fn rejects_qualified_i32_primitive_fixture() {
    let root = repo_root().join("tests/testcases/qualified-builtin-validation");
    let error = compile_fixture_error(&root, "qualified-i32-primitive");
    assert!(error.contains("unavailable in owned unit"), "got {error}");
}

#[test]
fn rejects_qualified_bool_comparison_fixture() {
    let root = repo_root().join("tests/testcases/qualified-builtin-validation");
    let error = compile_fixture_error(&root, "qualified-bool-comparison");
    assert!(error.contains("unavailable in owned unit"), "got {error}");
}

#[test]
fn rejects_qualified_array_type_fixture() {
    let root = repo_root().join("tests/testcases/qualified-builtin-validation");
    let error = compile_fixture_error(&root, "qualified-array-type");
    assert!(error.contains("unavailable in owned unit"), "got {error}");
}

#[test]
fn rejects_type_universe_variable_annotation_fixture() {
    let root = repo_root().join("tests/testcases/type-application-validation");
    let error = compile_fixture_error(&root, "type-universe-variable");
    assert!(
        error.contains("Type requires one nonnegative universe level"),
        "{error}"
    );
}

#[test]
fn compiles_and_runs_f32_function_reference_slot_fixture() {
    let root = repo_root().join("tests/testcases/f32-reference-slots");
    let status = run_fixture_status(&root, "f32-function-reference-slot");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_f32_block_reference_slot_fixture() {
    let root = repo_root().join("tests/testcases/f32-reference-slots");
    let status = run_fixture_status(&root, "f32-block-reference-slot");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_fn_reference_annotation_fixture() {
    let root = repo_root().join("tests/testcases/fn-reference-annotation");
    let status = run_fixture_status(&root, "fn-reference-annotation");
    assert_eq!(status.code(), Some(43));
}

#[test]
fn compiles_and_runs_fn_return_fixture() {
    let root = repo_root().join("tests/testcases/fn-return");
    let status = run_fixture_status(&root, "fn-return");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_fn_cli_arg_reference_fixture() {
    let root = repo_root().join("tests/testcases/fn-cli-arg-reference");
    let (output, mut child) = compile_and_spawn_fixture(&root, "fn-cli-arg-reference", |command| {
        command.arg("15");
    });
    let run = child.wait().expect("collect child status");
    cleanup_fixture_binary(&output);
    assert_eq!(run.code(), Some(102));
}

#[test]
fn compiles_and_runs_u8_array_hello_world_fixture() {
    let root = repo_root().join("tests/testcases/u8-array-hello-world");
    let run = run_fixture_output(&root, "u8-array-hello-world");
    assert_eq!(run.status.code(), Some(0));
    assert_eq!(run.stdout, b"hello, world\n");
    assert!(run.stderr.is_empty());
}

#[test]
fn compiles_and_runs_hex_literals_fixture() {
    let root = repo_root().join("tests/testcases/hex-literals");
    let run = run_fixture_output(&root, "hex-literals");
    assert_eq!(run.status.code(), Some(0));
    assert_eq!(run.stdout, b"A\n");
    assert!(run.stderr.is_empty());
}

#[test]
fn compiles_and_runs_signed_hex_literals_fixture() {
    let root = repo_root().join("tests/testcases/signed-hex-literals");
    let status = run_fixture_status(&root, "signed-hex-literals");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_comments_basic_fixture() {
    let root = repo_root().join("tests/testcases/comments-basic");
    let run = run_fixture_output(&root, "comments-basic");
    assert_eq!(run.status.code(), Some(0));
    assert_eq!(run.stdout, b"Hello, world!\n");
    assert!(run.stderr.is_empty());
}

#[test]
fn compiles_and_runs_enum_match_basic_fixture() {
    let root = repo_root().join("tests/testcases/enum-match-basic");
    let status = run_fixture_status(&root, "enum-match-basic");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_declaration_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-declaration");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_field_access_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-field-access");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_nested_field_access_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-nested-field-access");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_rc_field_access_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-rc-field-access");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_reference_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_mut_reference_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-mut-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_mut_reference_block_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-mut-reference-block");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_mut_reference_if_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-mut-reference-if");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_mut_reference_loop_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-mut-reference-loop");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_rc_reference_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-rc-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_struct_rc_mut_reference_fixture() {
    let root = repo_root().join("tests/testcases/struct-basic");
    let status = run_fixture_status(&root, "struct-rc-mut-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_match_payload_single_fixture() {
    let root = repo_root().join("tests/testcases/enum-match-payload");
    let status = run_fixture_status(&root, "enum-match-payload-single");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_match_payload_pair_fixture() {
    let root = repo_root().join("tests/testcases/enum-match-payload");
    let status = run_fixture_status(&root, "enum-match-payload-pair");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_enum_match_string_fixture() {
    let root = repo_root().join("tests/testcases/enum-match-string");
    let status = run_fixture_status(&root, "enum-match-string");
    assert_eq!(status.code(), Some(65));
}

#[test]
fn compiles_and_runs_enum_match_struct_string_fixture() {
    let root = repo_root().join("tests/testcases/enum-match-struct-string");
    let status = run_fixture_status(&root, "enum-match-struct-string");
    assert_eq!(status.code(), Some(65));
}

#[test]
fn compiles_and_runs_type_rc_match_single_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-single");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_match_reference_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-match-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_pair_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-pair");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_list_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-list");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_reference_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_mut_reference_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-mut-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_mut_rc_reference_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-mut-rc-reference");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_match_ref_updated_recursive_stack_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-ref-updated-recursive-stack");
    assert_eq!(status.code(), Some(4));
}

#[test]
fn compiles_and_runs_type_rc_match_fn_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-match");
    let status = run_fixture_status(&root, "type-rc-match-fn");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_type_rc_parser_basic_fixture() {
    let root = repo_root().join("tests/testcases/type-rc-parser-basic");
    let status = run_fixture_status(&root, "type-rc-parser-basic");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_loop_values_fixture() {
    let root = repo_root().join("tests/testcases/loop-values");
    let status = run_fixture_status(&root, "sum");
    assert_eq!(status.code(), Some(3));
}

#[test]
fn compiles_and_runs_borrow_reduction_arrays() {
    let root = repo_root().join("tests/testcases/borrow-reduction-arrays");
    assert_eq!(
        run_fixture_status(&root, "borrow-reduction-arrays").code(),
        Some(38)
    );
}

#[test]
fn neco_sat_dimacs_boundaries() {
    let root = repo_root().join("projects/neco-sat");
    let cases = [
        (
            "first mask",
            "p cnf 2 2\n-1 0\n-2 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "last mask",
            "p cnf 2 2\n1 0\n2 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "contradictory unit clauses",
            "p cnf 1 2\n1 0\n-1 0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "reversed contradictory units",
            "p cnf 1 2\n-1 0\n1 0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "mixed signs",
            "p cnf 2 3\n1 -2 0\n-1 2 0\n-1 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "variable boundary",
            "p cnf 12 1\n-12 0\n".to_string(),
            10,
            "SAT\n",
        ),
        (
            "clause boundary",
            format!("p cnf 1 256\n{}", "-1 0\n".repeat(256)),
            10,
            "SAT\n",
        ),
        (
            "literal boundary",
            format!("p cnf 1 1\n{}0\n", "-1 ".repeat(2048)),
            10,
            "SAT\n",
        ),
        ("empty clause", "p cnf 0 1\n0\n".to_string(), 20, "UNSAT\n"),
        ("no clauses", "p cnf 0 0\n".to_string(), 10, "SAT\n"),
        (
            "comments and spaces",
            "c before\n \tp cnf 2 2\r\n c body\n\t-1 0\r\n2 0".to_string(),
            10,
            "SAT\n",
        ),
        (
            "vertical tab preserves permissive clause handling",
            "p cnf 0 1\n\u{000b}0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        (
            "form feed preserves permissive clause handling",
            "p cnf 0 1\n\u{000c}0\n".to_string(),
            20,
            "UNSAT\n",
        ),
        ("bare sign", "p cnf 0 0\n-".to_string(), 10, "SAT\n"),
        (
            "unterminated literal",
            "p cnf 1 1\n1".to_string(),
            10,
            "SAT\n",
        ),
        ("missing header", "".to_string(), 2, "ERROR\n"),
        (
            "variable limit",
            "p cnf 13 1\n13 0\n".to_string(),
            2,
            "ERROR\n",
        ),
        (
            "clause limit",
            format!("p cnf 0 257\n{}", "0\n".repeat(257)),
            2,
            "ERROR\n",
        ),
        (
            "literal limit",
            format!("p cnf 1 1\n{}0\n", "1 ".repeat(2049)),
            2,
            "ERROR\n",
        ),
    ];
    for (name, input, code, stdout) in cases {
        // Regular files make parser boundary cases independent of pipe scheduling.
        let dir = runtime_temp_dir("neco-sat-input");
        let input_path = dir.join("input.cnf");
        fs::write(&input_path, input).expect("write DIMACS input");
        let (binary, child) = compile_and_spawn_fixture(&root, "neco-sat-boundaries", |command| {
            command
                .stdin(fs::File::open(&input_path).expect("open DIMACS input"))
                .stdout(std::process::Stdio::piped())
                .stderr(std::process::Stdio::piped());
        });
        let output = child.wait_with_output().expect("run DIMACS input");
        cleanup_fixture_binary(&binary);
        fs::remove_dir_all(dir).expect("cleanup DIMACS input");
        assert_eq!(output.status.code(), Some(code), "{name}");
        assert_eq!(output.stdout, stdout.as_bytes(), "{name}");
        assert!(output.stderr.is_empty(), "{name}");
    }
}

#[test]
fn fixed_array_value_ownership_fixture_runs() {
    let root = repo_root().join("tests/testcases/borrow-reduction-fixed-array");
    assert_eq!(
        run_fixture_status(&root, "borrow-reduction-fixed-array").code(),
        Some(38)
    );
}

#[test]
fn compiles_and_runs_std_safetensors_index_fixture() {
    let root = repo_root().join("tests/testcases/std-safetensors-index");
    let status = run_fixture_status(&root, "std-safetensors-index");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_f32_le_fixture() {
    let root = repo_root().join("tests/testcases/std-f32-le");
    let status = run_fixture_status(&root, "std-f32-le");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_safetensors_payload_fixture() {
    use std::fs;
    let root = repo_root().join("tests/testcases/std-safetensors-payload");
    let dir = runtime_temp_dir("std-safetensors-payload");
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"empty":{"dtype":"F32","shape":[0],"data_offsets":[12,12]},"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    bytes.extend_from_slice(&1.0f32.to_le_bytes());
    bytes.extend_from_slice(&(-2.5f32).to_le_bytes());
    bytes.extend_from_slice(&3.0f32.to_le_bytes());
    fs::write(dir.join("fixture.safetensors"), bytes).unwrap();
    let run = run_fixture_output_in_dir(&root, "std-safetensors-payload", &dir);
    fs::remove_dir_all(dir).unwrap();
    assert_eq!(run.status.code(), Some(42));
}

#[test]
fn std_safetensors_payload_accepts_short_fifo_reads() {
    use std::io::Write;
    use std::time::Duration;

    let root = repo_root().join("tests/testcases/std-safetensors-short-read");
    let binary = compile_fixture(&root, "std-safetensors-short-read");
    let dir = runtime_temp_dir("std-safetensors-short-read");
    let pipe = dir.join("fixture.safetensors");
    assert!(
        Command::new("mkfifo")
            .arg(&pipe)
            .status()
            .unwrap()
            .success()
    );
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    bytes.extend_from_slice(&1.0f32.to_le_bytes());
    bytes.extend_from_slice(&(-2.5f32).to_le_bytes());
    bytes.extend_from_slice(&3.0f32.to_le_bytes());
    let mut child = Command::new(&binary).current_dir(&dir).spawn().unwrap();
    let writer = std::thread::spawn(move || {
        let mut pipe = fs::OpenOptions::new().write(true).open(pipe).unwrap();
        for byte in bytes {
            pipe.write_all(&[byte]).unwrap();
            std::thread::sleep(Duration::from_millis(1));
        }
    });
    assert_eq!(child.wait().unwrap().code(), Some(42));
    writer.join().unwrap();
    fs::remove_dir_all(dir).unwrap();
    fs::remove_file(&binary).unwrap();
    fs::remove_dir(binary.parent().unwrap()).unwrap();
}

#[test]
fn std_safetensors_payload_rejects_short_and_trailing_files() {
    let root = repo_root().join("tests/testcases/std-safetensors-payload");
    let binary = compile_fixture(&root, "std-safetensors-payload");
    let dir = runtime_temp_dir("std-safetensors-payload-errors");
    let header = br#"{"a":{"dtype":"F32","shape":[2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    bytes.extend_from_slice(&1.0f32.to_le_bytes());
    for bad in [bytes.clone(), {
        let mut extra = bytes.clone();
        extra.extend_from_slice(&2.0f32.to_le_bytes());
        extra.push(0);
        extra
    }] {
        fs::write(dir.join("fixture.safetensors"), bad).unwrap();
        let status = Command::new(&binary).current_dir(&dir).status().unwrap();
        assert_eq!(status.code(), Some(1));
    }
    fs::remove_dir_all(dir).unwrap();
    fs::remove_file(&binary).unwrap();
    fs::remove_dir(binary.parent().unwrap()).unwrap();
}

#[test]
fn compiles_and_runs_std_ascii_fixture() {
    let root = repo_root().join("tests/testcases/std-ascii");
    let status = run_fixture_status(&root, "std-ascii");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn compiles_and_runs_std_json_whitespace_fixture() {
    let root = repo_root().join("tests/testcases/std-json-whitespace");
    let status = run_fixture_status(&root, "std-json-whitespace");
    assert_eq!(status.code(), Some(42));
}

#[test]
fn std_safetensors_batch_reads_and_rejects_incomplete_payload() {
    let root = repo_root().join("tests/testcases/std-safetensors-batch");
    let binary = compile_fixture(&root, "std-safetensors-batch");
    let dir = runtime_temp_dir("std-safetensors-batch");
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"empty":{"dtype":"F32","shape":[0],"data_offsets":[12,12]},"a":{"dtype":"F32","shape":[1,2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    for value in [1.0f32, -2.5, 3.0] {
        bytes.extend_from_slice(&value.to_le_bytes());
    }
    for (input, expected) in [
        (bytes.clone(), 42),
        (bytes[..bytes.len() - 1].to_vec(), 61),
        (
            {
                let mut b = bytes.clone();
                b.push(0);
                b
            },
            62,
        ),
    ] {
        fs::write(dir.join("fixture.safetensors"), input).unwrap();
        assert_eq!(
            Command::new(&binary)
                .current_dir(&dir)
                .status()
                .unwrap()
                .code(),
            Some(expected)
        );
    }
    // Skip an unselected region larger than scratch, with selected ranges listed
    // in a different order from both their offsets and the requested names.
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[4108,4112]},"empty":{"dtype":"F32","shape":[0],"data_offsets":[4112,4112]},"a":{"dtype":"F32","shape":[1,2],"data_offsets":[4100,4108]},"skip":{"dtype":"F32","shape":[1025],"data_offsets":[0,4100]}}"#;
    let mut input = (header.len() as u64).to_le_bytes().to_vec();
    input.extend_from_slice(header);
    input.resize(input.len() + 4100, 0);
    for value in [1.0f32, -2.5, 3.0] {
        input.extend_from_slice(&value.to_le_bytes());
    }
    fs::write(dir.join("fixture.safetensors"), input).unwrap();
    assert_eq!(
        Command::new(&binary)
            .current_dir(&dir)
            .status()
            .unwrap()
            .code(),
        Some(42)
    );
    fs::remove_dir_all(dir).unwrap();
    fs::remove_file(&binary).unwrap();
    fs::remove_dir(binary.parent().unwrap()).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn std_safetensors_batch_short_reads_and_payload_eio_release_resources() {
    let root = repo_root().join("tests/testcases/std-safetensors-batch-trace");
    let binary = compile_fixture(&root, "std-safetensors-batch-trace");
    let tracer = repo_root().join("tests/testcases/std-safetensors-batch/trace.py");
    let dir = runtime_temp_dir("std-safetensors-batch-trace");
    let header = br#"{"b":{"dtype":"F32","shape":[1],"data_offsets":[8,12]},"empty":{"dtype":"F32","shape":[0],"data_offsets":[12,12]},"a":{"dtype":"F32","shape":[1,2],"data_offsets":[0,8]}}"#;
    let mut bytes = (header.len() as u64).to_le_bytes().to_vec();
    bytes.extend_from_slice(header);
    for value in [1.0f32, -2.5, 3.0] {
        bytes.extend_from_slice(&value.to_le_bytes());
    }
    let mut baseline = None;
    for (input, fail_after, expected) in [
        (bytes.clone(), -1, 42),
        (bytes.clone(), 6, 63),
        (bytes.clone(), 12, 63),
        (bytes[..bytes.len() - 1].to_vec(), -1, 61),
        (
            {
                let mut b = bytes.clone();
                b.push(0);
                b
            },
            -1,
            62,
        ),
    ] {
        fs::write(dir.join("fixture.safetensors"), input).unwrap();
        let output = Command::new("python3")
            .arg(&tracer)
            .arg(&binary)
            .arg((8 + header.len()).to_string())
            .arg("3")
            .arg(fail_after.to_string())
            .arg(expected.to_string())
            .current_dir(&dir)
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        let record = String::from_utf8(output.stdout).unwrap();
        println!("batch trace: {record}");
        let sizes = record
            .lines()
            .nth(1)
            .expect("live allocation histogram")
            .to_string();
        if let Some(ref baseline) = baseline {
            assert_eq!(&sizes, baseline, "resources remain after payload failure");
        } else {
            baseline = Some(sizes);
        }
    }
    fs::remove_dir_all(dir).unwrap();
    fs::remove_file(&binary).unwrap();
    fs::remove_dir(binary.parent().unwrap()).unwrap();
}

#[test]
fn compiles_and_runs_string_search_fixture() {
    let root = repo_root().join("tests/testcases/string-search");
    let status = run_fixture_status(&root, "string-search");
    assert_eq!(status.code(), Some(0));
}

#[test]
fn string_search_rejects_reusing_an_input_owner() {
    let root = repo_root().join("tests/testcases/string-search-reuse");
    let error = compile_fixture_error(&root, "string-search-reuse");
    assert!(error.contains("ownership"), "{error}");
    assert!(error.contains("source"), "{error}");
}

#[test]
fn compiles_and_runs_integer_text_fixture() {
    let root = repo_root().join("tests/testcases/integer-text");
    let status = run_fixture_status(&root, "integer-text");
    assert_eq!(status.code(), Some(0));
}

#[test]
fn integer_text_rejects_reusing_consumed_owners() {
    for name in ["integer-text-parse-reuse", "integer-text-write-reuse"] {
        let root = repo_root().join("tests/testcases").join(name);
        let error = compile_fixture_error(&root, name);
        assert!(error.contains("ownership"), "{error}");
        assert!(error.contains("reused"), "{error}");
    }
}

#[test]
fn compiles_and_runs_binary_integers_fixture() {
    let root = repo_root().join("tests/testcases/binary-integers");
    assert_eq!(run_fixture_status(&root, "binary-integers").code(), Some(0));
}

#[test]
fn binary_integers_rejects_reusing_consumed_owners() {
    for name in ["binary-integers-read-reuse", "binary-integers-write-reuse"] {
        let root = repo_root().join("tests/testcases").join(name);
        let error = compile_fixture_error(&root, name);
        assert!(error.contains("ownership"), "{error}");
        assert!(error.contains("reused"), "{error}");
    }
}

#[test]
fn compiles_and_runs_rc_arrays_fixture() {
    for name in [
        "rc-arrays",
        "rc-array-global-share",
        "rc-array-global-array",
        "rc-array-parent-owning",
        "rc-array-reject-parent-alias-layout",
        "rc-array-owner-graph-counts",
        "rc-array-owner-graph-layouts",
        "rc-array-owner-graph-metadata",
    ] {
        let root = repo_root().join("tests/testcases").join(name);
        assert_eq!(run_fixture_status(&root, name).code(), Some(0));
    }
}

#[test]
fn rc_array_rejects_invalid_operations() {
    for (suffix, diagnostic) in [
        ("global-alias", "Rc array storage requires an owning handle"),
        ("get", "Rc arrays require"),
        ("clone", "Rc arrays require"),
        ("scalar-share", "array sharing requires"),
        ("scalar-clone", "array sharing requires"),
        ("rc-reuse", "reused"),
        ("owner-reuse", "reused"),
        ("payload-mismatch", "expected"),
        ("mutable-payload", "uniquely owned mutable"),
        ("gpu-transfer", "CUDA"),
        ("generic-get", "including generic wrappers"),
        ("unused-vec-get", "including generic wrappers"),
        ("generic-copy", "unsatisfied trait constraint"),
        ("generic-discard", "unsatisfied trait constraint"),
        ("unselected-get", "Rc arrays require"),
        ("vec-copy", "including generic wrappers"),
        ("vec-scalar-share", "including generic wrappers"),
    ] {
        let name = format!("rc-array-reject-{suffix}");
        let error = compile_fixture_error(&repo_root().join("tests/testcases").join(&name), &name);
        assert!(error.contains(diagnostic), "{name}: {error}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn rc_array_traps_invalid_slots_lengths_and_capacities() {
    use std::os::unix::process::ExitStatusExt;
    for suffix in [
        "empty",
        "reexpanded",
        "negative-index",
        "wide-index",
        "negative-length",
        "negative-resize",
        "fake-vec",
        "fake-negative",
        "fake-too-long",
        "copy-capacity",
        "vec-boundary",
        "capacity-overflow",
    ] {
        let name = format!("rc-array-trap-{suffix}");
        let status = run_fixture_status(&repo_root().join("tests/testcases").join(&name), &name);
        assert_eq!(status.signal(), Some(4), "{name}: {status}");
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn rc_array_counts_and_cleanup_are_measured() {
    let tracer = repo_root().join("tests/testcases/owned-memory");
    for (name, script, fields) in [
        (
            "rc-array-counts",
            "trace-rc-counts.py",
            vec![
                ("exit", 0),
                ("allocations", 7),
                ("frees", 7),
                ("initializes", 3),
                ("retains", 5),
                ("releases", 8),
            ],
        ),
        (
            "rc-arrays",
            "trace.py",
            vec![("exit", 0), ("allocations", 67), ("frees", 67), ("live", 0)],
        ),
    ] {
        let binary = compile_fixture(&repo_root().join("tests/testcases").join(name), name);
        let output = Command::new("python3")
            .arg(tracer.join(script))
            .arg(&binary)
            .output()
            .unwrap();
        assert!(output.status.success(), "{name}: {output:?}");
        let result = String::from_utf8(output.stdout).unwrap();
        eprintln!("RC ARRAY {name}: {result}");
        for (field, value) in fields {
            assert!(
                result.contains(&format!("\"{field}\": {value}")),
                "{result}"
            );
        }
        if name == "rc-array-counts" {
            for (site, expected_live, outcome) in [
                (1, 0, "exit"),
                (2, 1, "signal"),
                (3, 2, "exit"),
                (4, 3, "signal"),
                (5, 4, "exit"),
                (6, 5, "signal"),
                (7, 5, "signal"),
            ] {
                let output = Command::new("python3")
                    .arg(tracer.join("trace.py"))
                    .arg(&binary)
                    .arg(site.to_string())
                    .arg(expected_live.to_string())
                    .output()
                    .unwrap();
                assert!(output.status.success(), "site {site}: {output:?}");
                let result = String::from_utf8(output.stdout).unwrap();
                eprintln!("RC ARRAY FAULT site={site}: {result}");
                let code = if outcome == "exit" { 101 } else { 4 };
                for (field, value) in [(outcome, code), ("live", expected_live), ("attempts", site)]
                {
                    assert!(
                        result.contains(&format!("\"{field}\": {value}")),
                        "{result}"
                    );
                }
            }
        }
        cleanup_fixture_binary(&binary);
    }
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn rc_array_corrupt_counts_trap_before_sharing() {
    let tracer = repo_root().join("tests/testcases/owned-memory/trace-rc-corruption.py");
    for suffix in ["get", "clone"] {
        let name = format!("rc-array-corrupt-{suffix}");
        let binary = compile_fixture(&repo_root().join("tests/testcases").join(&name), &name);
        for count in [2147483647i64, 0, -1] {
            let output = Command::new("python3")
                .arg(&tracer)
                .arg(&binary)
                .arg(count.to_string())
                .arg("with-array")
                .output()
                .unwrap();
            assert!(output.status.success(), "{name} count={count}: {output:?}");
            let result = String::from_utf8(output.stdout).unwrap();
            assert!(result.contains("\"signal\": 4"), "{result}");
        }
        cleanup_fixture_binary(&binary);
    }
}

#[test]
fn neco_sat_small_cnfs_match_independent_enumeration() {
    // All subsets of the nine non-tautological clauses over two variables.
    // Truth is evaluated from signed integers, independently of Felis parsing,
    // parallel literal arrays and the implementation's arithmetic flags.
    let clauses: Vec<Vec<i32>> = vec![
        vec![],
        vec![1],
        vec![-1],
        vec![2],
        vec![-2],
        vec![1, 2],
        vec![1, -2],
        vec![-1, 2],
        vec![-1, -2],
    ];
    let dir = runtime_temp_dir("neco-sat-oracle");
    let input_path = dir.join("input.cnf");
    let root = repo_root().join("projects/neco-sat");
    let binary = compile_fixture(&root, "neco-sat-oracle");
    let mut direct = String::from(
        "#use std_core::io::IO;\n#use std_core::primitive::array::array_new;\n#use std_core::primitive::array::array_set;\n#use std_core::primitive::array::array_free;\n#use std_core::primitive::i32::i32_eq;\n#entrypoint main;\n#fn main : () #with IO {\n",
    );
    let mut checks = String::new();
    let mut functions = String::new();
    // Compile direct array calls together; each call constructs and frees its
    // own owners, so no parser or shared mutable state contributes to truth.
    for selection in 0u32..512 {
        let formula: Vec<_> = clauses
            .iter()
            .enumerate()
            .filter(|(i, _)| selection & (1 << i) != 0)
            .map(|(_, clause)| clause)
            .collect();
        let sat = (0u32..4).any(|mask| {
            formula.iter().all(|clause| {
                clause.iter().any(|&lit| {
                    let assigned = mask & (1 << (lit.unsigned_abs() - 1)) != 0;
                    if lit < 0 { !assigned } else { assigned }
                })
            })
        });
        let mut input = format!("p cnf 2 {}\n", formula.len());
        for clause in &formula {
            for lit in *clause {
                input.push_str(&format!("{lit} "));
            }
            input.push_str("0\n");
        }
        fs::write(&input_path, input).unwrap();
        let mut command = if let Some(qemu) = std::env::var_os("NECO_RS_TEST_QEMU") {
            let mut c = Command::new(qemu);
            c.arg(&binary);
            c
        } else {
            Command::new(&binary)
        };
        let output = command
            .stdin(fs::File::open(&input_path).unwrap())
            .output()
            .unwrap();
        assert_eq!(
            output.status.code(),
            Some(if sat { 10 } else { 20 }),
            "CNF subset {selection}"
        );
        assert_eq!(
            output.stdout,
            if sat {
                b"SAT\n".as_slice()
            } else {
                b"UNSAT\n".as_slice()
            },
            "CNF subset {selection}"
        );
        assert!(output.stderr.is_empty(), "CNF subset {selection}");
        checks.push_str(&format!("#if i32_eq (case_{selection} 0i32) {}i32 {{}} #else {{ #let _ : () <- IO::sys_exit 1i32; }};\n", i32::from(sat)));
        // Each function is pure and returns only the result after explicit free.
        let mut function = format!("#fn case_{selection} : (unused : i32) -> i32 {{\n");
        for (name, size) in [
            ("assignments", 12),
            ("lit_vars", 2048),
            ("lit_negated", 2048),
            ("clause_starts", 256),
            ("clause_ends", 256),
        ] {
            function.push_str(&format!("#let {name} = array_new i32 {size}i32;\n"));
        }
        let mut index = 0;
        for (ci, clause) in formula.iter().enumerate() {
            function.push_str(&format!(
                "#let clause_starts = array_set clause_starts {ci}i32 {index}i32;\n"
            ));
            for &lit in clause.iter() {
                function.push_str(&format!("#let lit_vars = array_set lit_vars {index}i32 {}i32;\n#let lit_negated = array_set lit_negated {index}i32 {}i32;\n", lit.unsigned_abs()-1, i32::from(lit<0)));
                index += 1;
            }
            function.push_str(&format!(
                "#let clause_ends = array_set clause_ends {ci}i32 {index}i32;\n"
            ));
        }
        function.push_str(&format!("#let (assignments, lit_vars, lit_negated, clause_starts, clause_ends, found) = solve assignments lit_vars lit_negated clause_starts clause_ends 2i32 {}i32;\n",formula.len()));
        for name in [
            "assignments",
            "lit_vars",
            "lit_negated",
            "clause_starts",
            "clause_ends",
        ] {
            function.push_str(&format!("array_free {name};\n"));
        }
        function.push_str("found\n}\n");
        // Store functions after main, rather than embedding declarations in it.
        functions.push_str(&function);
    }
    direct.push_str(&checks);
    direct.push_str("#let _ : () <- IO::sys_exit 0i32; ()\n}\n");
    direct.push_str(&functions);
    fs::create_dir(dir.join("src")).unwrap();
    fs::write(dir.join("src/main.fe"), direct).unwrap();
    fs::copy(
        root.join("neco-sat-bin/src/solver.fe"),
        dir.join("src/solver.fe"),
    )
    .unwrap();
    fs::write(dir.join("src/lib.fe"), "#pub #mod solver;\n").unwrap();
    fs::write(dir.join("neco-package.json"), r#"{"name":"sat-direct-oracle","felis-lib-entrypoint":"src/lib.fe","felis-bin-entrypoints":["src/main.fe"]}"#).unwrap();
    assert_eq!(
        run_fixture_status(&dir, "sat-direct-oracle").code(),
        Some(0)
    );
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}

#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn neco_sat_bounded_input_reads_and_faults() {
    let root = repo_root().join("projects/neco-sat");
    let binary = compile_fixture(&root, "neco-sat-bounded-input");
    let dir = runtime_temp_dir("neco-sat-bounded-input");
    let path = dir.join("input.cnf");
    let padded = |len: usize| {
        let mut input = b"p cnf 0 0\nc ".to_vec();
        input.resize(len - 1, b'x');
        input.push(b'\n');
        input
    };
    let contradiction = b"p cnf 1 2\n1 0\n-1 0\n".to_vec();
    for (input, limit, fail_after, code, stdout) in [
        (vec![], 0, -1, 2, "ERROR\n"),
        (b"p cnf 0 0\n".to_vec(), 3, -1, 10, "SAT\n"),
        (contradiction.clone(), 3, -1, 20, "UNSAT\n"),
        (padded(9999), 3, -1, 10, "SAT\n"),
        (padded(10000), 0, -1, 10, "SAT\n"),
        (padded(10001), 0, -1, 2, "ERROR\n"),
        (contradiction.clone(), 3, 0, 2, "ERROR\n"),
        (contradiction.clone(), 3, 3, 2, "ERROR\n"),
        (b"p cnf 13 1\n13 0\n".to_vec(), 3, -1, 2, "ERROR\n"),
        (
            format!("p cnf 0 257\n{}", "0\n".repeat(257)).into_bytes(),
            3,
            -1,
            2,
            "ERROR\n",
        ),
        (
            format!("p cnf 1 1\n{}0\n", "1 ".repeat(2049)).into_bytes(),
            3,
            -1,
            2,
            "ERROR\n",
        ),
        (padded(10000), 0, 10000, 2, "ERROR\n"),
    ] {
        fs::write(&path, &input).unwrap();
        let output = Command::new("python3")
            .arg(root.join("trace-input.py"))
            .arg(&binary)
            .arg(&path)
            .arg(limit.to_string())
            .arg(fail_after.to_string())
            .arg(code.to_string())
            .output()
            .unwrap();
        assert!(
            output.status.success(),
            "{}",
            String::from_utf8_lossy(&output.stderr)
        );
        assert_eq!(output.stdout, stdout.as_bytes());
    }
    // A prefix containing only the first unit clause must wait for the final
    // contradictory clause and EOF. The tracer above forces/observes short reads.
    let mut child = Command::new(&binary)
        .stdin(std::process::Stdio::piped())
        .stdout(std::process::Stdio::piped())
        .stderr(std::process::Stdio::piped())
        .spawn()
        .unwrap();
    let mut stdin = child.stdin.take().unwrap();
    use std::io::Write;
    stdin.write_all(b"p cnf 1 2\n1 0\n").unwrap();
    std::thread::sleep(std::time::Duration::from_millis(30));
    assert!(child.try_wait().unwrap().is_none());
    stdin.write_all(b"-1 0\n").unwrap();
    drop(stdin);
    let pipe = child.wait_with_output().unwrap();
    let file = Command::new(&binary)
        .stdin(
            fs::File::open({
                fs::write(&path, contradiction).unwrap();
                &path
            })
            .unwrap(),
        )
        .output()
        .unwrap();
    assert_eq!(pipe.status.code(), Some(20));
    assert_eq!(pipe.status.code(), file.status.code());
    assert_eq!(pipe.stdout, file.stdout);
    assert!(pipe.stderr.is_empty());
    cleanup_fixture_binary(&binary);
    fs::remove_dir_all(dir).unwrap();
}

#[test]
fn compiles_and_runs_sha256_fixture() {
    let root = repo_root().join("tests/testcases/sha256");
    assert_eq!(run_fixture_status(&root, "sha256").code(), Some(0));
}

#[test]
fn compiles_and_runs_base64_fixture() {
    let root = repo_root().join("tests/testcases/base64");
    assert_eq!(run_fixture_status(&root, "base64").code(), Some(0));
}

#[test]
fn base64_rejects_reusing_consumed_owners() {
    for name in [
        "base64-encode-source-reuse",
        "base64-encode-dest-reuse",
        "base64-decode-source-reuse",
        "base64-decode-dest-reuse",
        "base64-len-source-reuse",
    ] {
        let error = compile_fixture_error(&repo_root().join("tests/testcases").join(name), name);
        eprintln!("{name}: {error}");
        assert!(
            error.contains("ownership") && error.contains("reused"),
            "{error}"
        );
    }
}
#[test]
#[cfg(all(target_os = "linux", target_arch = "x86_64"))]
fn base64_cleanup_and_allocation_faults() {
    let binary = compile_fixture(
        &repo_root().join("tests/testcases/base64-cleanup"),
        "base64-cleanup",
    );
    let tracer = repo_root().join("tests/testcases/owned-memory/trace.py");
    let output = Command::new("python3")
        .arg(&tracer)
        .arg(&binary)
        .arg("0")
        .arg("0")
        .arg("--allocation-sites")
        .output()
        .unwrap();
    assert!(output.status.success(), "{output:?}");
    let sites = String::from_utf8_lossy(&output.stderr);
    assert!(sites.contains("allocation-site 19 8 32\n"), "{sites}");
    assert!(sites.contains("allocation-site 20 9 16\n"), "{sites}");
    let record = String::from_utf8(output.stdout).unwrap();
    let field = |name: &str| -> u64 {
        record
            .split(&format!("\"{name}\": "))
            .nth(1)
            .unwrap()
            .split([',', '}'])
            .next()
            .unwrap()
            .trim()
            .parse()
            .unwrap()
    };
    eprintln!("BASE64 CLEANUP: {record}");
    assert_eq!(field("exit"), 0);
    assert_eq!(field("live"), 0);
    assert_eq!(field("allocations"), field("frees"));
    // Observed 32/16-byte aggregate shells after the four byte regions exist.
    // ENOMEM retains fatal exit 101, with no promise of cleanup during that exit.
    for (site, live, outcome, code) in [(19, 8, "exit", 101), (20, 9, "exit", 101)] {
        let output = Command::new("python3")
            .arg(&tracer)
            .arg(&binary)
            .arg(site.to_string())
            .arg(live.to_string())
            .output()
            .unwrap();
        assert!(output.status.success(), "site {site}: {output:?}");
        let record = String::from_utf8(output.stdout).unwrap();
        eprintln!("BASE64 FAULT {site}: {record}");
        for (field, value) in [(outcome, code), ("attempts", site), ("live", live)] {
            assert!(
                record.contains(&format!("\"{field}\": {value}")),
                "{record}"
            );
        }
    }
    cleanup_fixture_binary(&binary);
}

#[path = "runtime_fixtures/bounded_file_read.rs"]
mod bounded_file_read;

#[path = "runtime_fixtures/owned_data_structures.rs"]
mod owned_data_structures;

#[path = "runtime_fixtures/http_server.rs"]
mod http_server;

#[path = "runtime_fixtures/visibility.rs"]
mod visibility;

#[path = "runtime_fixtures/key.rs"]
mod key;

#[path = "runtime_fixtures/inference_control.rs"]
mod inference_control;

#[path = "runtime_fixtures/text_codecs.rs"]
mod text_codecs;

#[path = "runtime_fixtures/tensor_shapes.rs"]
mod tensor_shapes;

#[path = "runtime_fixtures/byte_bpe.rs"]
mod byte_bpe;

#[path = "runtime_fixtures/std_unicode.rs"]
mod std_unicode;
