#!/bin/sh
# Run common Felis repository development commands.

usage() {
    cat <<'HELP'
Usage: ./x COMMAND [OPTIONS]

Commands:
  build                     build the Rust workspace
  check                     check all Rust workspace targets
  lint                      run Clippy on all Rust workspace targets
  test [TARGET] [-- ARGS]    test workspace (default), frontend, diagnostics,
                            quick, or reproducible (last two need Python 3)
  plamo build               build the PLaMo OpenAI server image with Make
  plamo run [OPTIONS]       run the server with rootless Podman
  fmt [rust] [--check]       format Rust
  fmt felis PATH [--check]  format a Felis package or workspace

PLaMo run options:
  --from LANG  source language (default: - to omit)
  --to LANG    target language (default: en)
  --host IPv4  host bind address (default: 127.0.0.1)
  --port PORT  host port (default: 8080)
  --gpu INDEX  NVIDIA CDI device (default: 0)
  --image REF  server image (default: localhost/plamo-openai:dev)

Paths are relative to the repository. Pass test-harness arguments after --.
HELP
}

# A fixed short regression selection; full native/ptrace/CUDA suites remain
# explicit commands. Stop at the first failure and preserve its exit status.
quick_tests() {
    python3 -B tests/check_book.py || return $?
    cargo check --offline --locked --workspace --all-targets || return $?
    cargo test --offline --locked --lib -p neco-rs-codegen -p neco-rs-elf \
        -p neco-rs-ir -p neco-rs-linker || return $?
    python3 -B -m unittest discover -s tests -p 'test_full_test*.py' || return $?
    python3 -B -m unittest discover -s tests -p test_workload_conditions.py || return $?
    python3 -B -m unittest discover -s tests -p test_ptrace_support.py || return $?
    python3 -B -m unittest discover -s tests/allocation-tracing -p test_observer.py || return $?
    python3 -B projects/plamo-3-translate-0.8b/tests/test_contract.py || return $?
    python3 -B -m unittest discover -s tests -p test_x.py
}

fail() {
    printf 'x: %s\n' "$*" >&2
    exit 2
}

# Resolve links before changing directory, including invocation from outside
# the repository. Relative symlink targets are relative to the link directory.
script=$0
while [ -L "$script" ]; do
    link_dir=$(CDPATH= cd -P -- "$(dirname -- "$script")" && pwd) || exit 1
    script=$(readlink -- "$script") || exit 1
    case $script in
        /*) ;;
        *) script=$link_dir/$script ;;
    esac
done
root=$(CDPATH= cd -P -- "$(dirname -- "$script")" && pwd) || exit 1

[ "$#" -gt 0 ] || { usage >&2; exit 2; }
command=$1
shift
# Help is recognized only before the test-harness separator.
for arg do
    [ "$arg" != -- ] || break
    case $arg in -h|--help) usage; exit 0 ;; esac
done
case $command in
    -h|--help) usage; exit 0 ;;
    build|check|lint)
        [ "$#" -eq 0 ] || fail "$command accepts no arguments"
        case $command in
            build) set -- cargo build --offline --workspace ;;
            check) set -- cargo check --offline --workspace --all-targets ;;
            lint) set -- cargo clippy --offline --workspace --all-targets ;;
        esac
        ;;
    test)
        target=workspace
        if [ "$#" -gt 0 ] && [ "$1" != -- ]; then
            target=$1
            shift
        fi
        if [ "$#" -gt 0 ]; then
            [ "$1" = -- ] || fail 'pass test-harness arguments after --'
            shift
        fi
        # The original wrapper omits an empty harness separator.
        if [ "$target" != reproducible ] && [ "$#" -gt 0 ]; then
            set -- -- "$@"
        fi
        case $target in
            workspace) set -- cargo test --offline --workspace "$@" ;;
            frontend) set -- cargo test --offline -p neco-rs-frontend "$@" ;;
            diagnostics) set -- cargo test --offline -p neco-rs --test diagnostics "$@" ;;
            quick)
                [ "$#" -eq 0 ] || fail 'quick accepts no test-harness arguments'
                cd -- "$root" || exit 1
                quick_tests
                exit $?
                ;;
            reproducible) set -- python3 tests/reproducible.py "$@" ;;
            *) fail "unknown test target: $target" ;;
        esac
        ;;
    plamo)
        case ${1-} in
            build)
                [ "$#" -eq 1 ] || fail 'plamo build accepts no arguments'
                set -- make plamo-3-translate-0.8b
                ;;
            run)
                shift
                set -- sh projects/plamo-3-translate-0.8b/tools/podman-run.sh "$@"
                ;;
            *) fail 'expected plamo build or plamo run' ;;
        esac
        ;;
    fmt)
        language=rust
        have_language=false
        path=
        have_path=false
        check=false
        options=true
        for arg do
            if [ "$options" = true ]; then
                case $arg in
                    --check) check=true; continue ;;
                    --) options=false; continue ;;
                    -*) fail "unknown fmt option: $arg" ;;
                esac
            fi
            if [ "$have_language" = false ]; then
                language=$arg
                have_language=true
            elif [ "$have_path" = false ]; then
                path=$arg
                have_path=true
            else
                fail 'too many fmt arguments'
            fi
        done
        case $language in
            rust)
                [ "$have_path" = false ] || fail 'a path is only accepted for Felis formatting'
                set -- cargo fmt --all
                ;;
            felis)
                [ "$have_path" = true ] || fail 'a Felis package or workspace path is required'
                set -- cargo run --offline -p neco-rs -- fmt "$path"
                ;;
            *) fail "unknown formatting language: $language" ;;
        esac
        [ "$check" = false ] || set -- "$@" --check
        ;;
    *) fail "unknown command: $command" ;;
esac

cd -- "$root" || exit 1
exec "$@"
