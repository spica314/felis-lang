#[path = "diagnostics/arguments.rs"]
mod arguments;
#[path = "diagnostics/builtin_types.rs"]
mod builtin_types;
#[path = "diagnostics/constructors.rs"]
mod constructors;
#[path = "diagnostics/declaration_kinds.rs"]
mod declaration_kinds;
#[path = "diagnostics/effects.rs"]
mod effects;
#[path = "diagnostics/model_declarations.rs"]
mod model_declarations;
#[path = "diagnostics/nominal_members.rs"]
mod nominal_members;
#[path = "diagnostics/ownership.rs"]
mod ownership;
#[path = "diagnostics/rendering.rs"]
mod rendering;
#[path = "diagnostics/source_diagnostics.rs"]
mod source_diagnostics;
#[path = "diagnostics/syntax.rs"]
mod syntax;

use neco_rs::{Error, compile_path_to_elf, diagnostic::Diagnostic};
use std::{
    fs,
    path::PathBuf,
    process::Command,
    sync::atomic::{AtomicUsize, Ordering},
};

// An optional immutable compiler copy keeps external CLI probes independent of relinking.
fn diagnostics_compiler() -> PathBuf {
    std::env::var_os("NECO_DIAGNOSTICS_COMPILER")
        .map(PathBuf::from)
        .unwrap_or_else(|| PathBuf::from(env!("CARGO_BIN_EXE_neco-rs")))
}

struct Package(PathBuf);
impl Package {
    fn new(source: &str) -> Self {
        static NEXT: AtomicUsize = AtomicUsize::new(0);
        let path = std::env::temp_dir().join(format!(
            "felis-diagnostics-{}-{}",
            std::process::id(),
            NEXT.fetch_add(1, Ordering::Relaxed)
        ));
        fs::create_dir_all(path.join("src")).unwrap();
        fs::write(
            path.join("neco-package.json"),
            r#"{"name":"diagnostics","felis-bin-entrypoints":["src/main.fe"]}"#,
        )
        .unwrap();
        let p = Self(path);
        p.source(source);
        p
    }
    fn source(&self, source: &str) {
        fs::write(self.0.join("src/main.fe"), source).unwrap();
    }
    fn error(&self) -> Box<Diagnostic> {
        let result = compile_path_to_elf(&self.0, &self.0.join("out"));
        assert!(
            !self.0.join("out").exists(),
            "rejected input published an artifact"
        );
        match result.unwrap_err() {
            Error::Diagnostic(diagnostic) => diagnostic,
            error => panic!("structured diagnostic expected: {error}"),
        }
    }
    fn accepts(&self, source: &str) {
        self.source(source);
        compile_path_to_elf(&self.0, &self.0.join("out")).unwrap();
        assert!(
            fs::read(self.0.join("out"))
                .unwrap()
                .starts_with(b"\x7fELF")
        );
    }
}
impl Drop for Package {
    fn drop(&mut self) {
        let _ = fs::remove_dir_all(&self.0);
    }
}
fn primary_text(d: &Diagnostic) -> &str {
    d.sources
        .snippet(d.primary.as_ref().expect("primary label").span)
        .unwrap()
}
