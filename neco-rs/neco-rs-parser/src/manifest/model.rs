use std::path::PathBuf;

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct PackageManifest {
    pub name: String,
    pub dependencies: Vec<Dependency>,
    pub felis_lib_entrypoint: Option<PathBuf>,
    pub felis_bin_entrypoints: Vec<PathBuf>,
    pub felis_test_entrypoints: Vec<PathBuf>,
    pub native_link_mode: NativeLinkMode,
    pub native_libraries: Vec<String>,
    pub native_library_sonames: std::collections::BTreeMap<String, String>,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Dependency {
    pub name: String,
    pub source: DependencySource,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum DependencySource {
    Workspace,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum NativeLinkMode {
    KernelStart,
    LibcStart,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct WorkspaceManifest {
    pub members: Vec<PathBuf>,
    pub default_member: Option<PathBuf>,
}

pub(crate) enum Manifest {
    Package(PackageManifest),
    Workspace(WorkspaceManifest),
}

impl PackageManifest {
    /// Resolved dependency SONAMEs in manifest library order (libc is added by emission).
    pub fn native_sonames(&self) -> crate::Result<Vec<String>> {
        self.native_libraries
            .iter()
            .map(|name| {
                self.native_library_sonames
                    .get(name)
                    .map(String::as_str)
                    .or_else(|| default_native_soname(name))
                    .map(str::to_owned)
                    .ok_or_else(|| crate::Error::new(format!(
                        "native library `{name}` has no known SONAME; specify `native-library-sonames.{name}`"
                    )))
            })
            .collect()
    }
}

pub(super) fn default_native_soname(name: &str) -> Option<&'static str> {
    match name {
        "cuda" => Some("libcuda.so.1"),
        "m" => Some("libm.so.6"),
        _ => None,
    }
}
