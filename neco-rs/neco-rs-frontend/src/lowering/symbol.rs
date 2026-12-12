use std::collections::HashMap;
use std::path::Path;
use std::rc::Rc;

use neco_rs_parser::{
    BindBuiltinDeclaration, FunctionDeclaration, Item, ParsedPackage, ParsedSourceFile,
    SourceFileRole, StructDeclaration, TypeDeclaration,
};

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(super) enum DeclarationKind {
    BindBuiltin,
    Function,
    Struct,
    Type,
}

#[derive(Debug, Clone, Copy)]
pub(super) enum DeclarationRef<'a> {
    BindBuiltin(&'a BindBuiltinDeclaration),
    Function(&'a FunctionDeclaration),
    Struct(&'a StructDeclaration),
    Type(&'a TypeDeclaration),
}

/// Captured from the declaration entry, before owned-name normalization.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct DeclarationIdentity {
    pub package: String,
    pub module: Vec<String>,
    pub name: String,
}
impl DeclarationIdentity {
    pub fn qualified(&self) -> String {
        std::iter::once(self.package.as_str())
            .chain(self.module.iter().map(String::as_str))
            .chain(std::iter::once(self.name.as_str()))
            .collect::<Vec<_>>()
            .join("::")
    }
}

#[derive(Debug)]
pub(super) struct SymbolEntry<'a> {
    package_name: &'a str,
    module_path: Vec<String>,
    source_role: SourceFileRole,
    kind: DeclarationKind,
    declaration: DeclarationRef<'a>,
}

#[derive(Debug)]
struct ImportBinding {
    package: String,
    module: Vec<String>,
    path: String,
    local: String,
    target: Option<DeclarationIdentity>,
    aliased: bool,
    self_export: bool,
    origin: String,
}
#[derive(Debug)]
pub struct SymbolTable<'a> {
    pub(super) diagnostic_sources: super::declaration_diagnostics::Sources,
    package_names: Vec<&'a str>,
    entries: Vec<SymbolEntry<'a>>,
    imports: Vec<ImportBinding>,
    alias_errors: Vec<String>,
    canonical_names: std::collections::HashMap<String, String>,
    models: Vec<(DeclarationIdentity, &'a neco_rs_parser::ModelDeclaration)>,
}

impl<'a> SymbolTable<'a> {
    pub fn build(packages: &'a [ParsedPackage]) -> Self {
        let package_names = packages
            .iter()
            .map(|package| package.manifest.name.as_str())
            .collect();
        let mut entries = Vec::new();
        let mut models = Vec::new();
        let mut imports = Vec::new();
        let mut alias_errors = Vec::new();
        let namespace = super::traits::Namespace::new(packages);
        for package in packages {
            for source_file in &package.source_files {
                let module_path = module_path(package, source_file);
                for item in &source_file.syntax.items {
                    if let Item::Use(use_) = item {
                        let mut scope = vec![package.manifest.name.clone()];
                        scope.extend(module_path.clone());
                        // Namespace uses logical module scopes; the runtime identity uses
                        // the physical source path, exactly like trait resolution.
                        let logical = namespace
                            .physical_scopes
                            .iter()
                            .find_map(|(logical, physical)| (*physical == scope).then_some(logical))
                            .unwrap_or(&scope);
                        let origin = format!(
                            "{} source {:?}, alias {:?}",
                            file_label(source_file),
                            use_.path.segments.last().unwrap().span,
                            use_.alias.as_ref().map(|a| a.span)
                        );
                        if use_.alias.is_some()
                            && namespace.items[logical].iter().any(|i| {
                                super::traits::declaration(i)
                                    .is_some_and(|(name, _)| name == use_.local_name())
                            })
                        {
                            alias_errors.push(format!(
                                "duplicate import alias `{}` at {origin}",
                                use_.local_name()
                            ));
                        }
                        let public_alias = use_.alias.is_some() && (use_.token_keyword_pub.is_some() || namespace.items[logical].iter().any(|i| matches!(i, Item::Use(d) if d.token_keyword_pub.is_some() && d.is_self_export() && d.local_name() == use_.local_name())));
                        let resolved = namespace.resolve(logical, &use_.path);
                        let target = match resolved {
                            Ok((item, declaring_scope)) => {
                                if use_.alias.is_some() && matches!(item, Item::Mod(_)) {
                                    alias_errors.push(format!(
                                        "module aliases are unsupported: `{}` at {origin}",
                                        use_.local_name()
                                    ));
                                }
                                if public_alias {
                                    let public = super::traits::declaration(item)
                                        .is_some_and(|(_, public)| public);
                                    let explicit_export = namespace.items[&declaring_scope].iter().any(|i| matches!(i, Item::Use(d) if d.token_keyword_pub.is_some() && d.is_self_export() && super::traits::declaration(item).is_some_and(|(n,_)| n == d.local_name())));
                                    if !public && !explicit_export {
                                        alias_errors.push(format!(
                                            "cannot re-export private source `{}` as `{}` at {origin}",
                                            use_.path.segments.last().unwrap().lexeme,
                                            use_.local_name()
                                        ));
                                    }
                                }
                                if public_alias
                                    && let Err(error) =
                                        namespace.public_target(item, &declaring_scope)
                                {
                                    alias_errors.push(format!(
                                        "import alias `{}` at {origin}: {error}",
                                        use_.local_name()
                                    ));
                                }
                                super::traits::declaration(item).map(|(name, _)| {
                                    let physical = &namespace.physical_scopes[&declaring_scope];
                                    DeclarationIdentity {
                                        package: physical[0].clone(),
                                        module: physical[1..].to_vec(),
                                        name: name.into(),
                                    }
                                })
                            }
                            Err(error) => {
                                if use_.alias.is_some() {
                                    alias_errors.push(format!(
                                        "import alias `{}` at {origin}: {error}",
                                        use_.local_name()
                                    ));
                                }
                                None
                            }
                        };
                        imports.push(ImportBinding {
                            package: package.manifest.name.clone(),
                            module: module_path.clone(),
                            path: std::iter::once(package.manifest.name.as_str())
                                .filter(|_| use_.path.token_keyword_package.is_some())
                                .chain(use_.path.segments.iter().map(|s| s.lexeme.as_str()))
                                .collect::<Vec<_>>()
                                .join("::"),
                            local: use_.local_name().into(),
                            target,
                            aliased: use_.alias.is_some(),
                            self_export: use_.is_self_export(),
                            origin,
                        });
                    }
                    if let Item::Model(model) = item {
                        models.push((
                            DeclarationIdentity {
                                package: package.manifest.name.clone(),
                                module: module_path.clone(),
                                name: model.name.lexeme.clone(),
                            },
                            model,
                        ));
                    }
                    let Some((kind, declaration)) = declaration_from_item(item) else {
                        continue;
                    };
                    entries.push(SymbolEntry {
                        package_name: &package.manifest.name,
                        module_path: module_path.clone(),
                        source_role: source_file.role.clone(),
                        kind,
                        declaration,
                    });
                }
            }
        }
        validate_entry_metadata(&entries);
        let mut symbols = Self {
            diagnostic_sources: super::declaration_diagnostics::Sources::collect(packages),
            package_names,
            entries,
            imports,
            alias_errors,
            canonical_names: Default::default(),
            models,
        };
        symbols.canonical_names = symbols.collect_owned_names();
        symbols
    }

    /// Functions colliding with another function or a builtin need a qualified
    /// runtime key. Keep source identity and public spelling separate from the key.
    pub fn function_key(&self, id: &DeclarationIdentity) -> String {
        if self
            .function_identities()
            .any(|other| other.name == id.name && other != *id)
            || self
                .builtin_identities()
                .any(|(_, builtin)| builtin.alias == id.name || builtin.builtin_name == id.name)
        {
            id.qualified()
        } else {
            id.name.clone()
        }
    }

    /// An import must have one declaration target in its lexical module.
    /// Reject conflicting imports before constructing the normalization views;
    /// their insertion order must never choose a callee.
    pub(super) fn validate_function_imports(&self) -> crate::Result<()> {
        if let Some(error) = self.alias_errors.first() {
            return Err(crate::Error::Unsupported(error.clone()));
        }
        // Aliases share one lexical namespace with all declarations and imports.
        for binding in self.imports.iter().filter(|b| b.aliased) {
            if self
                .imports
                .iter()
                .filter(|b| {
                    b.package == binding.package
                        && b.module == binding.module
                        && b.local == binding.local
                        && !b.self_export
                })
                .count()
                > 1
                || self.entries.iter().any(|e| {
                    e.package_name == binding.package
                        && e.module_path == binding.module
                        && match e.declaration {
                            DeclarationRef::Function(d) => d.name.name == binding.local,
                            DeclarationRef::BindBuiltin(d) => d.alias == binding.local,
                            DeclarationRef::Type(d) => d.name.name == binding.local,
                            DeclarationRef::Struct(d) => d.name.name == binding.local,
                        }
                })
            {
                return Err(crate::Error::Unsupported(format!(
                    "duplicate import alias `{}` at {}",
                    binding.local, binding.origin
                )));
            }
        }
        let declarations: Vec<_> = self
            .function_identities()
            .chain(self.builtin_identities().map(|(id, _)| id))
            .collect();
        let mut targets = std::collections::HashMap::new();
        for id in &declarations {
            if targets.insert(id.qualified(), id.clone()).is_some() {
                return Err(crate::Error::Unsupported(format!(
                    "duplicate function or builtin declaration `{}`",
                    id.qualified()
                )));
            }
        }
        let mut scopes = std::collections::HashMap::new();
        for binding in &self.imports {
            let (package, module, path) = (&binding.package, &binding.module, &binding.path);
            let canonical = binding.target.as_ref().map(DeclarationIdentity::qualified);
            let Some(target) = targets.get(canonical.as_ref().unwrap_or(path)) else {
                continue;
            };
            let local = binding.local.clone();
            let key = (package.clone(), module.clone(), local.clone());
            if let Some(previous) = scopes.insert(key, target.clone())
                && previous != *target
            {
                return Err(crate::Error::Unsupported(format!(
                    "ambiguous function import `{local}`: `{}` and `{}`",
                    previous.qualified(),
                    target.qualified()
                )));
            }
            if declarations.iter().any(|id| {
                id.package == *package && id.module == *module && id.name == local && id != target
            }) {
                return Err(crate::Error::Unsupported(format!(
                    "function import `{local}` conflicts with a local declaration"
                )));
            }
        }
        Ok(())
    }

    pub(super) fn function_declarations(
        &self,
    ) -> impl Iterator<Item = &'a FunctionDeclaration> + '_ {
        self.entries
            .iter()
            .filter_map(|entry| match entry.declaration {
                DeclarationRef::Function(declaration) => Some(declaration),
                _ => None,
            })
    }

    pub(super) fn function_identities(&self) -> impl Iterator<Item = DeclarationIdentity> + '_ {
        self.entries.iter().filter_map(|entry| {
            let DeclarationRef::Function(f) = entry.declaration else {
                return None;
            };
            Some(DeclarationIdentity {
                package: entry.package_name.into(),
                module: entry.module_path.clone(),
                name: f.name.name.clone(),
            })
        })
    }
    pub(super) fn builtin_identities(
        &self,
    ) -> impl Iterator<Item = (DeclarationIdentity, &'a BindBuiltinDeclaration)> + '_ {
        self.entries.iter().filter_map(|entry| {
            let DeclarationRef::BindBuiltin(d) = entry.declaration else {
                return None;
            };
            Some((
                DeclarationIdentity {
                    package: entry.package_name.into(),
                    module: entry.module_path.clone(),
                    name: d.alias.clone(),
                },
                d,
            ))
        })
    }

    pub(super) fn nominal_declarations(
        &self,
    ) -> impl Iterator<Item = (DeclarationIdentity, DeclarationRef<'a>)> + '_ {
        self.entries.iter().filter_map(|entry| {
            let name = match entry.declaration {
                DeclarationRef::Type(d) => &d.name.name,
                DeclarationRef::Struct(d) => &d.name.name,
                _ => return None,
            };
            Some((
                DeclarationIdentity {
                    package: entry.package_name.into(),
                    module: entry.module_path.clone(),
                    name: name.clone(),
                },
                entry.declaration,
            ))
        })
    }

    pub(super) fn nominal_key(&self, id: &DeclarationIdentity) -> String {
        if self
            .nominal_declarations()
            .any(|(other, _)| other.name == id.name && other != *id)
        {
            id.qualified()
        } else {
            id.name.clone()
        }
    }

    pub(super) fn owned_names(&self) -> std::collections::HashMap<String, String> {
        self.canonical_names.clone()
    }

    fn collect_owned_names(&self) -> std::collections::HashMap<String, String> {
        let mut names = std::collections::HashMap::new();
        let mut ambiguous_builtins = std::collections::HashSet::new();
        for e in &self.entries {
            let (local, canonical) = match e.declaration {
                DeclarationRef::BindBuiltin(d) => {
                    let id = super::owned_names::builtin_key(&d.builtin_name);
                    if names
                        .insert(d.alias.clone(), id.clone())
                        .is_some_and(|old| old != id)
                    {
                        ambiguous_builtins.insert(d.alias.clone());
                    }
                    (d.alias.clone(), id)
                }
                DeclarationRef::Function(d) => {
                    let id = DeclarationIdentity {
                        package: e.package_name.into(),
                        module: e.module_path.clone(),
                        name: d.name.name.clone(),
                    };
                    (d.name.name.clone(), self.function_key(&id))
                }
                DeclarationRef::Struct(d) => {
                    let id = DeclarationIdentity {
                        package: e.package_name.into(),
                        module: e.module_path.clone(),
                        name: d.name.name.clone(),
                    };
                    (d.name.name.clone(), self.nominal_key(&id))
                }
                DeclarationRef::Type(d) => {
                    let id = DeclarationIdentity {
                        package: e.package_name.into(),
                        module: e.module_path.clone(),
                        name: d.name.name.clone(),
                    };
                    for c in &d.constructors {
                        names.insert(
                            format!("{}::{}", id.qualified(), c.name.name),
                            format!("{}::{}", self.nominal_key(&id), c.name.name),
                        );
                    }
                    (d.name.name.clone(), self.nominal_key(&id))
                }
            };
            let mut path = vec![e.package_name.to_string()];
            path.extend(e.module_path.clone());
            path.push(local);
            names.insert(path.join("::"), canonical);
        }
        for name in ambiguous_builtins {
            names.remove(&name);
        }
        for binding in &self.imports {
            if let Some(target) = &binding.target {
                let canonical = target.qualified();
                if let Some(key) = names.get(&canonical).cloned() {
                    let path = std::iter::once(binding.package.as_str())
                        .chain(binding.module.iter().map(String::as_str))
                        .chain(std::iter::once(binding.local.as_str()))
                        .collect::<Vec<_>>()
                        .join("::");
                    let children: Vec<_> = names
                        .iter()
                        .filter_map(|(n, v)| {
                            n.strip_prefix(&format!("{canonical}::"))
                                .map(|suffix| (format!("{path}::{suffix}"), v.clone()))
                        })
                        .collect();
                    names.extend(children);
                    names.insert(path, key);
                }
            }
        }
        names
    }

    /// Resolve unqualified names in the declaring module. A caller's shadowing
    /// declarations must not change builtin calls in dependency modules.
    pub(super) fn owned_function_names(
        &self,
        additional: &HashMap<String, DeclarationIdentity>,
    ) -> HashMap<String, Rc<HashMap<String, String>>> {
        // Name resolution depends on the declaring module, so all ordinary
        // functions and generated methods in it share its immutable names.
        let mut modules = HashMap::<_, Rc<_>>::new();
        self.function_identities()
            .map(|id| (self.function_key(&id), id))
            .chain(additional.iter().map(|(key, id)| (key.clone(), id.clone())))
            .map(|(key, id)| {
                let names = modules
                    .entry((id.package.clone(), id.module.clone()))
                    .or_insert_with(|| Rc::new(self.owned_names_for(&id)));
                (key, Rc::clone(names))
            })
            .collect()
    }

    pub(super) fn owned_names_for(
        &self,
        identity: &DeclarationIdentity,
    ) -> std::collections::HashMap<String, String> {
        let mut names = self.owned_names();
        let prefix = format!("{}::", identity.package);
        let relative: Vec<_> = names
            .iter()
            .filter_map(|(path, target)| {
                path.strip_prefix(&prefix)
                    .map(|path| (format!("#package::{path}"), target.clone()))
            })
            .collect();
        names.extend(relative);
        for binding in &self.imports {
            if binding.package == identity.package && binding.module == identity.module {
                let path = binding
                    .target
                    .as_ref()
                    .map(DeclarationIdentity::qualified)
                    .unwrap_or_else(|| binding.path.clone());
                if let Some(key) = names.get(&path).cloned() {
                    let local = &binding.local;
                    if self.function_identities().any(|id| id.qualified() == path) {
                        names.insert(format!("@call:{local}"), key.clone());
                    }
                    // Constructors retain their declaration identity under a renamed type.
                    let children: Vec<_> = names
                        .iter()
                        .filter_map(|(n, v)| {
                            n.strip_prefix(&format!("{path}::"))
                                .map(|suffix| (format!("{local}::{suffix}"), v.clone()))
                        })
                        .collect();
                    names.extend(children);
                    names.insert(local.clone(), key);
                }
            }
        }
        for (id, d) in self.builtin_identities() {
            if id.package == identity.package && id.module == identity.module {
                names.insert(
                    d.alias.clone(),
                    super::owned_names::builtin_key(&d.builtin_name),
                );
            }
        }
        for (id, declaration) in self.nominal_declarations() {
            if id.package == identity.package && id.module == identity.module {
                let key = self.nominal_key(&id);
                names.insert(id.name.clone(), key.clone());
                if let DeclarationRef::Type(d) = declaration {
                    for c in &d.constructors {
                        names.insert(
                            format!("{}::{}", id.name, c.name.name),
                            format!("{key}::{}", c.name.name),
                        );
                    }
                }
            }
        }
        for entry in &self.entries {
            if entry.package_name == identity.package
                && entry.module_path == identity.module
                && let DeclarationRef::Function(f) = entry.declaration
            {
                let id = DeclarationIdentity {
                    package: identity.package.clone(),
                    module: identity.module.clone(),
                    name: f.name.name.clone(),
                };
                let key = self.function_key(&id);
                // Preserve declaration identity until lexical body normalization.
                names.insert(format!("@call:{}", f.name.name), key.clone());
                if key == f.name.name {
                    names.remove(&f.name.name);
                } else {
                    names.insert(f.name.name.clone(), key);
                }
            }
        }
        for (id, model) in &self.models {
            if id.package != identity.package || id.module != identity.module {
                continue;
            }
            super::models::add_member_names(&mut names, id, model, self);
        }
        names
    }

    pub(super) fn imported_function(
        &self,
        package: &ParsedPackage,
        file: &ParsedSourceFile,
        use_: &neco_rs_parser::UseDeclaration,
    ) -> Option<DeclarationIdentity> {
        let module = module_path(package, file);
        self.imports
            .iter()
            .find(|b| {
                b.package == package.manifest.name
                    && b.module == module
                    && b.local == use_.local_name()
            })
            .and_then(|b| b.target.clone())
            .filter(|id| self.find_function(id).is_some())
    }

    pub(super) fn package_exists(&self, package_name: &str) -> bool {
        self.package_names.contains(&package_name)
    }

    pub(super) fn find_function(
        &self,
        identity: &DeclarationIdentity,
    ) -> Option<&'a FunctionDeclaration> {
        self.function_identities()
            .zip(self.function_declarations())
            .find_map(|(id, function)| (id == *identity).then_some(function))
    }

    pub(super) fn find_pure_function_in_package(
        &self,
        package_name: &str,
        function_name: &str,
    ) -> Option<&'a FunctionDeclaration> {
        self.entries.iter().find_map(|entry| {
            let DeclarationRef::Function(function) = entry.declaration else {
                return None;
            };
            if entry.package_name == package_name
                && function.effect.is_none()
                && function.name.name == function_name
            {
                Some(function)
            } else {
                None
            }
        })
    }
}

fn validate_entry_metadata(entries: &[SymbolEntry<'_>]) {
    for entry in entries {
        let _ = (entry.module_path.as_slice(), &entry.source_role, entry.kind);
    }
}

fn declaration_from_item(item: &Item) -> Option<(DeclarationKind, DeclarationRef<'_>)> {
    match item {
        Item::BindBuiltin(declaration) => Some((
            DeclarationKind::BindBuiltin,
            DeclarationRef::BindBuiltin(declaration),
        )),
        Item::Function(declaration) => Some((
            DeclarationKind::Function,
            DeclarationRef::Function(declaration),
        )),
        Item::Struct(declaration) => {
            Some((DeclarationKind::Struct, DeclarationRef::Struct(declaration)))
        }
        Item::Type(declaration) => Some((DeclarationKind::Type, DeclarationRef::Type(declaration))),
        _ => None,
    }
}

pub fn module_path(package: &ParsedPackage, source_file: &ParsedSourceFile) -> Vec<String> {
    if !matches!(source_file.role, SourceFileRole::Module) {
        return Vec::new();
    }

    let relative_path = source_file
        .path
        .strip_prefix(&package.root_dir)
        .unwrap_or(source_file.path.as_path());
    let relative_source_path = relative_path
        .strip_prefix(Path::new("src"))
        .unwrap_or(relative_path);
    relative_source_path
        .with_extension("")
        .components()
        .filter_map(|component| component.as_os_str().to_str().map(str::to_string))
        .collect()
}

fn file_label(file: &ParsedSourceFile) -> String {
    file.path.display().to_string()
}
