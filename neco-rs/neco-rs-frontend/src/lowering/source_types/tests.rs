use super::*;
use crate::core_ir::{Ownership, ResourceKind, Type, TypeId, verify, verify_owned};
use neco_rs_parser::{NativeLinkMode, ParsedPackage, ParsedSourceFile, SourceFileRole};
use std::path::PathBuf;

fn package(name: &str, files: &[(&str, SourceFileRole, &str)]) -> ParsedPackage {
    let root = PathBuf::from(format!("/tmp/{name}"));
    ParsedPackage {
        root_dir: root.clone(),
        manifest_path: root.join("neco-package.json"),
        manifest: neco_rs_parser::PackageManifest {
            name: name.into(),
            dependencies: vec![],
            felis_lib_entrypoint: None,
            felis_bin_entrypoints: vec![],
            felis_test_entrypoints: vec![],
            native_link_mode: NativeLinkMode::KernelStart,
            native_libraries: vec![],
            native_library_sonames: Default::default(),
        },
        source_files: files
            .iter()
            .map(|(path, role, source)| {
                let (tokens, syntax) = neco_rs_parser::parse_source(source).unwrap();
                ParsedSourceFile {
                    source: None,
                    path: root.join(path),
                    role: role.clone(),
                    tokens,
                    syntax: syntax.unwrap(),
                }
            })
            .collect(),
    }
}
fn declarations(source: &str) -> TypeDeclarations {
    let packages = [package(
        "types",
        &[("src/lib.fe", SourceFileRole::LibraryEntrypoint, source)],
    )];
    TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap()
}
fn term(source: &str) -> Term {
    let (_, syntax) = neco_rs_parser::parse_source(&format!("#fn f : {source} {{ () }}")).unwrap();
    let neco_rs_parser::Item::Function(f) = syntax.unwrap().items.remove(0) else {
        panic!()
    };
    f.ty
}
fn core(source: &str, ty: &str) -> (ConcreteTypes, TypeId) {
    let d = declarations(source);
    let t = d.resolve_term(&term(ty)).unwrap();
    let mut c = ConcreteTypes::new(d);
    let id = c.intern(&t).unwrap();
    verify(c.module()).unwrap();
    verify_owned(c.module()).unwrap();
    (c, id)
}

#[test]
fn nominal_identity_is_captured_from_package_and_module() {
    let packages = [package(
        "library",
        &[
            (
                "src/lib.fe",
                SourceFileRole::LibraryEntrypoint,
                "#struct Empty : Type[0] {}",
            ),
            (
                "src/nested/values.fe",
                SourceFileRole::Module,
                "#type Choice : Type[0] { yes : Choice, no : Choice, }",
            ),
        ],
    )];
    let d = TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap();
    let a = d.resolve_term(&term("Empty")).unwrap();
    assert_eq!(a, d.resolve_term(&term("library::Empty")).unwrap());
    let b = d
        .resolve_term(&term("library::nested::values::Choice"))
        .unwrap();
    let mut c = ConcreteTypes::new(d);
    let empty = c.intern(&a).unwrap();
    let choice = c.intern(&b).unwrap();
    assert!(
        matches!(&c.module().types[empty.0], Type::Struct { name, fields } if name == "library::Empty" && fields.is_empty())
    );
    assert!(
        matches!(&c.module().types[choice.0], Type::Adt { name, variants, .. } if name == "library::nested::values::Choice" && variants[0].name == "yes" && variants[1].name == "no")
    );
    assert_eq!(c.module().ownership(empty), Ownership::Copy);
    verify_owned(c.module()).unwrap();
}

#[test]
fn duplicate_simple_names_keep_distinct_qualified_nominal_identities() {
    for (a, b) in [
        ("#struct Same : Type[0] {}", "#struct Same : Type[0] {}"),
        (
            "#type Same : Type[0] { x : Same, }",
            "#type Same : Type[0] { y : Same, }",
        ),
        (
            "#struct Same : Type[0] {}",
            "#type Same : Type[0] { x : Same, }",
        ),
    ] {
        let packages = [
            package("a", &[("src/lib.fe", SourceFileRole::LibraryEntrypoint, a)]),
            package("b", &[("src/lib.fe", SourceFileRole::LibraryEntrypoint, b)]),
        ];
        let d = TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap();
        let a = d.resolve_term(&term("a::Same")).unwrap();
        let b = d.resolve_term(&term("b::Same")).unwrap();
        assert_ne!(a, b);
        assert!(d.resolve_term(&term("Same")).is_err());
        let mut concrete = ConcreteTypes::new(d);
        let a = concrete.intern(&a).unwrap();
        let b = concrete.intern(&b).unwrap();
        assert_ne!(a, b);
        verify(concrete.module()).unwrap();
        verify_owned(concrete.module()).unwrap();
    }
    assert!(
        TypeDeclarations::collect(&SymbolTable::build(&[package(
            "a",
            &[(
                "src/lib.fe",
                SourceFileRole::LibraryEntrypoint,
                "#struct Same : Type[0] {} #struct Same : Type[0] {}"
            )]
        )]))
        .is_err()
    );
}

#[test]
fn concrete_arguments_and_constructor_parameter_names_are_preserved() {
    let d = declarations(
        "#type Pair : (a : Type[0]) -> (b : Type[0]) -> Type[0] { left : (x : Type[0]) -> (y : Type[0]) -> x -> Pair x y, right : (p : Type[0]) -> (q : Type[0]) -> q -> Pair p q, }",
    );
    let a = d.resolve_term(&term("Pair i32 f32")).unwrap();
    let ConcreteType::Nominal(pair, _) = &a else {
        panic!()
    };
    assert_eq!(d.pattern_slots(*pair, 0).unwrap(), &[None, None, Some(0)]);
    assert_eq!(d.pattern_slots(*pair, 1).unwrap(), &[None, None, Some(0)]);
    let b = d.resolve_term(&term("Pair i64 f32")).unwrap();
    let mut c = ConcreteTypes::new(d);
    let ai = c.intern(&a).unwrap();
    let bi = c.intern(&b).unwrap();
    assert_ne!(ai, bi);
    assert_eq!(ai, c.intern(&a).unwrap());
    let Type::Adt {
        name,
        arguments,
        variants,
    } = &c.module().types[ai.0]
    else {
        panic!()
    };
    assert_eq!(name, "types::Pair");
    assert_eq!(variants[0].fields, vec![arguments[0]]);
    assert_eq!(variants[1].fields, vec![arguments[1]]);
    assert_eq!(c.module().types[arguments[0].0], Type::I32);
    assert_eq!(c.module().types[arguments[1].0], Type::F32);
    verify_owned(c.module()).unwrap();
}

#[test]
fn recursive_copy_and_owned_types_keep_handle_and_shell_boundaries() {
    let (copy, id) = core(
        "#type List : Type[0] { nil : List, next : i32 -> LeakBox List -> List, }",
        "List",
    );
    assert_eq!(copy.module().ownership(id), Ownership::Copy);
    let (mut owned, id) = core(
        "#type Node : Type[0] { leaf : ArrayVL i32 -> Node, branch : Rc Node -> Node, }",
        "Node",
    );
    assert_eq!(owned.module().ownership(id), Ownership::Linear);
    let t = owned.declarations.resolve_term(&term("Node")).unwrap();
    let callbacks = owned.payload_functions(&t).unwrap();
    let count = owned.module().functions.len();
    let again = owned.payload_functions(&t).unwrap();
    assert_eq!(callbacks.clone, again.clone);
    assert_eq!(callbacks.drop, again.drop);
    assert_eq!(count, owned.module().functions.len());
    verify_owned(owned.module()).unwrap();
    let (direct, id) = core(
        "#type Tree : Type[0] { leaf : ArrayVL i32 -> Tree, branch : Tree -> Tree, }",
        "Tree",
    );
    assert_eq!(direct.module().ownership(id), Ownership::Linear);
}

#[test]
fn legacy_rc_modifier_remains_a_separate_owned_handle() {
    for (source, ty) in [
        (
            "#type(rc) List : Type[0] { nil : List, next : i32 -> List -> List, }",
            "List",
        ),
        ("#struct(rc) Box : Type[0] { value : i32, }", "Box"),
    ] {
        let (mut c, id) = core(source, ty);
        let Type::Resource {
            kind: ResourceKind::Rc { name },
            arguments,
        } = &c.module().types[id.0]
        else {
            panic!()
        };
        assert_eq!(name, &format!("types::{ty}"));
        assert_eq!(arguments.len(), 1);
        assert_eq!(c.module().ownership(id), Ownership::Linear);
        let t = c.declarations.resolve_term(&term(ty)).unwrap();
        c.payload_functions(&t).unwrap();
        verify_owned(c.module()).unwrap();
    }
}

#[test]
fn rejected_layouts_leave_the_module_and_type_cache_unchanged() {
    for source in [
        "#struct Cycle : Type[0] { self : Cycle, }",
        "#type Cycle : Type[0] { next : LeakBox (ArrayVL u8) -> Cycle, }",
        "#type Cycle : Type[0] { next : (t : Type[0]) -> t -> Cycle, }",
    ] {
        let d = declarations(source);
        let t = d.resolve_term(&term("Cycle")).unwrap();
        let mut c = ConcreteTypes::new(d);
        let unit = c.intern(&ConcreteType::Unit).unwrap();
        let old_types = c.module().types.clone();
        let old_cache = c.types.clone();
        assert!(c.intern(&t).is_err(), "{source}");
        assert_eq!(c.module().types, old_types);
        assert_eq!(c.types, old_cache);
        assert_eq!(c.intern(&ConcreteType::Unit).unwrap(), unit);
        assert!(c.intern(&t).is_err());
        verify_owned(c.module()).unwrap();
    }
}

#[test]
fn no_type_id_is_assigned_to_compile_time_or_unspecialized_types() {
    let d = declarations(
        "#type Option : (t : Type[0]) -> Type[0] { none : (t : Type[0]) -> Option t, some : (t : Type[0]) -> t -> Option t, }",
    );
    for ty in [
        "Option",
        "Option i32 i64",
        "unknown",
        "Rc",
        "LeakBox i32 i64",
        "Array i32 -1i32",
    ] {
        assert!(d.resolve_term(&term(ty)).is_err(), "{ty}");
    }
    let metadata = d.resolve_term(&term("Type[0]")).unwrap();
    assert_eq!(metadata, ConcreteType::Type);
    let mut types = ConcreteTypes::new(d.clone());
    assert!(types.intern(&metadata).is_err());
    assert!(types.module().types.is_empty());
    assert_eq!(d.resolve(&SourceType::Never).unwrap(), ConcreteType::Never);
    assert!(d.resolve(&SourceType::Named("t".into(), vec![])).is_err());
}

#[test]
fn builtin_type_aliases_share_the_normal_checker_parser() {
    let d = declarations(
        "#bind_builtin \"i32\" #as int; #bind_builtin \"ArrayVL\" #as Buffer; #type Wrapped : Type[0] { value : Buffer int -> Wrapped, }",
    );
    let a = d.resolve_term(&term("Wrapped")).unwrap();
    let mut c = ConcreteTypes::new(d);
    let id = c.intern(&a).unwrap();
    let Type::Adt { variants, .. } = &c.module().types[id.0] else {
        panic!()
    };
    let Type::Resource {
        kind: ResourceKind::ArrayVl,
        arguments,
    } = &c.module().types[variants[0].fields[0].0]
    else {
        panic!()
    };
    assert_eq!(c.module().types[arguments[0].0], Type::I32);
    verify_owned(c.module()).unwrap();
}

#[test]
fn empty_and_single_element_tuples_do_not_become_nominal_structs() {
    let d = declarations("#struct Empty : Type[0] {} #struct Record : Type[0] { value : i32, }");
    let types = [
        ConcreteType::Unit,
        ConcreteType::Tuple(vec![]),
        ConcreteType::Tuple(vec![ConcreteType::Scalar("i32".into())]),
        d.resolve_term(&term("Empty")).unwrap(),
        d.resolve_term(&term("Record")).unwrap(),
    ];
    let mut c = ConcreteTypes::new(d);
    let ids = types
        .iter()
        .map(|t| c.intern(t).unwrap())
        .collect::<Vec<_>>();
    for (i, a) in ids.iter().enumerate() {
        for b in &ids[..i] {
            assert_ne!(a, b);
        }
    }
    assert!(matches!(&c.module().types[ids[2].0], Type::Tuple(fields) if fields.len() == 1));
    verify_owned(c.module()).unwrap();
}

#[test]
fn unsupported_cleanup_is_transactional_even_after_successful_interning() {
    let d = declarations("#type Holder : Type[0] { hold : ArrayVL (Rc i32) -> Holder, }");
    let t = d.resolve_term(&term("Holder")).unwrap();
    let mut c = ConcreteTypes::new(d);
    c.intern(&t).unwrap();
    let old_types = c.module().types.clone();
    assert!(c.payload_functions(&t).is_err());
    assert!(c.module().functions.is_empty());
    assert_eq!(c.module().types, old_types);
    assert!(c.callbacks.is_empty());
    verify_owned(c.module()).unwrap();
}

#[test]
fn nominal_ids_cannot_be_reused_with_a_different_declaration_registry() {
    let a = declarations("#struct Record : Type[0] { a : i32, }");
    let b = declarations("#struct Record : Type[0] { b : i64, }");
    let foreign = a.resolve_term(&term("Record")).unwrap();
    let local = b.resolve_term(&term("Record")).unwrap();
    let mut c = ConcreteTypes::new(b);
    assert!(c.intern(&foreign).is_err());
    assert!(c.module().types.is_empty());
    let id = c.intern(&local).unwrap();
    let Type::Struct { fields, .. } = &c.module().types[id.0] else {
        panic!()
    };
    assert_eq!(c.module().types[fields[0].0], Type::I64);
}

#[test]
fn declaration_collection_checks_functions_without_runtime_state() {
    let packages = [package(
        "check",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            r#"
        #type Box : (t : Type[0]) -> Type[0] { box : (t : Type[0]) -> t -> Box t, }
        #fn identity : (t : Type[0]) -> (x : Box t) -> Box t { x }
        #fn add : (x : i32) -> i32 { i32_add x 1i32 }
        #fn unused : i32 { #if false { 2147483648i32 } #else { 0i32 } }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    assert!(super::super::ownership::check(&declarations.context()).is_err());
    let t = declarations.types.resolve_term(&term("Box i32")).unwrap();
    let mut c = ConcreteTypes::new(declarations.types);
    c.intern(&t).unwrap();
    verify_owned(c.module()).unwrap();
}

#[test]
fn validated_generic_signatures_keep_declaring_identity_and_runtime_types() {
    let packages = [package(
        "generic",
        &[(
            "src/functions.fe",
            SourceFileRole::Module,
            r#"
        #type Wrap : (t : Type[0]) -> Type[0] { wrap : (t : Type[0]) -> t -> Wrap t, }
        #fn identity : (t : Type[0]) -> (x : Wrap t) -> Wrap t { x }
        #fn memory : (t : Type[0]) -> (xs : ArrayVL t) -> (ArrayVL t, i32) { array_len xs }
        #fn read_element : (t : Type[0]) -> (xs : ArrayVL t) -> (ArrayVL t, t) { array_get xs 0i32 }
        #fn share_element : (t : Type[0]) -> (xs : ArrayVL t) -> (ArrayVL t, t) { array_share_get xs 0i32 }
        #fn exit : (code : i32) -> () #with IO { #let _ : () <- IO::sys_exit code; () }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let checked = declarations.validate().unwrap();
    let int = ConcreteType::Scalar("i32".into());
    let s = checked
        .specialize_signature("identity", std::slice::from_ref(&int))
        .unwrap();
    assert_eq!(s.identity.qualified(), "generic::functions::identity");
    assert_eq!(s.arguments, vec![int.clone()]);
    assert_eq!(s.parameters.len(), 1);
    assert_eq!(Some(&s.parameters[0]), s.result.as_ref());
    assert_eq!(s.target, crate::core_ir::Target::Cpu);
    assert!(!s.io);
    let mut c = ConcreteTypes::new(checked.type_declarations().clone());
    c.intern(s.result.as_ref().unwrap()).unwrap();
    verify_owned(c.module()).unwrap();
    assert!(checked.specialize_signature("identity", &[]).is_err());
    assert!(
        checked
            .specialize_signature("identity", &[int.clone(), int.clone()])
            .is_err()
    );
    checked
        .specialize_signature("memory", std::slice::from_ref(&int))
        .unwrap();
    // Storage-only ArrayVL operations now preserve concrete Rc payload identity.
    let rc_memory = checked
        .specialize_signature("memory", &[ConcreteType::Rc(Box::new(int.clone()))])
        .unwrap();
    assert!(
        checked
            .specialize_signature("read_element", &[ConcreteType::Rc(Box::new(int.clone()))])
            .is_err()
    );
    assert!(
        checked
            .specialize_signature("share_element", std::slice::from_ref(&int))
            .is_err()
    );
    checked
        .specialize_signature("share_element", &[ConcreteType::Rc(Box::new(int.clone()))])
        .unwrap();
    assert_eq!(
        rc_memory.parameters,
        vec![ConcreteType::Array(
            Box::new(ConcreteType::Rc(Box::new(int.clone()))),
            None
        )]
    );
    assert!(
        checked
            .specialize_signature("memory", &[ConcreteType::Scalar("bool".into())])
            .is_err()
    );
    checked
        .specialize_signature("memory", &[ConcreteType::LeakBox(Box::new(int.clone()))])
        .unwrap();
    let s = checked.specialize_signature("exit", &[]).unwrap();
    assert!(s.io);
    assert_eq!(s.parameters, vec![int]);
    assert_eq!(s.result, Some(ConcreteType::Unit));
}

#[test]
fn qualified_builtin_type_aliases_resolve_from_declaration_entries() {
    let packages = [package(
        "lib",
        &[(
            "src/primitive.fe",
            SourceFileRole::Module,
            r#"
        #bind_builtin "i32" #as Int;
        #bind_builtin "ArrayVL" #as Buffer;
        #type Payload : Type[0] { payload : lib::primitive::Buffer lib::primitive::Int -> Payload, }
    "#,
        )],
    )];
    let d = TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap();
    let ty = d.resolve_term(&term("Payload")).unwrap();
    let mut c = ConcreteTypes::new(d);
    let id = c.intern(&ty).unwrap();
    let Type::Adt { variants, .. } = &c.module().types[id.0] else {
        panic!()
    };
    let Type::Resource { arguments, .. } = &c.module().types[variants[0].fields[0].0] else {
        panic!()
    };
    assert_eq!(c.module().types[arguments[0].0], Type::I32);
    verify_owned(c.module()).unwrap();
}

#[test]
fn expanding_generic_recursion_is_detected_and_does_not_publish_pending_types() {
    let d = declarations(
        "#type Spiral : (t : Type[0]) -> Type[0] { next : (t : Type[0]) -> Spiral (Spiral t) -> Spiral t, }",
    );
    let t = d.resolve_term(&term("Spiral i32")).unwrap();
    let mut c = ConcreteTypes::new(d);
    let err = c.intern(&t).unwrap_err();
    assert!(
        err.to_string()
            .contains("non-finite concrete nominal expansion"),
        "{err}"
    );
    assert!(c.module().types.is_empty());
    assert!(c.types.is_empty());
}

#[test]
fn an_unused_non_runtime_declaration_does_not_narrow_source_collection() {
    // The old collector allows declarations not instantiated at runtime. The
    // interner may reject them when requested, but collection must remain lazy.
    let packages = [package(
        "unused",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            "#struct Unused : Type[0] { call : i32 -> i32, } #fn value : i32 { 37i32 }",
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let checked = declarations.validate().unwrap();
    checked.specialize_signature("value", &[]).unwrap();
    let t = checked
        .type_declarations()
        .resolve_term(&term("Unused"))
        .unwrap();
    let mut c = ConcreteTypes::new(checked.type_declarations().clone());
    let Error::Diagnostic(diagnostic) = c.intern(&t).unwrap_err() else {
        panic!("expected an annotation diagnostic from the layout parser");
    };
    assert_eq!(diagnostic.code, "ETYPE002");
    assert_eq!(diagnostic.expected.as_deref(), Some(KIND_ANNOTATION_SHAPE));
    assert!(diagnostic.primary.is_none());
    assert!(diagnostic.related.is_empty());
    assert!(c.module().types.is_empty());
}

#[test]
fn nominal_layout_reports_the_constructor_that_owns_the_rejected_payload() {
    let source =
        "#type Choice : Type[0] { good : Choice, broken : (p : Type[0] -> i32) -> Choice, }";
    let mut package = package(
        "types",
        &[("src/lib.fe", SourceFileRole::LibraryEntrypoint, source)],
    );
    package.source_files[0].source = Some(neco_rs_parser::source_map::SourceText::new(source));
    let packages = [package];
    let types = TypeDeclarations::collect(&SymbolTable::build(&packages)).unwrap();
    let choice = types.resolve_term(&term("Choice")).unwrap();
    let ConcreteType::Nominal(id, _) = choice else {
        panic!("expected a nominal type");
    };
    let mut concrete = ConcreteTypes::new(types.clone());
    for error in [
        types.variant_fields(id, &[], 1).unwrap_err(),
        types.contains_metadata(&choice).unwrap_err(),
        concrete.intern(&choice).unwrap_err(),
    ] {
        let Error::Diagnostic(d) = error else {
            panic!("expected an annotation diagnostic, got {error}");
        };
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(d.expected.as_deref(), Some(KIND_ANNOTATION_SHAPE));
        let primary = d.primary.unwrap().span;
        assert_eq!(d.sources.snippet(primary).unwrap(), "i32");
        assert_eq!(
            d.sources.file(primary.file).unwrap().logical_name,
            "types/src/lib.fe"
        );
        assert_eq!(d.related.len(), 1);
        let constructor = d.related[0].span;
        assert_eq!(constructor.file, primary.file);
        assert_eq!(d.sources.snippet(constructor).unwrap(), "broken");
    }
    assert!(concrete.module().types.is_empty());
}

#[test]
fn checked_body_preserves_all_branches_types_and_resolved_calls() {
    use super::super::checked_source::{CheckedNodeKind, ResolvedCall};
    let packages = [package(
        "checked",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            r#"
        #bind_builtin "i32_add" #as add;
        #type Choice : Type[0] { yes : i32 -> Choice, no : Choice, }
        #fn helper : (x : i32) -> i32 { add x 1i32 }
        #fn value : i32 {
            #let choice = Choice::yes 3i32;
            #match choice {
                Choice::yes n => #if true { helper n } #else { add n 7i32 },
                Choice::no => 0i32,
            }
        }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let checked = declarations
        .validate()
        .unwrap()
        .checked_function("value")
        .unwrap();
    assert_eq!(checked.identity.qualified(), "checked::value");
    assert_eq!(
        checked.nodes()[checked.root().0].ty,
        SourceType::Scalar("i32".into())
    );
    assert!(
        matches!(&checked.nodes()[checked.root().0].kind, CheckedNodeKind::Block(b) if b.tail.is_some())
    );
    let mut calls = vec![];
    let mut branches = 0;
    let mut visited = vec![false; checked.nodes().len()];
    fn visit(
        checked: &super::super::checked_source::CheckedFunction,
        id: super::super::checked_source::CheckedNodeId,
        visited: &mut [bool],
    ) {
        assert!(!visited[id.0]);
        visited[id.0] = true;
        for child in &checked.nodes()[id.0].children {
            assert!(child.0 > id.0);
            visit(checked, *child, visited);
        }
    }
    visit(&checked, checked.root(), &mut visited);
    assert!(visited.iter().all(|x| *x));
    for (index, node) in checked.nodes().iter().enumerate() {
        if let Some(call) = checked.call(super::super::checked_source::CheckedNodeId(index)) {
            calls.push(call.clone());
        }
        match &node.kind {
            CheckedNodeKind::Branch(b) => {
                assert!(b.else_branch.is_some());
                branches += 1;
            }
            CheckedNodeKind::Expression(t) => {
                let _ = t;
            }
            CheckedNodeKind::Statement(s) => {
                let _ = s;
            }
            _ => {}
        }
    }
    assert_eq!(branches, 1);
    assert!(
        calls.iter().any(
            |c| matches!(c, ResolvedCall::Function(id) if id.qualified() == "checked::helper")
        )
    );
    assert!(
        calls
            .iter()
            .any(|c| matches!(c, ResolvedCall::Builtin(id) if id == "i32_add"))
    );
    assert!(calls.iter().any(|c| matches!(c, ResolvedCall::Constructor { declaration, variant } if declaration.qualified() == "checked::Choice" && *variant == 0)));
    // The constant-unselected arm is still represented and checked.
    assert!(
        checked
            .nodes()
            .iter()
            .any(|n| n.constant == Some(crate::core_ir::Constant::I32(7)))
    );
}

#[test]
fn checked_loop_keeps_left_to_right_state_inputs_and_nonreturning_edges() {
    use super::super::checked_source::CheckedNodeKind;
    let packages = [package(
        "checked",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            r#"
        #fn value : (start : i32) -> (i32, i32) {
            #loop (a : i32 = start) (b : i32 = i32_add start 1i32) {
                #if i32_gt a 3i32 { #break (a, b); };
                #continue b (i32_add a 1i32);
            }
        }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let checked = declarations
        .validate()
        .unwrap()
        .checked_function("value")
        .unwrap();
    let node = checked
        .nodes()
        .iter()
        .find(|n| matches!(n.kind, CheckedNodeKind::Loop(_)))
        .unwrap();
    let CheckedNodeKind::Loop(l) = &node.kind else {
        panic!()
    };
    assert_eq!(l.parameters[0].binder.name, "a");
    assert_eq!(l.parameters[1].binder.name, "b");
    assert_eq!(
        node.ty,
        SourceType::Tuple(vec![SourceType::Scalar("i32".into()); 2])
    );
    assert!(
        matches!(&checked.nodes()[node.children[0].0].kind, CheckedNodeKind::Expression(Term::Path(p)) if p.segments[0].lexeme == "start")
    );
    assert!(matches!(
        &checked.nodes()[node.children[1].0].kind,
        CheckedNodeKind::Expression(Term::Application { .. })
    ));
    assert!(checked.nodes().iter().any(|n| matches!(
        &n.kind,
        CheckedNodeKind::Statement(neco_rs_parser::Statement::Continue(_))
    ) && n.ty == SourceType::Never));
    assert!(checked.nodes().iter().any(|n| matches!(
        &n.kind,
        CheckedNodeKind::Statement(neco_rs_parser::Statement::Break(_))
    ) && n.ty == SourceType::Never));
}

#[test]
fn checked_calls_keep_compile_time_arguments_separate_from_runtime_children() {
    use super::super::checked_source::{CheckedNodeId, ResolvedCall};
    let packages = [package(
        "checked",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            r#"
        #type Box : (t : Type[0]) -> Type[0] { box : (t : Type[0]) -> t -> Box t, }
        #fn wrap : (t : Type[0]) -> (x : t) -> Box t { Box::box t x }
        #fn value : Box i32 { wrap i32 37i32 }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let proof = declarations.validate().unwrap();
    let checked = proof.checked_function("value").unwrap();
    let (index, node) = checked
        .nodes()
        .iter()
        .enumerate()
        .find(|(i, _)| {
            matches!(
                checked.call(CheckedNodeId(*i)),
                Some(ResolvedCall::Function(_))
            )
        })
        .unwrap();
    assert_eq!(node.type_arguments, vec![SourceType::Scalar("i32".into())]);
    assert_eq!(node.children.len(), 1);
    assert_eq!(
        checked.nodes()[node.children[0].0].constant,
        Some(crate::core_ir::Constant::I32(37))
    );
    assert!(
        matches!(checked.call(CheckedNodeId(index)), Some(ResolvedCall::Function(identity)) if identity.qualified() == "checked::wrap")
    );
    let generic = proof.checked_function("wrap").unwrap();
    let node = generic
        .nodes()
        .iter()
        .find(|n| !n.type_arguments.is_empty())
        .unwrap();
    assert_eq!(
        node.type_arguments,
        vec![SourceType::Named("t".into(), vec![])]
    );
    assert_eq!(node.children.len(), 1);
    assert_eq!(
        node.ty,
        SourceType::Named("Box".into(), vec![SourceType::Named("t".into(), vec![])])
    );
}

#[test]
fn checked_numeric_constants_keep_widths_and_float_bits_without_folding_calls() {
    use crate::core_ir::Constant;
    let source = r#"
        #fn ints : (i32, i64, u8, f32, bool) { (-2147483648i32, -0x8000000000000000i64, 255u8, -0.0f32, true) }
        #fn bitcast : f32 { f32_from_bits_i32 0x7f800025i32 }
    "#;
    let packages = [package(
        "numbers",
        &[("src/lib.fe", SourceFileRole::LibraryEntrypoint, source)],
    )];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let proof = declarations.validate().unwrap();
    let checked = proof.checked_function("ints").unwrap();
    let constants = checked
        .nodes()
        .iter()
        .filter_map(|n| n.constant.clone())
        .collect::<Vec<_>>();
    assert_eq!(
        constants,
        vec![
            Constant::I32(i32::MIN),
            Constant::I64(i64::MIN),
            Constant::U8(255),
            Constant::F32Bits(0x80000000),
            Constant::Bool(true)
        ]
    );
    let checked = proof.checked_function("bitcast").unwrap();
    let call = checked.nodes().iter().find(|n| n.call.is_some()).unwrap();
    assert_eq!(call.constant, None);
    assert!(
        checked
            .nodes()
            .iter()
            .any(|n| n.constant == Some(Constant::I32(0x7f800025)))
    );
}

#[test]
fn resolved_builtins_do_not_collide_with_local_functions_and_bindings() {
    use super::super::checked_source::{CheckedNodeId, ResolvedCall};
    let packages = [
        package(
            "primitive",
            &[(
                "src/array.fe",
                SourceFileRole::Module,
                "#bind_builtin \"array_get\" #as array_get;",
            )],
        ),
        package(
            "app",
            &[(
                "src/lib.fe",
                SourceFileRole::LibraryEntrypoint,
                r#"
            #fn array_get : (n : i32) -> i32 { i32_add n 1i32 }
            #fn local : (array_get : i32) -> i32 { array_get }
            #fn value : i32 {
                #let array = arrayvl_new i32 1i32;
                #let (array, n) = primitive::array::array_get array 0i32;
                #let _ : () = array_free array;
                i32_add (array_get n) (local 3i32)
            }
        "#,
            )],
        ),
    ];
    let symbols = SymbolTable::build(&packages);
    let declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let proof = declarations.validate().unwrap();
    let checked = proof.checked_function("value").unwrap();
    let calls = checked
        .nodes()
        .iter()
        .enumerate()
        .filter_map(|(i, _)| checked.call(CheckedNodeId(i)))
        .collect::<Vec<_>>();
    assert!(
        calls
            .iter()
            .any(|c| matches!(c, ResolvedCall::Builtin(id) if id == "array_get"))
    );
    assert!(
        calls
            .iter()
            .any(|c| matches!(c, ResolvedCall::Function(id) if id.qualified() == "app::array_get"))
    );
    let local = proof.checked_function("local").unwrap();
    assert!(local.nodes().iter().all(|n| n.call.is_none()));
    let new = checked.nodes().iter().find(|n| matches!(&n.call, Some(super::super::checked_source::SourceCall::Builtin(id)) if id == "arrayvl_new")).unwrap();
    assert_eq!(new.type_arguments, vec![SourceType::Scalar("i32".into())]);
    assert_eq!(new.children.len(), 1);
}

#[test]
fn checked_nominal_nodes_and_pattern_variants_resolve_before_core_interning() {
    use super::super::checked_source::{CheckedNodeId, ResolvedPattern};
    let packages = [package(
        "identity",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            r#"
        #type Box : (t : Type[0]) -> Type[0] { box : (t : Type[0]) -> t -> Box t, }
        #fn wrap : (t : Type[0]) -> (x : t) -> Box t { Box::box t x }
        #fn value : i32 { #match Box::box i32 37i32 { Box::box _ n => n, } }
    "#,
        )],
    )];
    let symbols = SymbolTable::build(&packages);
    let source_declarations =
        super::super::source_context::SourceDeclarations::collect(&packages, &symbols).unwrap();
    let proof = source_declarations.validate().unwrap();
    let checked = proof.checked_function("wrap").unwrap();
    let resolved = checked.node_type(checked.root());
    assert!(
        matches!(resolved, ResolvedSourceType::Nominal(_, args) if matches!(args.as_slice(), [ResolvedSourceType::Parameter(n, args)] if n == "t" && args.is_empty()))
    );
    let int = ConcreteType::Scalar("i32".into());
    let concrete = proof
        .type_declarations()
        .concretize_checked(resolved, &HashMap::from([("t".into(), int)]))
        .unwrap();
    let mut c = ConcreteTypes::new(proof.type_declarations().clone());
    let id = c.intern(&concrete).unwrap();
    assert!(matches!(&c.module().types[id.0], Type::Adt { name, .. } if name == "identity::Box"));
    assert!(
        proof
            .type_declarations()
            .concretize_checked(resolved, &HashMap::new())
            .is_err()
    );
    let checked = proof.checked_function("value").unwrap();
    let (_, patterns) = checked
        .nodes()
        .iter()
        .enumerate()
        .find_map(|(i, _)| checked.patterns(CheckedNodeId(i)).map(|p| (i, p)))
        .unwrap();
    assert!(
        matches!(patterns, [ResolvedPattern::Constructor { declaration, variant, fields }] if declaration.qualified() == "identity::Box" && *variant == 0 && fields == &[ResolvedPattern::Wildcard, ResolvedPattern::Binding("n".into())])
    );
    let generic = proof.checked_function("wrap").unwrap();
    let (i, _) = generic
        .nodes()
        .iter()
        .enumerate()
        .find(|(_, n)| !n.type_arguments.is_empty())
        .unwrap();
    assert_eq!(
        generic.type_arguments(CheckedNodeId(i)),
        &[ResolvedSourceType::Parameter("t".into(), vec![])]
    );
    let other =
        declarations("#type Box : (t : Type[0]) -> Type[0] { box : (t : Type[0]) -> t -> Box t, }");
    assert!(
        other
            .concretize_checked(
                resolved,
                &HashMap::from([("t".into(), ConcreteType::Scalar("i32".into()))])
            )
            .is_err()
    );
}

#[test]
fn checked_non_runtime_device_and_io_types_keep_distinct_contracts() {
    let d = declarations("");
    let resolved = d
        .resolve_checked(&SourceType::Type, &Default::default())
        .unwrap();
    let ty = d.concretize_checked(&resolved, &HashMap::new()).unwrap();
    assert_eq!(ty, ConcreteType::Type);
    assert!(ConcreteTypes::new(d.clone()).intern(&ty).is_err());
    let resolved = d
        .resolve_checked(&SourceType::Never, &Default::default())
        .unwrap();
    let never = d.concretize_checked(&resolved, &HashMap::new()).unwrap();
    assert_eq!(never, ConcreteType::Never);
    let mut types = ConcreteTypes::new(d.clone());
    let id = types.intern(&never).unwrap();
    assert_eq!(types.module().types[id.0], crate::core_ir::Type::Never);
    // This is a result contract marker, not an inhabited runtime operand.
    for name in ["ArrayVLPTX", "DeviceView"] {
        let resolved = d
            .resolve_checked(
                &SourceType::Named(name.into(), vec![SourceType::Scalar("f32".into())]),
                &Default::default(),
            )
            .unwrap();
        assert!(matches!(
            resolved,
            ResolvedSourceType::DeviceOwner(_) | ResolvedSourceType::DeviceView(_)
        ));
        let concrete = d.concretize_checked(&resolved, &HashMap::new()).unwrap();
        let mut c = ConcreteTypes::new(d.clone());
        let id = c.intern(&concrete).unwrap();
        let expected = if name == "DeviceView" {
            ResourceKind::DeviceView
        } else {
            ResourceKind::ArrayVlPtx
        };
        assert!(
            matches!(&c.module().types[id.0], Type::Resource { kind, .. } if *kind == expected)
        );
        assert_eq!(c.module().ownership(id), Ownership::Linear);
    }
    for name in ["StaticBytes", "FileDescriptor"] {
        let resolved = d
            .resolve_checked(&SourceType::Scalar(name.into()), &Default::default())
            .unwrap();
        let concrete = d.concretize_checked(&resolved, &HashMap::new()).unwrap();
        let mut c = ConcreteTypes::new(d.clone());
        let id = c.intern(&concrete).unwrap();
        assert_eq!(
            c.module().types[id.0],
            if name == "StaticBytes" {
                Type::StaticBytes
            } else {
                Type::FileDescriptor
            }
        );
    }
}

#[test]
fn struct_field_order_and_variant_order_are_declaration_metadata() {
    let d = declarations(
        "#struct Record : Type[0] { z : i32, a : i64, } #type Choice : Type[0] { z : Choice, a : Choice, }",
    );
    let ConcreteType::Nominal(record, _) = d.resolve_term(&term("Record")).unwrap() else {
        panic!()
    };
    assert_eq!(d.identity(record).unwrap().qualified(), "types::Record");
    assert_eq!(d.struct_field_index(record, "z").unwrap(), 0);
    assert_eq!(d.struct_field_index(record, "a").unwrap(), 1);
    assert!(d.struct_field_index(record, "unknown").is_err());
    assert!(d.variant_index(record, "z").is_err());
    let ConcreteType::Nominal(choice, _) = d.resolve_term(&term("Choice")).unwrap() else {
        panic!()
    };
    assert_eq!(d.variant_index(choice, "z").unwrap(), 0);
    assert_eq!(d.variant_index(choice, "a").unwrap(), 1);
    assert!(d.struct_field_index(choice, "z").is_err());
}

#[test]
fn finite_deep_type_is_not_an_expanding_nominal_recursion() {
    let d = declarations(
        "#type List : (t : Type[0]) -> Type[0] { nil : (t : Type[0]) -> List t, cons : (t : Type[0]) -> t -> Rc (List t) -> List t, }",
    );
    let scalar = ConcreteType::Scalar("i32".into());
    let mut deep = scalar.clone();
    for _ in 0..256 {
        deep = ConcreteType::Tuple(vec![deep]);
    }
    let mut types = ConcreteTypes::new(d.clone());
    let id = types.intern(&deep).unwrap();
    assert!(matches!(types.module().types[id.0], Type::Tuple(_)));
    let list = d.names["List"];
    let nested = ConcreteType::Nominal(list, vec![ConcreteType::Nominal(list, vec![scalar])]);
    types.intern(&nested).unwrap();
    verify_owned(types.module()).unwrap();
}

#[test]
fn finite_deep_nominal_arguments_are_prepared_in_postorder() {
    let d = declarations(
        "#type Wrap : (T : Type[0]) -> Type[0] { wrap : (T : Type[0]) -> T -> Wrap T, }",
    );
    let id = d.names["Wrap"];
    let mut source = ConcreteType::Scalar("i32".into());
    for _ in 0..160 {
        source = ConcreteType::Nominal(id, vec![source]);
    }
    let mut types = ConcreteTypes::new(d);
    types.intern(&source).unwrap();
    verify_owned(types.module()).unwrap();
}
#[test]
fn expanding_type_arguments_with_permuted_parameters_are_transactional() {
    let d = declarations(
        "#type Spiral : (a : Type[0]) -> (b : Type[0]) -> Type[0] { next : (a : Type[0]) -> (b : Type[0]) -> Spiral b (a,a) -> Spiral a b, }",
    );
    let source = ConcreteType::Nominal(
        d.names["Spiral"],
        vec![
            ConcreteType::Scalar("i32".into()),
            ConcreteType::Scalar("f32".into()),
        ],
    );
    let mut types = ConcreteTypes::new(d);
    let preserved = ConcreteType::Scalar("u32".into());
    let preserved_id = types.intern(&preserved).unwrap();
    let old_module_types = types.module().types.clone();
    let old_type_cache = types.types.clone();
    assert!(
        types
            .intern(&source)
            .err()
            .unwrap()
            .to_string()
            .contains("non-finite concrete nominal expansion")
    );
    assert_eq!(types.module().types, old_module_types);
    assert_eq!(types.types, old_type_cache);
    assert_eq!(types.type_id(&preserved), Some(preserved_id));
    assert!(types.expanding.is_empty());
}

#[test]
fn constant_recursive_type_reset_can_enlarge_once_and_still_be_finite() {
    let d = declarations(
        "#type Stop : (T : Type[0]) -> Type[0] { next : (T : Type[0]) -> Rc (Stop (i32,i32)) -> Stop T, }",
    );
    let source = ConcreteType::Nominal(d.names["Stop"], vec![ConcreteType::Scalar("i32".into())]);
    let mut types = ConcreteTypes::new(d);
    types.intern(&source).unwrap();
    verify_owned(types.module()).unwrap();
    assert_eq!(
        types
            .module()
            .types
            .iter()
            .filter(|t| matches!(t,Type::Adt{name,..} if name=="types::Stop"))
            .count(),
        2
    );
}

#[test]
fn nominal_constructor_identity_and_kind_metadata_have_no_core_operand() {
    let d = declarations(
        "#type Maybe : Type[0] -> Type[0] { none : (T : Type[0]) -> Maybe T, some : (T : Type[0]) -> T -> Maybe T, }",
    );
    let identity = d.type_constructor("Maybe").unwrap();
    let constructor = d
        .resolve(&SourceType::Constructor(identity.clone()))
        .unwrap();
    let mut interner = ConcreteTypes::new(d.clone());
    assert!(interner.intern(&constructor).is_err());
    assert!(
        interner
            .intern(&ConcreteType::Kind(FrontendKind::unary()))
            .is_err()
    );
    let erased = interner
        .intern(&ConcreteType::Tuple(vec![
            ConcreteType::Kind(FrontendKind::unary()),
            ConcreteType::Scalar("i32".into()),
        ]))
        .unwrap();
    let Type::Tuple(fields) = &interner.module().types[erased.0] else {
        panic!("tuple layout")
    };
    assert_eq!(fields.len(), 1);
    assert_eq!(interner.module().types[fields[0].0], Type::I32);
    let foreign = declarations("");
    assert!(foreign.resolve(&SourceType::Constructor(identity)).is_err());
    assert!(foreign.to_source(&constructor).is_err());
    verify(interner.module()).unwrap();
    verify_owned(interner.module()).unwrap();
}

#[test]
fn frontend_builtin_constructors_have_checked_kind_and_no_core_operand() {
    let d = declarations("");
    assert_eq!(
        parse_type(&term("Type[0] -> Type[0]"), &HashMap::new()).unwrap(),
        SourceType::Kind(FrontendKind::unary())
    );
    for identity in [TypeConstructor::Rc, TypeConstructor::LeakBox] {
        let constructor = d
            .resolve(&SourceType::Constructor(identity.clone()))
            .unwrap();
        assert_eq!(
            d.to_source(&constructor).unwrap(),
            SourceType::Constructor(identity.clone())
        );
        let application = d
            .concretize_checked(
                &ResolvedSourceType::Parameter(
                    "F".into(),
                    vec![ResolvedSourceType::Scalar("i32".into())],
                ),
                &HashMap::from([("F".into(), constructor.clone())]),
            )
            .unwrap();
        assert_eq!(
            application,
            match identity {
                TypeConstructor::Rc =>
                    ConcreteType::Rc(Box::new(ConcreteType::Scalar("i32".into()))),
                TypeConstructor::LeakBox =>
                    ConcreteType::LeakBox(Box::new(ConcreteType::Scalar("i32".into()))),
                TypeConstructor::Nominal(_, _) => unreachable!(),
            }
        );
        let mut types = ConcreteTypes::new(d.clone());
        let before = format!("{:?}", types.module());
        assert!(
            types
                .intern(&constructor)
                .unwrap_err()
                .to_string()
                .contains("no runtime operand")
        );
        assert_eq!(format!("{:?}", types.module()), before);
        assert!(types.type_id(&constructor).is_none());
        let id = types.intern(&application).unwrap();
        assert_eq!(
            types.module().ownership(id),
            match identity {
                TypeConstructor::Rc => Ownership::Linear,
                TypeConstructor::LeakBox => Ownership::Copy,
                TypeConstructor::Nominal(_, _) => unreachable!(),
            }
        );
        verify(types.module()).unwrap();
        verify_owned(types.module()).unwrap();
    }
}

#[test]
fn frontend_kinds_preserve_domains_results_and_universes() {
    let kind = |source| parse_type(&term(source), &HashMap::new()).unwrap();
    let unary = kind("Type[0] -> Type[0]");
    for source in [
        "(Type[0] -> Type[0]) -> Type[0]",
        "Type[1] -> Type[0]",
        "Type[0] -> Type[1]",
    ] {
        let other = kind(source);
        assert_ne!(unary, other, "{source}");
        let ConcreteType::Kind(model) = declarations("").resolve(&other).unwrap() else {
            panic!("frontend kind")
        };
        assert_eq!(model.arity(), 1);
        assert!(!model.first_order_zero());
        assert!(
            ConcreteTypes::new(declarations(""))
                .intern(&ConcreteType::Kind(model))
                .is_err()
        );
    }
}

#[test]
fn standalone_nonzero_universe_is_not_erased_to_type_zero() {
    let one = parse_type(&term("Type[1]"), &HashMap::new()).unwrap();
    assert_eq!(one, SourceType::Kind(FrontendKind::Universe(1)));
    assert_ne!(one, parse_type(&term("Type[0]"), &HashMap::new()).unwrap());
    let d = declarations("");
    let concrete = d.resolve(&one).unwrap();
    assert_eq!(concrete, ConcreteType::Kind(FrontendKind::Universe(1)));
    assert!(ConcreteTypes::new(d).intern(&concrete).is_err());
    assert!(FrontendKind::successor(u64::MAX).is_err());
    assert_ne!(
        parse_type(&term("Type[1] -> Type[0]"), &HashMap::new()).unwrap(),
        parse_type(&term("Type[0] -> Type[0]"), &HashMap::new()).unwrap()
    );
}

#[test]
fn higher_nominal_kind_arguments_retain_identity_without_core_operands() {
    let d = declarations(
        "#type Phantom : (F : Type[0] -> Type[0]) -> Type[0] { value : (F : Type[0] -> Type[0]) -> i32 -> Phantom F, }",
    );
    let rc = d.resolve_term(&term("Phantom Rc")).unwrap();
    let leak = d.resolve_term(&term("Phantom LeakBox")).unwrap();
    assert_ne!(rc, leak);
    assert!(d.resolve_term(&term("Phantom i32")).is_err());
    let mut types = ConcreteTypes::new(d);
    let rc_id = types.intern(&rc).unwrap();
    let leak_id = types.intern(&leak).unwrap();
    assert_ne!(rc_id, leak_id);
    for id in [rc_id, leak_id] {
        let Type::Adt {
            arguments,
            variants,
            ..
        } = &types.module().types[id.0]
        else {
            panic!("nominal")
        };
        assert!(
            arguments.is_empty(),
            "kind arguments have no runtime TypeId"
        );
        assert_eq!(variants[0].fields.len(), 1);
        assert_eq!(types.module().types[variants[0].fields[0].0], Type::I32);
    }
    assert!(
        types
            .intern(&ConcreteType::Constructor(TypeConstructor::Rc))
            .is_err()
    );
    verify(types.module()).unwrap();
    verify_owned(types.module()).unwrap();
}

#[test]
fn rc_payload_constraints_keep_parameters_distinct_from_builtin_names() {
    let types = TypeDeclarations::default();
    let scalar = ResolvedSourceType::Scalar("i32".into());
    let impostor = ResolvedSourceType::Parameter("Rc".into(), vec![scalar.clone()]);
    assert!(!types.is_rc_payload(&impostor, &[]));
    assert!(types.is_rc_payload(&ResolvedSourceType::Rc(Box::new(scalar)), &[]));
    assert!(types.is_rc_payload(&impostor, std::slice::from_ref(&impostor)));
    let mutable =
        ResolvedSourceType::Array(Box::new(ResolvedSourceType::Scalar("i32".into())), None);
    assert!(!types.is_rc_payload(&mutable, &[]));
}

#[test]
fn declaration_kind_and_alias_arguments_without_snapshots_do_not_invent_labels() {
    let packages = [package(
        "types",
        &[(
            "src/lib.fe",
            SourceFileRole::LibraryEntrypoint,
            "#struct Bad:i32 {}",
        )],
    )];
    let error = TypeDeclarations::collect(&SymbolTable::build(&packages))
        .err()
        .unwrap();
    let Error::Diagnostic(d) = error else {
        panic!("{error}")
    };
    assert_eq!(d.code, "ETYPE002");
    assert!(d.primary.is_none() && d.related.is_empty());
    assert!(d.to_string().contains("position unavailable"));
    let d = declarations("#type Maybe:Type[0]->Type[0] {none:(T:Type[0])->Maybe T,}");
    let identity = DeclarationIdentity {
        package: "types".into(),
        module: vec![],
        name: "Bad".into(),
    };
    let Error::Diagnostic(error) = d
        .resolve_alias_target(&term("Maybe Type[0]"), &identity)
        .unwrap_err()
    else {
        panic!()
    };
    assert_eq!(error.code, "ETYPE002");
    assert!(error.primary.is_none() && error.related.is_empty());
    assert_eq!(error.expected.as_deref(), Some("Type[0]"));
    assert_eq!(error.actual.as_deref(), Some("Type[1]"));
    assert!(error.help.is_none());
}

#[test]
fn builtin_type_parse_reporting_preserves_results_without_source_snapshots() {
    let types = declarations("");
    let identity = DeclarationIdentity {
        package: "types".into(),
        module: vec![],
        name: "Bad".into(),
    };
    for source in [
        "Type i32",
        "Type -1",
        "Type 18446744073709551615",
        "Array i32",
        "ArrayVL i32 i32",
        "Array i32 -1i32",
        "Array i32 2",
        "Array 1 i32 -2i32",
    ] {
        let t = term(source);
        let Error::Unsupported(original) = parse_type(&t, &HashMap::new()).unwrap_err() else {
            panic!("standalone parser keeps its legacy error: {source}")
        };
        let Error::Diagnostic(d) = types.resolve_alias_target(&t, &identity).unwrap_err() else {
            panic!("alias parser reports its existing cause: {source}")
        };
        assert_eq!(d.code, "ETYPE002");
        assert_eq!(d.message, original);
        assert!(d.primary.is_none() && d.related.is_empty(), "{d}");
        assert!(d.expected.is_some());
        assert!(d.actual.is_none() && d.help.is_none());
        assert!(d.to_string().contains("position unavailable"));
    }
    for source in ["Type[0]", "Type[1]", "Array i32 2i32", "ArrayVL i32"] {
        let t = term(source);
        let original = parse_type(&t, &HashMap::new()).unwrap();
        let reported = parse_type_reporting(&t, &HashMap::new(), &|_, _, _, _| {
            panic!("accepted builtin must not invoke the diagnostic callback")
        })
        .unwrap();
        assert_eq!(original, reported);
    }
}
