//! Checked frontend nodes. This boundary carries source types and resolved
//! declaration keys, independent of runtime values, CPU expressions and allocation slots.
use super::source_types::SourceType;
mod demand;
use neco_rs_parser::{Block, IfStatement, LoopStatement, Statement, Term};

#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub struct CheckedNodeId(pub usize);
#[derive(Debug, Clone)]
pub enum CheckedNodeKind {
    Expression(Term),
    Statement(Statement),
    Block(Block),
    // Preserve the checked branch syntax for evidence inspection and regression tests.
    Branch(#[cfg_attr(not(test), allow(dead_code))] IfStatement),
    Loop(LoopStatement),
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub(super) enum SourceCall {
    Function(String),
    Constructor(String),
    Builtin(String),
}
#[derive(Debug, Clone)]
pub struct CheckedNode {
    pub kind: CheckedNodeKind,
    pub source_span: Option<neco_rs_parser::Span>,
    pub ty: SourceType,
    pub children: Vec<CheckedNodeId>,
    pub(super) call: Option<SourceCall>,
    pub constant: Option<crate::core_ir::Constant>,
    pub type_arguments: Vec<SourceType>,
    pub type_argument_spans: Vec<Option<neco_rs_parser::Span>>,
    pub kernel_targets: Vec<String>,
    pub capture_snapshot: std::collections::BTreeMap<String, super::frontend_value::FrontendValue>,
    pub capture_bindings: std::collections::BTreeMap<String, String>,
    pub argument_snapshot: Vec<super::frontend_value::FrontendValue>,
}
impl CheckedNode {
    /// Groups preserve the checked node's identity and flattened children.
    pub fn path(&self) -> Option<&neco_rs_parser::PathExpression> {
        let CheckedNodeKind::Expression(term) = &self.kind else {
            return None;
        };
        match super::ungroup(term) {
            Term::Path(path) => Some(path),
            _ => None,
        }
    }
}
#[derive(Debug, Clone, Default)]
pub(super) struct CheckedBody {
    pub nodes: Vec<CheckedNode>,
    pub match_guards: std::collections::HashMap<CheckedNodeId, Vec<Option<CheckedNodeId>>>,
    pub guard_copy_bindings:
        std::collections::HashMap<CheckedNodeId, std::collections::HashSet<String>>,
    pub array_copy_parameters: std::collections::HashSet<String>,
    pub root: Option<CheckedNodeId>,
    stack: Vec<CheckedNodeId>,
}
impl CheckedBody {
    pub fn begin(&mut self, kind: CheckedNodeKind) -> CheckedNodeId {
        let id = CheckedNodeId(self.nodes.len());
        let source_span = match &kind {
            CheckedNodeKind::Expression(t) => t.source_span(),
            CheckedNodeKind::Block(b) => b.span,
            CheckedNodeKind::Branch(b) => b.span,
            CheckedNodeKind::Loop(l) => l.span,
            CheckedNodeKind::Statement(_) => None,
        };
        self.nodes.push(CheckedNode {
            source_span,
            kind,
            ty: SourceType::Never,
            children: vec![],
            call: None,
            constant: None,
            type_arguments: vec![],
            type_argument_spans: vec![],
            kernel_targets: vec![],
            capture_snapshot: Default::default(),
            capture_bindings: Default::default(),
            argument_snapshot: vec![],
        });
        if let Some(parent) = self.stack.last() {
            self.nodes[parent.0].children.push(id);
        } else {
            self.root = Some(id);
        }
        self.stack.push(id);
        id
    }
    pub fn finish(&mut self, id: CheckedNodeId, ty: SourceType) {
        assert_eq!(self.stack.pop(), Some(id));
        let node = &mut self.nodes[id.0];
        if let CheckedNodeKind::Expression(t) = &node.kind {
            node.constant = match (super::ungroup(t), &ty) {
                (Term::Unit, SourceType::Unit) => Some(crate::core_ir::Constant::Unit),
                (Term::Path(p), SourceType::Scalar(kind))
                    if kind == "bool" && p.segments.len() == 1 =>
                {
                    match p.segments[0].lexeme.as_str() {
                        "true" | "@builtin:true" => Some(crate::core_ir::Constant::Bool(true)),
                        "false" | "@builtin:false" => Some(crate::core_ir::Constant::Bool(false)),
                        _ => None,
                    }
                }
                (_, SourceType::Scalar(kind)) => super::numeric_literals::literal(t, kind).ok(),
                _ => None,
            };
        }
        node.ty = ty;
    }
    pub fn detach_guard(&mut self) -> CheckedNodeId {
        let parent = *self.stack.last().expect("guard parent");
        self.nodes[parent.0].children.pop().expect("checked guard")
    }
    pub fn match_guards(&mut self, guards: Vec<Option<CheckedNodeId>>) {
        self.match_guards
            .insert(*self.stack.last().expect("match parent"), guards);
    }
    pub fn type_argument(&mut self, ty: SourceType, span: Option<neco_rs_parser::Span>) {
        let id = self.stack.last().expect("type argument in a checked call");
        self.nodes[id.0].type_arguments.push(ty);
        self.nodes[id.0].type_argument_spans.push(span);
    }
    pub fn kernel_target(&mut self, name: String) {
        let id = self
            .stack
            .last()
            .expect("kernel metadata in a checked call");
        self.nodes[id.0].kernel_targets.push(name);
    }
    pub fn capture_snapshot(
        &mut self,
        snapshot: std::collections::BTreeMap<String, super::frontend_value::FrontendValue>,
        bindings: std::collections::BTreeMap<String, String>,
    ) {
        let id = self.stack.last().expect("capture snapshot in checked call");
        self.nodes[id.0].capture_snapshot = snapshot;
        self.nodes[id.0].capture_bindings = bindings;
    }
    pub fn call(&mut self, call: SourceCall) {
        let id = self.stack.last().expect("source call in a checked node");
        self.nodes[id.0].call = Some(call);
    }
    pub fn argument_snapshot(&mut self, values: Vec<super::frontend_value::FrontendValue>) {
        let id = self
            .stack
            .last()
            .expect("argument snapshot in checked call");
        self.nodes[id.0].argument_snapshot = values;
    }
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResolvedCall {
    Function(super::symbol::DeclarationIdentity),
    Constructor {
        declaration: super::symbol::DeclarationIdentity,
        variant: usize,
    },
    Builtin(String),
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ResolvedPattern {
    Product {
        fields: Vec<ResolvedPattern>,
        names: Vec<String>,
    },
    Wildcard,
    Binding(String),
    Constructor {
        declaration: super::symbol::DeclarationIdentity,
        variant: usize,
        fields: Vec<ResolvedPattern>,
    },
}
/// A checked, immutable frontend tree. IDs are local to this body. Runtime CFG
/// and concrete specialization are subsequent frontend steps, not CPU layouts.
pub struct CheckedFunction {
    pub identity: super::symbol::DeclarationIdentity,
    body: CheckedBody,
    shadowed_literals: std::collections::HashSet<String>,
    calls: std::collections::HashMap<CheckedNodeId, ResolvedCall>,
    kernels: std::collections::HashMap<CheckedNodeId, Vec<super::symbol::DeclarationIdentity>>,
    types: Vec<super::source_types::ResolvedSourceType>,
    type_arguments: Vec<Vec<super::source_types::ResolvedSourceType>>,
    patterns: std::collections::HashMap<CheckedNodeId, Vec<ResolvedPattern>>,
    selected_matches: std::collections::HashMap<CheckedNodeId, usize>,
}
/// Resolved evidence indexed by nodes in one checked body.
pub(super) struct CheckedResolutions {
    pub calls: std::collections::HashMap<CheckedNodeId, ResolvedCall>,
    pub types: Vec<super::source_types::ResolvedSourceType>,
    pub type_arguments: Vec<Vec<super::source_types::ResolvedSourceType>>,
    pub patterns: std::collections::HashMap<CheckedNodeId, Vec<ResolvedPattern>>,
    pub kernels: std::collections::HashMap<CheckedNodeId, Vec<super::symbol::DeclarationIdentity>>,
    pub shadowed_literals: std::collections::HashSet<String>,
}
impl CheckedFunction {
    pub(super) fn new(
        identity: super::symbol::DeclarationIdentity,
        body: CheckedBody,
        resolutions: CheckedResolutions,
    ) -> Self {
        let CheckedResolutions {
            calls,
            types,
            type_arguments,
            patterns,
            kernels,
            shadowed_literals,
        } = resolutions;
        Self {
            identity,
            body,
            shadowed_literals,
            calls,
            kernels,
            types,
            type_arguments,
            patterns,
            selected_matches: Default::default(),
        }
    }
    pub fn root(&self) -> CheckedNodeId {
        self.body.root.expect("checked function root")
    }
    pub fn nodes(&self) -> &[CheckedNode] {
        &self.body.nodes
    }
    /// A literal bool is static only when source checking found no lexical
    /// binding and no ordered import can give that name a different value.
    pub fn literal_branch(&self, id: CheckedNodeId) -> Option<bool> {
        let node = &self.nodes()[id.0];
        if !matches!(node.kind, CheckedNodeKind::Branch(_)) {
            return None;
        }
        let condition = &self.nodes()[node.children[0].0];
        if condition
            .path()
            .is_some_and(|path| self.shadowed_literals.contains(&path.segments[0].lexeme))
        {
            return None;
        }
        match condition.constant {
            Some(crate::core_ir::Constant::Bool(value)) => Some(value),
            _ => None,
        }
    }
    /// Source checking retains every arm. A first binding/wildcard arm over a
    /// frontend value chooses that arm without lowering the later bodies.
    /// Nominal ADTs keep their runtime dispatch and storage admission rules.
    pub fn demanded_children(
        &self,
        id: CheckedNodeId,
        declarations: &super::source_types::TypeDeclarations,
    ) -> Vec<CheckedNodeId> {
        let children = &self.nodes()[id.0].children;
        if self.has_match_guards(id) {
            let mut result = children.clone();
            result.extend(self.match_guards(id).iter().flatten().copied());
            return result;
        }
        if let Some(index) = self.selected_match(id) {
            return vec![children[0], children[index + 1]];
        }
        if let Some(value) = self.literal_branch(id) {
            let mut demanded = vec![children[0]];
            if let Some(arm) = children.get(if value { 1 } else { 2 }) {
                demanded.push(*arm);
            }
            return demanded;
        }
        if self.patterns(id).is_some_and(|patterns| {
            matches!(
                patterns.first(),
                Some(ResolvedPattern::Wildcard | ResolvedPattern::Binding(_))
            )
        }) {
            let frontend = match self.node_type(children[0]) {
                super::source_types::ResolvedSourceType::Nominal(id, _) => {
                    declarations.struct_fields(*id).is_ok()
                }
                super::source_types::ResolvedSourceType::Parameter(_, _) => false,
                _ => true,
            };
            if frontend {
                return children[..2].to_vec();
            }
        }
        children.clone()
    }
    pub fn guard_copy_binding(&self, guard: CheckedNodeId, name: &str) -> bool {
        self.body
            .guard_copy_bindings
            .get(&guard)
            .is_some_and(|names| names.contains(name))
    }
    pub fn match_guards(&self, id: CheckedNodeId) -> &[Option<CheckedNodeId>] {
        self.body
            .match_guards
            .get(&id)
            .map(Vec::as_slice)
            .unwrap_or(&[])
    }
    pub fn has_match_guards(&self, id: CheckedNodeId) -> bool {
        self.match_guards(id).iter().any(Option::is_some)
    }
    pub fn selected_match(&self, id: CheckedNodeId) -> Option<usize> {
        self.selected_matches.get(&id).copied()
    }
    pub fn demanded_match_arms(&self, id: CheckedNodeId) -> Vec<(usize, CheckedNodeId)> {
        let children = &self.nodes()[id.0].children;
        match self.selected_match(id) {
            Some(index) => vec![(index, children[index + 1])],
            None => children.iter().skip(1).copied().enumerate().collect(),
        }
    }
    pub fn contains_return(&self, id: CheckedNodeId) -> bool {
        let node = &self.nodes()[id.0];
        matches!(node.kind, CheckedNodeKind::Statement(Statement::Return(_)))
            || node
                .children
                .iter()
                .any(|child| self.contains_return(*child))
    }
    pub fn node_type(&self, id: CheckedNodeId) -> &super::source_types::ResolvedSourceType {
        &self.types[id.0]
    }
    pub fn type_arguments(&self, id: CheckedNodeId) -> &[super::source_types::ResolvedSourceType] {
        &self.type_arguments[id.0]
    }
    pub fn patterns(&self, id: CheckedNodeId) -> Option<&[ResolvedPattern]> {
        self.patterns.get(&id).map(Vec::as_slice)
    }
    pub fn kernels(&self, id: CheckedNodeId) -> &[super::symbol::DeclarationIdentity] {
        self.kernels.get(&id).map_or(&[], Vec::as_slice)
    }
    pub fn call(&self, id: CheckedNodeId) -> Option<&ResolvedCall> {
        self.calls.get(&id)
    }
}
