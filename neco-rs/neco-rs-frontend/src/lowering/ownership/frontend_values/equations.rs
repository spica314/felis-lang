//! Contextual normal-result equations. Runtime scalar values are Unknown;
//! recursive normal edges start at Bottom and are joined monotonically.
use super::*;

#[derive(Default)]
pub(super) struct Evaluation {
    pub returns: Vec<Option<FrontendValue>>,
    pub nodes: Vec<Node>,
    pub stack: Vec<usize>,
    pub changed: bool,
}
pub(super) struct Node {
    name: String,
    arguments: Vec<FrontendValue>,
    captures: BTreeMap<String, FrontendValue>,
    caller: String,
    site: Vec<Term>,
    pub running: bool,
    // Reuse an equation only within one pass of a fixed-point query.
    pub evaluated: bool,
    pub result: FrontendValue,
}
impl Evaluation {
    pub fn begin_pass(&mut self) {
        debug_assert!(self.stack.is_empty() && self.returns.is_empty());
        self.changed = false;
        for node in &mut self.nodes {
            node.evaluated = false;
        }
    }

    pub fn intern(
        &mut self,
        name: &str,
        arguments: Vec<FrontendValue>,
        captures: BTreeMap<String, FrontendValue>,
        site: &[Term],
    ) -> Option<usize> {
        let caller = self
            .stack
            .last()
            .map(|i| self.nodes[*i].name.clone())
            .unwrap_or_else(|| "@query".into());
        if self.nodes.iter().any(|n| {
            n.running
                && n.name == name
                && n.caller == caller
                && n.site == site
                && (n.arguments != arguments || n.captures != captures)
                && n.arguments.len() == arguments.len()
                && n.captures.keys().eq(captures.keys())
                && n.arguments
                    .iter()
                    .zip(&arguments)
                    .all(|(old, new)| old.embeds(new))
                && n.captures
                    .iter()
                    .all(|(name, old)| old.embeds(&captures[name]))
        }) {
            return None;
        }
        if let Some(i) = self
            .nodes
            .iter()
            .position(|n| n.name == name && n.arguments == arguments && n.captures == captures)
        {
            return Some(i);
        }
        let id = self.nodes.len();
        self.nodes.push(Node {
            name: name.into(),
            arguments,
            captures,
            caller,
            site: site.to_vec(),
            running: false,
            evaluated: false,
            result: FrontendValue::Bottom,
        });
        Some(id)
    }
}
