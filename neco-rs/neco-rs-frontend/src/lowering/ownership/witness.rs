//! Source-checker witnesses. Arena links share prefixes without copying paths or
//! recursively expanding loop backedges. These records do not decide acceptance.
use super::{Binding, Checker, Env};
use neco_rs_parser::Span;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub(super) enum EventKind {
    Parameter,
    Definition,
    Decompose,
    Rebind,
    Move,
    StateTransfer,
    BranchLive,
    BranchMoved,
}
#[derive(Debug)]
pub(super) struct Event {
    pub binding: usize,
    pub kind: EventKind,
    pub span: Option<Span>,
    pub parent: Option<usize>,
    pub frame: Option<usize>,
}
#[derive(Debug)]
struct Frame {
    label: String,
    span: Option<Span>,
    parent: Option<usize>,
}
/// A source-checker subject and observation, independent of Display text.
#[derive(Debug, PartialEq, Eq)]
struct Subject<'a> {
    declaration: String,
    binding: usize,
    name: &'a str,
}
#[derive(Debug)]
struct Witness<'a> {
    subject: Subject<'a>,
    moved: bool,
    edge: &'a str,
    span: Option<Span>,
    history: usize,
    frame: Option<usize>,
}
impl Witness<'_> {
    fn render(&self, trace: &Trace, checker: &Checker<'_>) -> String {
        let mut out = format!(
            "\n  subject {} binding#{} `{}`: {}\n  {} at {}",
            self.subject.declaration,
            self.subject.binding,
            self.subject.name,
            if self.moved { "moved" } else { "live" },
            self.edge,
            checker.witness_site(self.span)
        );
        out.push_str(&trace.render(self.history, checker, self.frame));
        out
    }
}
#[derive(Default)]
pub(super) struct Trace {
    events: Vec<Event>,
    frames: Vec<Frame>,
}
impl Trace {
    pub fn event(
        &mut self,
        binding: usize,
        kind: EventKind,
        span: Option<Span>,
        parent: Option<usize>,
        frame: Option<usize>,
    ) -> usize {
        let id = self.events.len();
        self.events.push(Event {
            binding,
            kind,
            span,
            parent,
            frame,
        });
        id
    }
    pub fn render(&self, last: usize, checker: &Checker<'_>, current: Option<usize>) -> String {
        let (events, omitted) = self.chain(last);
        let mut out = String::new();
        for &id in &events {
            let e = &self.events[id];
            out.push_str(&format!(
                "\n    {:?} at {} (binding#{})",
                e.kind,
                checker.witness_site(e.span),
                e.binding
            ));
        }
        if omitted > 0 {
            out.push_str(&format!("\n    ... {omitted} events omitted"));
        }
        let mut frames = std::collections::BTreeSet::new();
        for mut frame in events
            .iter()
            .map(|event| self.events[*event].frame)
            .chain(std::iter::once(current))
        {
            while let Some(id) = frame {
                if !frames.insert(id) {
                    break;
                }
                frame = self.frames[id].parent;
            }
        }
        let omitted_frames = frames.len().saturating_sub(16);
        for id in frames.into_iter().take(16) {
            let f = &self.frames[id];
            out.push_str(&format!(
                "\n    path {} at {}",
                f.label,
                checker.witness_site(f.span)
            ));
        }
        if omitted_frames > 0 {
            out.push_str(&format!("\n    ... {omitted_frames} branch frames omitted"));
        }
        out
    }

    fn chain(&self, last: usize) -> (Vec<usize>, usize) {
        let mut events = Vec::new();
        let mut next = Some(last);
        let mut count: usize = 0;
        while let Some(id) = next {
            if events.len() < 32 {
                events.push(id);
            }
            count += 1;
            next = self.events[id].parent;
        }
        events.reverse();
        (events, count.saturating_sub(32))
    }
}
impl Checker<'_> {
    pub(super) fn witness_site(&self, span: Option<Span>) -> String {
        if let (Some(span), Some(provenance)) = (span, self.state.provenance)
            && let Some(identity) = provenance.identities.get(&self.function)
            && let Some(file) = provenance.files.get(identity)
            && let Ok(source) = provenance.map.parser_span(*file, span)
            && let Ok(file) = provenance.map.file(source.file)
            && let Ok((row, column)) = file.source.display_position(source.start)
        {
            return format!(
                "{}:{row}:{column} [bytes {}..{}]",
                file.logical_name, source.start, source.end
            );
        }
        "position unavailable".into()
    }
    pub(super) fn explanation(
        &self,
        n: &str,
        b: &Binding,
        action: &str,
        span: Option<Span>,
    ) -> String {
        self.observation(n, b, action, span)
            .render(&self.trace.borrow(), self)
    }
    fn observation<'a>(
        &self,
        n: &'a str,
        b: &Binding,
        action: &'a str,
        span: Option<Span>,
    ) -> Witness<'a> {
        let declaration = self
            .state
            .provenance
            .and_then(|provenance| provenance.identities.get(&self.function))
            .map(|id| id.qualified())
            .unwrap_or_else(|| self.function.clone());
        Witness {
            subject: Subject {
                declaration,
                binding: b.id,
                name: n,
            },
            moved: b.moved.is_some(),
            edge: action,
            span,
            history: b.trace,
            frame: self.frame.get(),
        }
    }

    pub(super) fn explain(
        &self,
        code: &'static str,
        message: String,
        n: &str,
        b: &Binding,
        action: &str,
        span: Option<Span>,
    ) -> crate::Error {
        let mut diagnostic = self.diagnostic(code, format!("ownership: {message}"), span);
        self.owner_labels(&mut diagnostic, b, action == "reuse");
        diagnostic
            .notes
            .push(self.explanation(n, b, action, span).trim_start().into());
        crate::Error::Diagnostic(Box::new(diagnostic))
    }

    fn owner_labels(
        &self,
        diagnostic: &mut crate::diagnostic::Diagnostic,
        b: &Binding,
        consumed: bool,
    ) {
        let trace = self.trace.borrow();
        // Labels use the full ancestor chain; the bounded textual witness may
        // omit an old definition, but that must not hide its related location.
        for definition in [true, false] {
            if !definition && !consumed {
                continue;
            }
            // A rebind or state transfer starts a new subject. Do not attribute
            // the prior generation's definition/consumption to this owner.
            let mut ancestors = std::iter::successors(Some(b.trace), |i| trace.events[*i].parent)
                .take_while(|i| trace.events[*i].binding == b.id);
            let event = ancestors.find_map(|i| {
                let event = &trace.events[i];
                let matches = if definition {
                    matches!(
                        event.kind,
                        EventKind::Definition
                            | EventKind::Parameter
                            | EventKind::Decompose
                            | EventKind::Rebind
                            | EventKind::StateTransfer
                    )
                } else {
                    event.kind == EventKind::Move
                };
                matches.then_some(event)
            });
            if let Some(event) = event {
                let message = if !definition {
                    "owner first consumed here"
                } else if event.kind == EventKind::Parameter {
                    "owner parameter declared here"
                } else if event.kind == EventKind::StateTransfer {
                    "loop state owner declared here"
                } else {
                    "owner defined here"
                };
                if let Some(label) = self.diagnostic_label(event.span, message) {
                    diagnostic.related.push(label);
                }
            }
        }
    }

    pub(super) fn branch_mismatch(
        &self,
        n: &str,
        owner: &Binding,
        a: &Binding,
        b: &Binding,
    ) -> crate::Error {
        let mut diagnostic = self.diagnostic(
            "EOWN003",
            format!("ownership: branches leave different ownership of `{n}`"),
            self.span.get(),
        );
        self.owner_labels(&mut diagnostic, owner, false);
        let mut witness = self.explanation(n, owner, "merge", self.span.get());
        let trace = self.trace.borrow();
        for (label, side) in [("first branch", a), ("other branch", b)] {
            let state = if side.moved.is_some() {
                "moved"
            } else {
                "live"
            };
            witness.push_str(&format!("\n  {label}: {state}"));
            witness.push_str(&trace.render(side.trace, self, None));
            // Branch events record the actually observed block/arm, including
            // None for an implicit else. Never substitute a nearby condition.
            let event = &trace.events[side.trace];
            if matches!(event.kind, EventKind::BranchLive | EventKind::BranchMoved)
                && let Some(label) =
                    self.diagnostic_label(event.span, &format!("{label}: owner {state}"))
            {
                diagnostic.related.push(label);
            }
            if side.moved.is_some() {
                let mut ancestors =
                    std::iter::successors(Some(side.trace), |i| trace.events[*i].parent)
                        .take_while(|i| trace.events[*i].binding == side.id);
                if let Some(event) = ancestors.find_map(|i| {
                    let event = &trace.events[i];
                    (event.kind == EventKind::Move).then_some(event)
                }) && let Some(label) =
                    self.diagnostic_label(event.span, "owner consumed on this branch")
                {
                    diagnostic.related.push(label);
                }
            }
        }
        diagnostic.notes.push(witness.trim_start().into());
        crate::Error::Diagnostic(Box::new(diagnostic))
    }

    pub(super) fn loop_capture(
        &self,
        message: String,
        n: &str,
        b: &Binding,
        header: Option<Span>,
    ) -> crate::Error {
        let crate::Error::Diagnostic(mut diagnostic) = self.explain(
            "EOWN004",
            message,
            n,
            b,
            "loop header: owner not passed as state",
            header,
        ) else {
            unreachable!()
        };
        diagnostic.primary = self.diagnostic_label(self.span.get(), "owner captured here");
        if let Some(label) = self.diagnostic_label(header, "loop requires explicit owner state") {
            diagnostic.related.push(label);
        }
        crate::Error::Diagnostic(diagnostic)
    }
    pub(super) fn enter_frame(&self, label: &str, span: Option<Span>) {
        let mut trace = self.trace.borrow_mut();
        let id = trace.frames.len();
        trace.frames.push(Frame {
            label: label.into(),
            span,
            parent: self.frame.get(),
        });
        self.frame.set(Some(id));
    }
    pub(super) fn mark_branch(&self, env: &mut Env, span: Option<Span>) {
        for b in env.values_mut() {
            if self.linear(&b.ty) {
                b.trace = self.trace.borrow_mut().event(
                    b.id,
                    if b.moved.is_some() {
                        EventKind::BranchMoved
                    } else {
                        EventKind::BranchLive
                    },
                    span,
                    Some(b.trace),
                    self.frame.get(),
                );
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use neco_rs_parser::FilePos;
    #[test]
    fn structured_events_preserve_shared_prefix_identity_span_and_branch_state() {
        let mut trace = Trace::default();
        let span = Some(Span {
            start: FilePos { r: 2, c: 3 },
            end: FilePos { r: 2, c: 4 },
        });
        let definition = trace.event(7, EventKind::Definition, span, None, None);
        let moved = trace.event(7, EventKind::Move, span, Some(definition), Some(0));
        let live_arm = trace.event(7, EventKind::BranchLive, span, Some(definition), Some(1));
        let moved_arm = trace.event(7, EventKind::BranchMoved, span, Some(moved), Some(0));
        let rebound = trace.event(8, EventKind::Rebind, None, Some(moved_arm), None);
        let observation = Witness {
            subject: Subject {
                declaration: "pkg::module::function".into(),
                binding: 7,
                name: "a",
            },
            moved: false,
            edge: "merge",
            span,
            history: live_arm,
            frame: Some(1),
        };
        assert_eq!(
            observation.subject,
            Subject {
                declaration: "pkg::module::function".into(),
                binding: 7,
                name: "a"
            }
        );
        assert_eq!(
            (
                observation.moved,
                observation.edge,
                observation.span,
                observation.history,
                observation.frame
            ),
            (false, "merge", span, live_arm, Some(1))
        );
        assert_eq!(trace.events[live_arm].parent, Some(definition));
        assert_eq!(trace.events[moved].span, span);
        assert_eq!(trace.events[moved].kind, EventKind::Move);
        assert_eq!(trace.events[live_arm].kind, EventKind::BranchLive);
        assert_eq!(trace.events[moved_arm].kind, EventKind::BranchMoved);
        assert_eq!(trace.events[rebound].binding, 8);
        assert_eq!(trace.events[moved].binding, 7);
        assert_eq!(trace.events[rebound].span, None);
        assert_eq!(
            trace.chain(moved_arm),
            (vec![definition, moved, moved_arm], 0)
        );
    }
    #[test]
    fn checker_branch_witness_matches_structured_source_golden() {
        use super::super::{Checker, Env, SourceContext};
        use std::{
            cell::{Cell, RefCell},
            collections::{HashMap, HashSet},
        };
        let (_, syntax) = neco_rs_parser::parse_source("#fn main : () {\n#let a = arrayvl_new i32 1i32;\n#if false { array_free a; } #else { (); };\n()\n}").unwrap();
        let neco_rs_parser::Item::Function(function) = &syntax.unwrap().items[0] else {
            panic!("function")
        };
        let body = function.body.clone();
        let functions = HashMap::new();
        let statement_functions = HashMap::new();
        let constructors = HashMap::new();
        let structs = HashMap::new();
        let builtin_aliases = HashMap::new();
        let static_bindings = HashSet::new();
        let compiled_kernel_targets = HashSet::new();
        let graph = crate::lowering::return_provenance::ReturnGraph::new(
            &statement_functions,
            &HashMap::new(),
            &structs,
            &Default::default(),
            &builtin_aliases,
        );
        let state = SourceContext {
            provenance: None,
            members: None,
            traits: None,
            frontend_snapshot: None,
            capture_names: &[],
            owned_values: true,
            return_graph: &graph,
            functions: &functions,
            statement_functions: &statement_functions,
            constructors: &constructors,
            structs: &structs,
            builtin_aliases: &builtin_aliases,
            static_bindings: &static_bindings,
            compiled_kernel_targets: &compiled_kernel_targets,
        };
        let mut checker = Checker {
            trace: RefCell::new(Trace::default()),
            next_binding: Cell::new(0),
            span: Cell::new(None),
            frame: Cell::new(None),
            bind_kind: Cell::new(EventKind::Definition),
            binding_parent: Cell::new(None),
            state: &state,
            function: "main".into(),
            position: 0,
            location: None,
            loops: vec![],
            return_type: None,
            has_return: false,
            return_operand: false,
            io: false,
            ptx: false,
            scalar_parameters: HashSet::new(),
            array_copy_parameters: Default::default(),
            kind_parameters: HashMap::new(),
            guarding: false,
            scan_guard_calls: true,
            checked: None,
        };
        let mut env = Env::new();
        let error = checker.block(&body, &mut env).unwrap_err().to_string();
        assert!(
            error.starts_with(
                "error[EOWN003]: ownership: branches leave different ownership of `a`"
            ),
            "{error}"
        );
        let witness = checker.observation("a", &env["a"], "merge", None);
        assert_eq!(
            witness.subject,
            Subject {
                declaration: "main".into(),
                binding: 0,
                name: "a"
            }
        );
        assert!(!witness.moved);
        let trace = checker.trace.borrow();
        let events = trace
            .events
            .iter()
            .map(|e| (e.binding, e.kind, e.parent, e.frame))
            .collect::<Vec<_>>();
        assert_eq!(
            events,
            vec![
                (0, EventKind::Definition, None, None),
                (0, EventKind::Move, Some(0), Some(0)),
                (0, EventKind::BranchMoved, Some(1), Some(0)),
                (0, EventKind::BranchLive, Some(0), Some(1))
            ]
        );
        assert_eq!(
            trace.events[0].span,
            Some(Span {
                start: FilePos { r: 1, c: 5 },
                end: FilePos { r: 1, c: 6 }
            })
        );
        assert_eq!(
            trace.events[1].span,
            Some(Span {
                start: FilePos { r: 2, c: 23 },
                end: FilePos { r: 2, c: 24 }
            })
        );
        assert_eq!(trace.frames.len(), 2);
        assert_eq!(trace.frames[0].label, "then (static path)");
        assert_eq!(trace.frames[1].label, "else (static path)");
        assert_eq!(trace.frames[0].parent, None);
        assert_eq!(
            trace.frames[0].span,
            Some(Span {
                start: FilePos { r: 2, c: 4 },
                end: FilePos { r: 2, c: 9 }
            })
        );
        assert_eq!(trace.frames[0].span, trace.frames[1].span);
    }
    #[test]
    fn display_limits_do_not_cap_arena_or_expand_paths() {
        let mut trace = Trace::default();
        let mut last = None;
        for _ in 0..10000 {
            last = Some(trace.event(0, EventKind::BranchLive, None, last, None));
        }
        let (shown, omitted) = trace.chain(last.unwrap());
        assert_eq!(shown, (9968..10000).collect::<Vec<_>>());
        assert_eq!(omitted, 9968);
        let mut parent = None;
        for i in 0..1000 {
            trace.frames.push(Frame {
                label: format!("arm {i}"),
                span: None,
                parent,
            });
            parent = Some(i);
        }
        assert_eq!(trace.frames.len(), 1000);
        assert_eq!(trace.frames[999].parent, Some(998));
        assert_eq!(trace.events.len(), 10000);
        assert_eq!(trace.chain(last.unwrap()), (shown, omitted));
    }
}
