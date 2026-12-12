//! Optional source metadata. Validated separately from executable IR.
use super::*;
pub use neco_rs_source::{SourceFileId, SourceMap, SourceSpan, SourceText};
use std::collections::BTreeSet;

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum SourceSubject {
    Function(FunctionId),
    CheckedNode(usize, usize),
    CheckedTypeArgument(usize, usize, usize),
    Block(BlockId),
    Instruction(BlockId, usize),
    Region(RegionId),
    Terminator(BlockId),
    /// Successors in terminator order: br=0; cond_br=yes=0/no=1.
    Edge(BlockId, usize),
}
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct SourceOrigin {
    pub span: Option<SourceSpan>,
    pub generated_reason: Option<String>,
    pub supplementary: Vec<SourceSpan>,
    pub supplementary_omitted: bool,
}
impl SourceOrigin {
    pub fn generated(reason: impl Into<String>) -> Self {
        Self {
            span: None,
            generated_reason: Some(reason.into()),
            supplementary: vec![],
            supplementary_omitted: false,
        }
    }
    pub fn source(span: SourceSpan) -> Self {
        Self {
            span: Some(span),
            generated_reason: None,
            supplementary: vec![],
            supplementary_omitted: false,
        }
    }
    /// Keep the primary position, canonicalize other positions and bound display metadata.
    pub fn merge(&mut self, other: &Self) {
        let mut spans: BTreeSet<_> = self
            .supplementary
            .iter()
            .copied()
            .chain(other.supplementary.iter().copied())
            .chain(other.span)
            .collect();
        if let Some(primary) = self.span {
            spans.remove(&primary);
        }
        self.supplementary_omitted |= other.supplementary_omitted || spans.len() > 8;
        self.supplementary = spans.into_iter().take(8).collect();
    }
    pub fn legacy(&self, map: &SourceMap, operation: impl Into<String>) -> Origin {
        let source = self.span.and_then(|span| {
            let f = map.file(span.file).ok()?;
            let (line, column) = f.source.display_position(span.start).ok()?;
            Some(SourceLocation {
                file: f.logical_name.clone(),
                line,
                column,
            })
        });
        Origin {
            source,
            operation: operation.into(),
        }
    }
}
impl Module {
    /// Metadata is optional and cannot affect ordinary type/ownership acceptance.
    pub fn validate_source_metadata(&self) -> std::result::Result<(), String> {
        for (subject, origin) in &self.source_origins {
            let block = |id: BlockId| {
                self.functions
                    .get(id.function.0)
                    .and_then(|f| f.blocks.get(id.index))
            };
            let valid = match *subject {
                SourceSubject::CheckedTypeArgument(context, node, argument) => {
                    self.source_contexts.contains_key(&context)
                        && self
                            .source_node_counts
                            .get(&context)
                            .is_some_and(|n| node < *n)
                        && self
                            .source_type_argument_counts
                            .get(&(context, node))
                            .is_some_and(|n| argument < *n)
                }
                SourceSubject::CheckedNode(id, index) => {
                    self.source_contexts.contains_key(&id)
                        && self.source_node_counts.get(&id).is_some_and(|n| index < *n)
                }
                SourceSubject::Function(id) => self.functions.get(id.0).is_some(),
                SourceSubject::Block(id) | SourceSubject::Terminator(id) => {
                    block(id).is_some_and(|b| {
                        !matches!(subject, SourceSubject::Terminator(_)) || b.terminator.is_some()
                    })
                }
                SourceSubject::Instruction(id, i) => {
                    block(id).is_some_and(|b| b.instructions.get(i).is_some())
                }
                SourceSubject::Region(id) => self
                    .functions
                    .get(id.function.0)
                    .is_some_and(|f| f.regions.get(id.index).is_some()),
                SourceSubject::Edge(id, i) => block(id).is_some_and(|b| match &b.terminator {
                    Some(Terminator::Br(_)) => i == 0,
                    Some(Terminator::CondBr { .. }) => i < 2,
                    _ => false,
                }),
            };
            if !valid {
                return Err(format!("invalid source subject {subject:?}"));
            }
            if origin.span.is_none()
                && origin
                    .generated_reason
                    .as_ref()
                    .is_none_or(|s| s.trim().is_empty())
            {
                return Err(format!(
                    "source-less subject lacks generated reason: {subject:?}"
                ));
            }
            if origin.supplementary.windows(2).any(|w| w[0] >= w[1])
                || origin
                    .span
                    .is_some_and(|s| origin.supplementary.contains(&s))
            {
                return Err("noncanonical supplementary source positions".into());
            }
            if origin.supplementary.len() > 8 {
                return Err("too many supplementary source positions".into());
            }
            for span in origin
                .span
                .into_iter()
                .chain(origin.supplementary.iter().copied())
            {
                self.source_map
                    .span(span.file, span.start, span.end)
                    .map_err(|e| e.to_string())?;
            }
        }
        for (subject, node) in &self.source_node_links {
            if !self.source_origins.contains_key(subject)
                || !self.source_origins.contains_key(node)
                || !matches!(node, SourceSubject::CheckedNode(..))
            {
                return Err(format!(
                    "invalid checked source node link {subject:?} -> {node:?}: subject={}, node={}",
                    self.source_origins.contains_key(subject),
                    self.source_origins.contains_key(node)
                ));
            }
        }
        Ok(())
    }
}
impl VerifiedModule<'_> {
    /// Opt-in debug output. IDs are compilation local; logical names omit host roots.
    pub fn dump_with_origins(&self) -> std::result::Result<String, String> {
        let m = self.module();
        m.validate_source_metadata()?;
        let mut out = self.dump();
        for (subject, origin) in &m.source_origins {
            use std::fmt::Write;
            write!(out, "origin {subject:?}").unwrap();
            for span in origin
                .span
                .into_iter()
                .chain(origin.supplementary.iter().copied())
            {
                let file = m.source_map.file(span.file).map_err(|e| e.to_string())?;
                let (line, column) = file
                    .source
                    .display_position(span.start)
                    .map_err(|e| e.to_string())?;
                write!(
                    out,
                    " {:?}:{}:{} bytes=[{},{})",
                    file.logical_name, line, column, span.start, span.end
                )
                .unwrap();
            }
            if let Some(reason) = &origin.generated_reason {
                write!(out, " generated={reason:?}").unwrap();
            }
            if origin.supplementary_omitted {
                out.push_str(" supplementary omitted");
            }
            out.push('\n');
        }
        Ok(out)
    }
}

impl Module {
    /// Explicitly mark generated or unlocated IR without borrowing a neighboring span.
    pub fn complete_generated_source_metadata(&mut self) {
        for (i, f) in self.functions.iter().enumerate() {
            let id = FunctionId(i);
            self.source_origins
                .entry(SourceSubject::Function(id))
                .or_insert_with(|| SourceOrigin::generated(f.origin.operation.clone()));
            for (i, r) in f.regions.iter().enumerate() {
                self.source_origins
                    .entry(SourceSubject::Region(RegionId {
                        function: id,
                        index: i,
                    }))
                    .or_insert_with(|| SourceOrigin::generated(r.origin.operation.clone()));
            }
            for (i, b) in f.blocks.iter().enumerate() {
                let block = BlockId {
                    function: id,
                    index: i,
                };
                self.source_origins
                    .entry(SourceSubject::Block(block))
                    .or_insert_with(|| SourceOrigin::generated(b.origin.operation.clone()));
                for (i, instruction) in b.instructions.iter().enumerate() {
                    self.source_origins
                        .entry(SourceSubject::Instruction(block, i))
                        .or_insert_with(|| {
                            SourceOrigin::generated(instruction.origin.operation.clone())
                        });
                }
                if let Some(term) = &b.terminator {
                    self.source_origins
                        .entry(SourceSubject::Terminator(block))
                        .or_insert_with(|| SourceOrigin::generated("generated terminator"));
                    let n = match term {
                        Terminator::Br(_) => 1,
                        Terminator::CondBr { .. } => 2,
                        _ => 0,
                    };
                    for i in 0..n {
                        self.source_origins
                            .entry(SourceSubject::Edge(block, i))
                            .or_insert_with(|| SourceOrigin::generated("generated control edge"));
                    }
                }
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    #[test]
    fn source_metadata_is_independent_and_merge_is_bounded() {
        let mut m = Module::default();
        let int = m.intern_type(Type::I32);
        let f = m.function(
            "source-free",
            Signature {
                parameters: vec![int],
                result: int,
            },
            Target::Cpu,
        );
        let mut b = FunctionBuilder::new(&mut m, f).unwrap();
        let block = b.block(&[int], Origin::generated("test")).unwrap();
        let v = b.parameters(block).unwrap()[0];
        b.terminate(
            block,
            Terminator::Return {
                value: v,
                end_regions: vec![],
            },
        )
        .unwrap();
        verify(&m).unwrap();
        verify_owned(&m).unwrap();
        m.complete_generated_source_metadata();
        m.validate_source_metadata().unwrap();
        let file = m
            .source_map
            .register("p/src/猫.fe".into(), SourceText::new("abcdefghijklmnop"));
        let mut origin = SourceOrigin::source(m.source_map.span(file, 0, 1).unwrap());
        for i in (0..12).rev() {
            origin.merge(&SourceOrigin::source(
                m.source_map.span(file, i, i + 1).unwrap(),
            ));
        }
        assert_eq!(origin.supplementary.len(), 8);
        assert!(origin.supplementary_omitted);
        assert!(origin.supplementary.windows(2).all(|w| w[0] < w[1]));
        origin.span = Some(SourceSpan {
            file: SourceFileId(999),
            start: 0,
            end: 0,
        });
        m.source_origins
            .insert(SourceSubject::Terminator(block), origin);
        assert!(m.validate_source_metadata().is_err());
        // Optional metadata cannot change structural/ownership acceptance.
        verify(&m).unwrap();
        verify_owned(&m).unwrap();
        assert!(verify(&m).unwrap().dump_with_origins().is_err());
    }
}
