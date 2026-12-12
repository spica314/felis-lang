use super::{
    JsonEntry, LeanRawExpressionSize, Replay, ReplayExpression,
    field, integer,
};
use std::collections::HashMap;

type Occurrences = [u64; 5];

const MAX_RAW_EXPRESSION_NODES: usize = 393_217;

impl Replay<'_> {
    pub(super) fn raw_field_size(
        &self,
        fields: &[JsonEntry],
        key: &str,
    ) -> Option<LeanRawExpressionSize> {
        let root = integer(field(fields, key).ok()?).ok()?;
        self.raw_expression_size(root)
    }

    pub(super) fn raw_expression_size(&self, root: u32) -> Option<LeanRawExpressionSize> {
        self.raw_expression_size_bounded(root, MAX_RAW_EXPRESSION_NODES)
    }

    pub(super) fn raw_expression_size_bounded(
        &self,
        root: u32,
        distinct_limit: usize,
    ) -> Option<LeanRawExpressionSize> {
        enum Frame {
            Visit(u32),
            Count(u32, [Option<u32>; 3]),
        }

        // The reader verifies that all edges point to earlier IDs. Count each
        // reachable node once and add its weight at every incoming edge.
        let mut sizes = HashMap::new();
        let mut work = vec![Frame::Visit(root)];
        let mut remaining = distinct_limit;
        while let Some(frame) = work.pop() {
            match frame {
                Frame::Visit(id) => {
                    if sizes.contains_key(&id) {
                        continue;
                    }
                    // Only a new node schedules children. With at most three
                    // edges per node, the work list processes at most
                    // 3 * distinct_limit + 1 visits even with sharing.
                    remaining = remaining.checked_sub(1)?;
                    let children = match *self.expressions.get(id as usize)? {
                        ReplayExpression::Apply { function, argument } => {
                            [Some(function), Some(argument), None]
                        }
                        ReplayExpression::Pi { ty, body }
                        | ReplayExpression::Lambda { ty, body } => [Some(ty), Some(body), None],
                        ReplayExpression::Let(slot) => {
                            self.let_expressions[slot as usize].map(Some)
                        }
                        ReplayExpression::Project(slot) => {
                            [Some(self.project_expressions[slot as usize][2]), None, None]
                        }
                        ReplayExpression::Metadata(child) => [Some(child), None, None],
                        ReplayExpression::Bound(_)
                        | ReplayExpression::Sort(_)
                        | ReplayExpression::Constant { .. }
                        | ReplayExpression::Natural(_)
                        | ReplayExpression::String(_) => [None; 3],
                    };
                    work.push(Frame::Count(id, children));
                    work.extend(children.into_iter().flatten().map(Frame::Visit));
                }
                Frame::Count(id, children) => {
                    let count = children
                        .into_iter()
                        .flatten()
                        .try_fold([1, 0, 0, 0, 0], |sum, child| {
                            add_occurrences(sum, *sizes.get(&child)?)
                        })?;
                    sizes.insert(id, count);
                }
            }
        }
        Some(LeanRawExpressionSize {
            distinct_nodes: sizes.len(),
            logical_occurrences_le: *sizes.get(&root)?,
        })
    }
}

fn add_occurrences(left: Occurrences, right: Occurrences) -> Option<Occurrences> {
    let mut sum = [0; 5];
    let mut carry = 0;
    for (destination, (left, right)) in sum.iter_mut().zip(left.into_iter().zip(right)) {
        let word = u128::from(left) + u128::from(right) + carry;
        *destination = word as u64;
        carry = word >> 64;
    }
    (carry == 0).then_some(sum)
}

#[cfg(test)]
mod tests {
    use super::*;
    use super::super::super::Expression;

    #[test]
    fn raw_census_budgets_nodes_and_counts_each_edge() {
        let mut replay = Replay::new(&[]);
        replay.push_expression(Expression::Sort(0));
        for previous in 0..5 {
            replay.push_expression(Expression::Apply { function: previous, argument: previous });
        }
        assert!(replay.raw_expression_size_bounded(5, 5).is_none());
        let size = replay.raw_expression_size_bounded(5, 6).unwrap();
        assert_eq!(size.distinct_nodes, 6);
        assert_eq!(size.logical_occurrences_le, [63, 0, 0, 0, 0]);
    }

    #[test]
    fn occurrence_counts_handle_carry_and_reject_overflow() {
        assert_eq!(
            add_occurrences([u64::MAX, u64::MAX, 0, 0, 0], [1, 0, 0, 0, 0]),
            Some([0, 0, 1, 0, 0])
        );
        assert_eq!(add_occurrences([u64::MAX; 5], [1, 0, 0, 0, 0]), None);
    }
}
