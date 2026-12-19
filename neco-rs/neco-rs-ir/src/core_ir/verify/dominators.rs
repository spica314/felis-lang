#[derive(Clone, Debug, PartialEq, Eq)]
pub(super) struct DominatorSet {
    words: Vec<u64>,
}

impl DominatorSet {
    fn empty(block_count: usize) -> Self {
        Self {
            words: vec![0; block_count.div_ceil(u64::BITS as usize)],
        }
    }

    fn full(block_count: usize) -> Self {
        let mut result = Self {
            words: vec![u64::MAX; block_count.div_ceil(u64::BITS as usize)],
        };
        let remainder = block_count % u64::BITS as usize;
        if remainder != 0 {
            *result.words.last_mut().expect("nonempty dominator set") = (1u64 << remainder) - 1;
        }
        result
    }

    fn insert(&mut self, block: usize) {
        self.words[block / u64::BITS as usize] |= 1u64 << (block % u64::BITS as usize);
    }

    pub(super) fn contains(&self, block: usize) -> bool {
        self.words
            .get(block / u64::BITS as usize)
            .is_some_and(|word| word & (1u64 << (block % u64::BITS as usize)) != 0)
    }

    fn intersect_with(&mut self, other: &Self) {
        for (word, other) in self.words.iter_mut().zip(&other.words) {
            *word &= other;
        }
    }
}

/// Iterative DFS avoids growing the Rust stack on large source-generated CFGs.
pub(super) fn reverse_postorder(
    successors: &[Vec<usize>],
    entry: usize,
) -> (Vec<bool>, Vec<usize>) {
    let mut reachable = vec![false; successors.len()];
    let mut postorder = Vec::with_capacity(successors.len());
    let mut pending = vec![(entry, 0)];
    reachable[entry] = true;

    while let Some((block, next_successor)) = pending.last().copied() {
        if next_successor == successors[block].len() {
            postorder.push(block);
            pending.pop();
            continue;
        }

        pending.last_mut().expect("nonempty CFG traversal").1 += 1;
        let successor = successors[block][next_successor];
        if !reachable[successor] {
            reachable[successor] = true;
            pending.push((successor, 0));
        }
    }

    postorder.reverse();
    (reachable, postorder)
}

pub(super) fn compute_dominators(
    predecessors: &[Vec<usize>],
    reverse_postorder: &[usize],
    entry: usize,
) -> Vec<DominatorSet> {
    let block_count = predecessors.len();
    let mut dominators = vec![DominatorSet::full(block_count); block_count];
    dominators[entry] = DominatorSet::empty(block_count);
    dominators[entry].insert(entry);

    loop {
        let mut changed = false;
        for &block in reverse_postorder {
            if block == entry {
                continue;
            }
            let mut next = DominatorSet::full(block_count);
            for &predecessor in &predecessors[block] {
                next.intersect_with(&dominators[predecessor]);
            }
            next.insert(block);
            if next != dominators[block] {
                dominators[block] = next;
                changed = true;
            }
        }
        if !changed {
            return dominators;
        }
    }
}

#[cfg(test)]
mod tests {
    use super::{compute_dominators, reverse_postorder};
    use std::collections::BTreeSet;

    fn reference_dominators(predecessors: &[Vec<usize>], entry: usize) -> Vec<BTreeSet<usize>> {
        let count = predecessors.len();
        let all = (0..count).collect::<BTreeSet<_>>();
        let mut dominators = vec![all; count];
        dominators[entry] = BTreeSet::from([entry]);
        loop {
            let mut changed = false;
            for block in 0..count {
                if block == entry {
                    continue;
                }
                let mut predecessors = predecessors[block].iter();
                let first = *predecessors
                    .next()
                    .expect("reachable block has a predecessor");
                let mut next = dominators[first].clone();
                for &predecessor in predecessors {
                    next = next
                        .intersection(&dominators[predecessor])
                        .copied()
                        .collect();
                }
                next.insert(block);
                if next != dominators[block] {
                    dominators[block] = next;
                    changed = true;
                }
            }
            if !changed {
                return dominators;
            }
        }
    }

    #[test]
    fn bitset_dominators_match_set_reference_for_all_reachable_small_cfgs() {
        for count in 1..=4 {
            let edges = (0..count)
                .flat_map(|from| (0..count).map(move |to| (from, to)))
                .collect::<Vec<_>>();
            for mask in 0..(1usize << edges.len()) {
                let mut successors = vec![vec![]; count];
                let mut predecessors = vec![vec![]; count];
                for (index, &(from, to)) in edges.iter().enumerate() {
                    if mask & (1 << index) != 0 {
                        successors[from].push(to);
                        predecessors[to].push(from);
                    }
                }
                let (reachable, order) = reverse_postorder(&successors, 0);
                if !reachable.iter().all(|value| *value) {
                    continue;
                }
                let actual = compute_dominators(&predecessors, &order, 0);
                let expected = reference_dominators(&predecessors, 0);
                for block in 0..count {
                    for dominator in 0..count {
                        assert_eq!(
                            actual[block].contains(dominator),
                            expected[block].contains(&dominator),
                            "CFG mask {mask:#x}, block {block}, dominator {dominator}"
                        );
                    }
                }
            }
        }
    }
}
