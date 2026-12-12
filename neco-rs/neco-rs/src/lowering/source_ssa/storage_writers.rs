//! Finite writer equations over checked nodes and contextual call identities.
//! A recursive edge is an edge, not an unknown write. Unknown external calls
//! remain writers. This proof grants no runtime ownership or cleanup rights.
use super::*;

pub(super) fn solve(
    prepared: &mut [Prepared],
    declarations: &super::super::source_types::TypeDeclarations,
) {
    let mut count = 0;
    let offsets: HashMap<_, _> = prepared
        .iter()
        .map(|p| {
            let offset = count;
            count += p.checked.nodes().len();
            (p.key.clone(), (offset, p.checked.root().0))
        })
        .collect();
    let mut users = vec![vec![]; count];
    let mut writes = vec![false; count];
    let mut work = std::collections::VecDeque::new();
    for p in prepared.iter() {
        let offset = offsets[&p.key].0;
        for (i, _) in p.checked.nodes().iter().enumerate() {
            let id = N(i);
            let node = offset + i;
            for child in p.checked.demanded_children(id, declarations) {
                users[offset + child.0].push(node);
            }
            if let Some(key) = p.calls.get(&id)
                && let Some((callee_offset, root)) = offsets.get(key)
            {
                users[callee_offset + root].push(node);
                continue;
            }
            let unknown_write = match p.checked.call(id) {
                None | Some(ResolvedCall::Constructor { .. }) => false,
                Some(ResolvedCall::Function(_)) => true,
                Some(ResolvedCall::Builtin(name)) => {
                    super::super::scalar::scalar_primitive(name).is_none()
                        && !matches!(
                            name.as_str(),
                            "rc_new"
                                | "rc_read"
                                | "rc_read_shared"
                                | "rc_share"
                                | "rc_release"
                                | "array_get"
                                | "array_share_get"
                                | "array_len"
                                | "array_clone"
                                | "array_share_clone"
                                | "array_validate_prefix"
                        )
                        && !name.starts_with("rc_read:")
                }
            };
            if unknown_write {
                writes[node] = true;
                work.push_back(node);
            }
        }
    }
    while let Some(node) = work.pop_front() {
        for user in &users[node] {
            if !writes[*user] {
                writes[*user] = true;
                work.push_back(*user);
            }
        }
    }
    for p in prepared {
        let offset = offsets[&p.key].0;
        p.storage_writers = writes[offset..offset + p.checked.nodes().len()].to_vec();
    }
}
