//! Shared finite header equations for CFG metadata and normal-return evidence.
//! The caller owns the checked target/context and distinguishes absent normal
//! edges from unsupported normal values; this engine never interprets scalars.
pub(super) fn solve<V: Clone + PartialEq, R, E>(
    mut states: Vec<V>,
    mut evaluate: impl FnMut(&[V]) -> Result<(Vec<Vec<V>>, R), E>,
    mut join: impl FnMut(V, V) -> Result<V, E>,
    arity_error: impl Fn() -> E,
) -> Result<(Vec<V>, R), E> {
    loop {
        let (backedges, result) = evaluate(&states)?;
        let mut next = states.clone();
        for values in backedges {
            if values.len() != next.len() {
                return Err(arity_error());
            }
            for (state, value) in next.iter_mut().zip(values) {
                *state = join(state.clone(), value)?;
            }
        }
        if states == next {
            return Ok((states, result));
        }
        states = next;
    }
}
