//! First-order type patterns. Declaration identities, not spelling or imports,
//! identify nominal heads. Unification ignores premises for coherence.
use super::*;
use ResolvedSourceType as R;

pub(super) fn children(t: &R) -> Vec<&R> {
    match t {
        R::Nominal(_, xs) | R::Tuple(xs) | R::Parameter(_, xs) => xs.iter().collect(),
        R::Array(x, _)
        | R::Rc(x)
        | R::LeakBox(x)
        | R::OwnedSlots(x)
        | R::DeviceOwner(x)
        | R::SharedView(x)
        | R::DeviceView(x) => vec![x],
        _ => vec![],
    }
}
pub(super) fn map(t: &R, f: &impl Fn(&R) -> R) -> R {
    match t {
        R::Nominal(id, xs) => R::Nominal(*id, xs.iter().map(f).collect()),
        R::Tuple(xs) => R::Tuple(xs.iter().map(f).collect()),
        R::Parameter(n, xs) => R::Parameter(n.clone(), xs.iter().map(f).collect()),
        R::Array(x, n) => R::Array(Box::new(f(x)), *n),
        R::Rc(x) => R::Rc(Box::new(f(x))),
        R::LeakBox(x) => R::LeakBox(Box::new(f(x))),
        R::OwnedSlots(x) => R::OwnedSlots(Box::new(f(x))),
        R::DeviceOwner(x) => R::DeviceOwner(Box::new(f(x))),
        R::SharedView(x) => R::SharedView(Box::new(f(x))),
        R::DeviceView(x) => R::DeviceView(Box::new(f(x))),
        _ => t.clone(),
    }
}
pub(super) fn substitute(t: &R, bindings: &HashMap<String, R>) -> R {
    if let R::Parameter(n, xs) = t
        && xs.is_empty()
        && let Some(value) = bindings.get(n)
    {
        return value.clone();
    }
    map(t, &|x| substitute(x, bindings))
}
fn same_head(a: &R, b: &R) -> bool {
    match (a, b) {
        (R::Nominal(a, xs), R::Nominal(b, ys)) => a == b && xs.len() == ys.len(),
        (R::Tuple(xs), R::Tuple(ys)) => xs.len() == ys.len(),
        (R::Array(_, a), R::Array(_, b)) => a == b,
        (R::Rc(_), R::Rc(_))
        | (R::LeakBox(_), R::LeakBox(_))
        | (R::OwnedSlots(_), R::OwnedSlots(_))
        | (R::DeviceOwner(_), R::DeviceOwner(_))
        | (R::SharedView(_), R::SharedView(_))
        | (R::DeviceView(_), R::DeviceView(_)) => true,
        _ => a == b,
    }
}
pub(super) fn matches(pattern: &R, value: &R, bindings: &mut HashMap<String, R>) -> bool {
    if let R::Parameter(n, xs) = pattern
        && xs.is_empty()
    {
        return match bindings.get(n) {
            Some(previous) => previous == value,
            None => {
                bindings.insert(n.clone(), value.clone());
                true
            }
        };
    }
    same_head(pattern, value)
        && children(pattern)
            .into_iter()
            .zip(children(value))
            .all(|(a, b)| matches(a, b, bindings))
}
pub(super) fn proper_part(part: &R, whole: &R) -> bool {
    children(whole)
        .into_iter()
        .any(|x| x == part || proper_part(part, x))
}
pub(super) fn overlaps(a: &R, b: &R) -> bool {
    fn rename(t: &R, prefix: &str) -> R {
        if let R::Parameter(n, xs) = t
            && xs.is_empty()
        {
            return R::Parameter(format!("{prefix}{n}"), vec![]);
        }
        map(t, &|x| rename(x, prefix))
    }
    fn deref(t: &R, env: &HashMap<String, R>) -> R {
        if let R::Parameter(n, _) = t
            && let Some(t) = env.get(n)
        {
            return deref(t, env);
        }
        map(t, &|x| deref(x, env))
    }
    fn occurs(n: &str, t: &R) -> bool {
        matches!(t, R::Parameter(m, _) if n == m) || children(t).into_iter().any(|x| occurs(n, x))
    }
    fn unify(a: &R, b: &R, env: &mut HashMap<String, R>) -> bool {
        let a = deref(a, env);
        let b = deref(b, env);
        if a == b {
            return true;
        }
        if let R::Parameter(n, _) = &a {
            if occurs(n, &b) {
                return false;
            }
            env.insert(n.clone(), b);
            return true;
        }
        if matches!(b, R::Parameter(_, _)) {
            return unify(&b, &a, env);
        }
        same_head(&a, &b)
            && children(&a)
                .into_iter()
                .zip(children(&b))
                .all(|(a, b)| unify(a, b, env))
    }
    unify(
        &rename(a, "left:"),
        &rename(b, "right:"),
        &mut HashMap::new(),
    )
}

#[cfg(test)]
mod tests {
    use super::*;
    fn p(n: &str) -> R {
        R::Parameter(n.into(), vec![])
    }
    fn scalar(n: &str) -> R {
        R::Scalar(n.into())
    }
    #[test]
    fn overlap_uses_repeated_variables_both_directions_and_occurs_check() {
        let diagonal = R::Tuple(vec![p("t"), p("t")]);
        let concrete = R::Tuple(vec![scalar("i32"), scalar("u8")]);
        assert!(!overlaps(&diagonal, &concrete));
        assert!(!overlaps(&concrete, &diagonal));
        assert!(overlaps(&diagonal, &R::Tuple(vec![p("a"), scalar("i32")])));
        assert!(!overlaps(
            &R::Tuple(vec![p("t"), R::Rc(Box::new(p("t")))]),
            &R::Tuple(vec![R::Rc(Box::new(p("u"))), p("u")])
        ));
        let mut bindings = HashMap::new();
        assert!(!matches(&diagonal, &concrete, &mut bindings));
    }
}
