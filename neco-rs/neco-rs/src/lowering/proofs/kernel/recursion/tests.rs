use super::super::Sort;
use super::*;

#[test]
fn structural_guard_checks_shared_arguments_once_per_scope() {
    let head = Arc::new(Expr::Var(100));
    for layers in [8, 16, 24] {
        let mut term = Arc::new(Expr::Apply(head.clone(), Arc::new(Expr::Var(7))));
        for _ in 0..layers {
            let prefix = Arc::new(Expr::Apply(head.clone(), term.clone()));
            term = Arc::new(Expr::Apply(prefix, term));
        }
        let mut guard = RecursionGuard::new(9, 0);
        assert!(guard.visit(&term, &BTreeSet::new(), &BTreeMap::new(), 0));
        assert_eq!(guard.visited, 2 * layers + 3);
    }

    let call = Arc::new(Expr::Apply(Arc::new(Expr::Var(9)), Arc::new(Expr::Var(3))));
    let alias = Expr::Let(
        3,
        Box::new(Expr::Sort(Sort::Prop)),
        Box::new(Expr::Var(2)),
        Box::new(Expr::Apply(head.clone(), call.clone())),
    );
    let term = Expr::Tuple(vec![alias.clone(), Expr::Apply(head, call)]);
    let known = BTreeSet::new();
    let smaller = BTreeMap::from([(2, 0)]);
    assert!(RecursionGuard::new(9, 0).visit(&alias, &known, &smaller, 0));
    assert!(!RecursionGuard::new(9, 0).visit(&term, &known, &smaller, 0));
}
