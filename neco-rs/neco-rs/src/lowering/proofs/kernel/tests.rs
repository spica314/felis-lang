use super::*;

mod bindings;
mod budgets;
mod conversion;
mod naturals;
mod normalization;
mod projections;
mod typing;
mod universes;

pub(super) fn prop() -> Expr {
    Expr::Sort(Sort::Prop)
}
fn var(v: u64) -> Box<Expr> {
    Box::new(Expr::Var(v))
}

pub(super) fn shared_var(v: u64) -> Arc<Expr> {
    Arc::new(Expr::Var(v))
}
