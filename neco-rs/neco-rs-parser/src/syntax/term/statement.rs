use super::{IfStatement, LetStatement, LoopStatement, Term};
use crate::syntax::Item;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum Statement {
    Let(LetStatement),
    If(IfStatement),
    Loop(LoopStatement),
    Return(Box<Term>),
    Break(Option<Box<Term>>),
    Continue(Vec<Term>),
    Item(Box<Item>),
    Expression(Box<Term>),
}
