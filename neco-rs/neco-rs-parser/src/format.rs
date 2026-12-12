//! Deterministic, syntax-checked layout of the lossless token/trivia stream.
//! No token or comment is synthesized, removed, reordered, or respelled.
use crate::{
    Error, Parse, Result, Token,
    lossless::{LosslessSource, SourcePieceKind},
    syntax::{Block, ElseBranch, IfStatement, LoopStatement, Term, TermParseOption},
};

mod syntax_layout;
use syntax_layout::SyntaxLayouts;

const WIDTH: usize = 100; // Unicode scalar values; tabs inside opaque text count as one.

#[derive(Debug)]
struct Atom<'a> {
    text: &'a str,
    kind: SourcePieceKind,
    newline_before: bool,
    blank_before: bool,
    glued_before: bool,
}

#[derive(Debug)]
enum Node<'a> {
    Field {
        header: Vec<Node<'a>>,
        result: Vec<Node<'a>>,
    },
    MatchArm {
        header: Vec<Node<'a>>,
        result: Vec<Node<'a>>,
    },
    Header {
        sections: Vec<Vec<Node<'a>>>,
    },
    Argument {
        body: Vec<Node<'a>>,
    },
    // AST-confirmed argument/state boundaries in the lossless sequence.
    Layout {
        body: Vec<Node<'a>>,
        breaks: Vec<usize>,
        loop_header: bool,
    },
    Atom(Atom<'a>),
    Group {
        open: Atom<'a>,
        body: Vec<Node<'a>>,
        close: Atom<'a>,
        compact: bool,
    },
}

impl Node<'_> {
    fn first(&self) -> &Atom<'_> {
        match self {
            Self::Atom(a) => a,
            Self::Field { header, .. } | Self::MatchArm { header, .. } => {
                header.first().unwrap().first()
            }
            Self::Header { sections } => sections.first().unwrap().first().unwrap().first(),
            Self::Layout { body, .. } | Self::Argument { body } => body.first().unwrap().first(),
            Self::Group { open, .. } => open,
        }
    }
    fn last(&self) -> &Atom<'_> {
        match self {
            Self::Atom(a) => a,
            Self::Field { result, .. } | Self::MatchArm { result, .. } => {
                result.last().unwrap().last()
            }
            Self::Header { sections } => sections.last().unwrap().last().unwrap().last(),
            Self::Layout { body, .. } | Self::Argument { body } => body.last().unwrap().last(),
            Self::Group { close, .. } => close,
        }
    }
    fn has_block_comment(&self) -> bool {
        match self {
            Self::Atom(atom) => atom.kind == SourcePieceKind::BlockComment,
            Self::Group { body, .. } | Self::Layout { body, .. } | Self::Argument { body } => {
                body.iter().any(Self::has_block_comment)
            }
            Self::Field { header, result } | Self::MatchArm { header, result } => {
                header.iter().chain(result).any(Self::has_block_comment)
            }
            Self::Header { sections } => sections.iter().flatten().any(Self::has_block_comment),
        }
    }
    fn flat_width(&self) -> Option<usize> {
        match self {
            Self::Field { header, result } | Self::MatchArm { header, result } => {
                if header.last().unwrap().last().kind == SourcePieceKind::BlockComment
                    && result.first().unwrap().first().newline_before
                {
                    return None;
                }
                Some(flat_width(header)? + 1 + flat_width(result)?)
            }
            Self::Layout { body, .. } | Self::Argument { body } => flat_width(body),
            Self::Header { sections } => {
                let mut width = sections.len() - 1;
                for section in sections {
                    width += flat_width(section)?;
                }
                Some(width)
            }
            Self::Atom(a)
                if a.kind == SourcePieceKind::LineComment || a.text.contains(['\n', '\r']) =>
            {
                None
            }
            Self::Atom(a) => Some(a.text.chars().count()),
            Self::Group {
                open,
                body,
                close,
                compact,
            } => {
                if open.text == "{" && !body.is_empty() && !compact
                    || close.newline_before
                        && body
                            .last()
                            .is_some_and(|n| n.last().kind == SourcePieceKind::BlockComment)
                {
                    return None;
                }
                Some(
                    open.text.chars().count()
                        + flat_width(body)?
                        + close.text.chars().count()
                        + if *compact && !body.is_empty() { 2 } else { 0 },
                )
            }
        }
    }
}

fn space(left: &str, right: &str) -> bool {
    if matches!(right, ")" | "]" | "}" | "," | ";" | "::" | "." | ".>")
        || matches!(left, "(" | "[" | "::" | "." | ".>" | "&" | "&^")
    {
        return false;
    }
    // Square brackets apply type arguments/universe levels without a gap.
    if right == "[" {
        return left.starts_with('#');
    }
    true
}

fn flat_width(nodes: &[Node<'_>]) -> Option<usize> {
    let mut width = 0;
    let mut previous: Option<&str> = None;
    for (i, node) in nodes.iter().enumerate() {
        // A comment on its own source line (or a newline after a block
        // comment) is a hard layout boundary, even inside a short list.
        if matches!(
            node.first().kind,
            SourcePieceKind::BlockComment | SourcePieceKind::LineComment
        ) && node.first().newline_before
            || i > 0
                && nodes[i - 1].last().kind == SourcePieceKind::BlockComment
                && node.first().newline_before
        {
            return None;
        }
        if let Some(prev) = previous {
            width += usize::from(
                matches!(
                    node.first().kind,
                    SourcePieceKind::BlockComment | SourcePieceKind::LineComment
                ) || !node.first().glued_before && space(prev, node.first().text),
            );
        }
        width += node.flat_width()?;
        previous = Some(node.last().text);
    }
    Some(width)
}

// Reserve attached postfix units as well as the immediate terminator when
// deciding whether a compact brace group fits. Field/method postfixes stay
// attached; square arguments may first get an application continuation.
fn compact_suffix_width(nodes: &[Node<'_>]) -> usize {
    let mut width = 0;
    let mut i = 0;
    while let Some(node) = nodes.get(i) {
        match node.first().text {
            "." | ".>" | "::" if nodes.get(i + 1).is_some() => {
                let Some(name_width) = nodes[i + 1].flat_width() else {
                    break;
                };
                width += node.first().text.chars().count() + name_width;
                i += 2;
            }
            "[" => {
                let Some(group_width) = node.flat_width() else {
                    return width + 1; // opening bracket stays attached
                };
                width += group_width;
                i += 1;
            }
            ";" | "," => return width + 1,
            "->" | "=>" => return width + 3,
            "-?>" => return width + 4,
            _ => break,
        }
    }
    width
}

#[derive(Clone, Copy, PartialEq, Eq)]
enum ArrowBreak {
    None,
    IfNeeded,
    Required,
}

// Arrow tokens are function-type boundaries at this delimiter depth. Keep a
// fitting chain flat; expand an overflowing chain at every arrow. Braces, list
// commas and semicolons delimit independent chains; forall commas stay within
// the chain and become body boundaries only when the complete chain overflows.
fn arrow_breaks(nodes: &[Node<'_>], available: usize) -> Vec<ArrowBreak> {
    let mut breaks = vec![ArrowBreak::None; nodes.len()];
    let mut start = 0;
    let mut forall_binders = 0usize;
    for end in 0..=nodes.len() {
        let boundary = if let Some(node) = nodes.get(end) {
            let atom = node.first();
            if matches!(atom.kind, SourcePieceKind::Token(_)) {
                match atom.text {
                    "#forall" => {
                        forall_binders += 1;
                        false
                    }
                    "," if forall_binders > 0 => {
                        forall_binders -= 1;
                        false
                    }
                    "," | ";" | "{" => {
                        forall_binders = 0;
                        true
                    }
                    _ => false,
                }
            } else {
                false
            }
        } else {
            true
        };
        if !boundary {
            continue;
        }
        let mut width = Some(0usize);
        let mut previous: Option<&str> = None;
        for node in &nodes[start..end] {
            // A declaration's leading/trailing comment must not turn an
            // otherwise short function type into a multiline chain.
            if !matches!(node.first().kind, SourcePieceKind::Token(_)) {
                continue;
            }
            width = width.and_then(|w| {
                Some(
                    w + node.flat_width()?
                        + usize::from(previous.is_some_and(|p| {
                            !node.first().glued_before && space(p, node.first().text)
                        })),
                )
            });
            previous = Some(node.last().text);
        }
        let terminator_width = nodes
            .get(end)
            .map_or(0, |node| if node.first().text == "{" { 2 } else { 1 });
        let overflowing = width.is_none_or(|width| width + terminator_width > available);
        let mut binders = 0usize;
        for i in start..end {
            let atom = nodes[i].first();
            if atom.text == "#forall" && matches!(atom.kind, SourcePieceKind::Token(_)) {
                binders += 1;
            }
            let forall_comma = atom.text == "," && binders > 0;
            if forall_comma {
                binders -= 1;
            }
            if (matches!(atom.text, "->" | "-?>") || forall_comma)
                && matches!(atom.kind, SourcePieceKind::Token(_))
                && let Some(next) = (i + 1..end)
                    .find(|&j| matches!(nodes[j].first().kind, SourcePieceKind::Token(_)))
            {
                let comments = &nodes[i + 1..next];
                let hard_comment = comments.iter().any(|n| {
                    n.first().kind == SourcePieceKind::LineComment || n.first().newline_before
                }) || comments.last().is_some_and(|n| {
                    n.last().kind == SourcePieceKind::BlockComment
                        && nodes[next].first().newline_before
                });
                if overflowing || hard_comment {
                    // Inline comments stay with the arrow/comma. Standalone
                    // comments and the result own the same continuation indent,
                    // even when the type's token text would fit on one line.
                    breaks[next] = ArrowBreak::Required;
                    for j in i + 1..next {
                        if nodes[j].first().newline_before {
                            breaks[j] = ArrowBreak::Required;
                        }
                    }
                } else if !comments.is_empty() {
                    // An inline comment can make the body wrap even when
                    // the chain's token text fits.
                    breaks[next] = ArrowBreak::IfNeeded;
                }
            }
        }
        start = end + 1;
    }
    breaks
}

// Use the compiler's Block AST, not brace contents that merely resemble an
// expression: declaration fields/constructors and match arms are not blocks.
fn compact_tail(term: &Term) -> bool {
    match term {
        Term::Unit
        | Term::Path(_)
        | Term::StringLiteral(_)
        | Term::CharLiteral(_)
        | Term::IntegerLiteral(_) => true,
        Term::Group(t)
        | Term::FieldAccess { receiver: t, .. }
        | Term::MethodCall { receiver: t, .. } => compact_tail(t),
        Term::Tuple(ts) => ts.iter().all(compact_tail),
        Term::Application { callee, arguments } => {
            compact_tail(callee) && arguments.iter().all(compact_tail)
        }
        Term::Block(block) => compact_tail_block(block),
        Term::If(if_) => compact_if(if_),
        _ => false,
    }
}

fn compact_tail_block(block: &Block) -> bool {
    block.statements.is_empty() && block.tail.as_deref().is_some_and(compact_tail)
}

fn compact_if(if_: &IfStatement) -> bool {
    compact_tail(&if_.condition)
        && compact_tail_block(&if_.then_block)
        && match &if_.else_branch {
            Some(ElseBranch::Block(b)) => compact_tail_block(b),
            Some(ElseBranch::If(i)) => compact_if(i),
            None => false,
        }
}

// A single-line block comment may share a compact expression only when it
// already shares a source line with its neighbours. Standalone comments and
// intentional line breaks around them retain their attachment.
fn inline_comments(nodes: &[Node<'_>]) -> bool {
    nodes.iter().enumerate().all(|(i, node)| match node {
        Node::Atom(a) => {
            matches!(a.kind, SourcePieceKind::Token(_))
                || (a.kind == SourcePieceKind::BlockComment
                    && !a.text.contains(['\n', '\r'])
                    && !a.newline_before
                    && nodes
                        .get(i + 1)
                        .is_none_or(|next| !next.first().newline_before))
        }
        Node::Group { body, .. } | Node::Layout { body, .. } | Node::Argument { body } => {
            inline_comments(body)
        }
        Node::Header { sections } => sections.iter().all(|s| inline_comments(s)),
        Node::Field { header, result } | Node::MatchArm { header, result } => {
            inline_comments(header) && inline_comments(result)
        }
    })
}

fn compact_block(open: &Atom<'_>, body: &[Node<'_>], close: &Atom<'_>, tokens: &[Token]) -> bool {
    if open.text != "{"
        || body.is_empty()
        || !inline_comments(body)
        || close.newline_before
            && body
                .last()
                .is_some_and(|n| n.last().kind == SourcePieceKind::BlockComment)
        || flat_width(body).is_none()
        || body.iter().any(|node| node.first().text == ";")
    {
        return false;
    }
    let (SourcePieceKind::Token(start), SourcePieceKind::Token(end)) = (open.kind, close.kind)
    else {
        return false;
    };
    let mut next = start;
    matches!(Block::parse(tokens, &mut next), Ok(Some(block))
        if next == end + 1 && compact_tail_block(&block))
}

fn group<'a>(
    atoms: &mut std::iter::Peekable<impl Iterator<Item = Atom<'a>>>,
    end: Option<&str>,
    tokens: &[Token],
    layouts: &SyntaxLayouts<'_>,
) -> Result<Vec<Node<'a>>> {
    let mut nodes = Vec::new();
    while let Some(atom) = atoms.peek() {
        if Some(atom.text) == end {
            break;
        }
        let atom = atoms.next().unwrap();
        let close = match atom.text {
            "(" => Some(")"),
            "[" => Some("]"),
            "{" => Some("}"),
            _ => None,
        };
        if let Some(close) = close {
            let mut body = group(atoms, Some(close), tokens, layouts)?;
            if atom.text == "{"
                && let SourcePieceKind::Token(start) = atom.kind
                && let Some(previous) = start.checked_sub(1).and_then(|i| tokens.get(i))
                && let Some(fields) = layouts
                    .struct_literals
                    .get(&(previous.span().end.r, previous.span().end.c))
            {
                body = struct_fields(body, start + 1, fields, tokens);
            }
            let close = atoms
                .next()
                .ok_or_else(|| Error::Message("formatter: missing delimiter".into()))?;
            let compact = compact_block(&atom, &body, &close, tokens);
            nodes.push(Node::Group {
                compact,
                open: atom,
                body,
                close,
            });
        } else {
            nodes.push(Node::Atom(atom));
        }
    }
    Ok(structure(nodes, tokens, layouts))
}

// The original AST identifies literal braces. Parse field values with the
// same grammar so forall commas and nested values cannot become separators.
// Declaration fields and let bindings never enter this path.
fn struct_fields<'a>(
    nodes: Vec<Node<'a>>,
    mut token: usize,
    fields: &[crate::StructLiteralField],
    tokens: &[Token],
) -> Vec<Node<'a>> {
    let mut ranges = Vec::new();
    for field in fields {
        let start = token;
        if !matches!(tokens.get(token), Some(Token::Identifier(name)) if name.lexeme == field.name)
        {
            return nodes;
        }
        token += 2; // AST-confirmed name and equals
        if !matches!(Term::parse(tokens, &mut token), Ok(Some(value)) if value == field.value) {
            return nodes;
        }
        if matches!(tokens.get(token), Some(Token::Comma(_))) {
            token += 1;
        }
        ranges.push((start, token - 1));
    }
    let mut result = Vec::new();
    let mut pending = std::collections::VecDeque::from(nodes);
    for (start, end) in ranges {
        while pending
            .front()
            .is_some_and(|n| n.first().kind != SourcePieceKind::Token(start))
        {
            result.push(pending.pop_front().unwrap());
        }
        let Some(last) = pending
            .iter()
            .position(|n| n.last().kind == SourcePieceKind::Token(end))
        else {
            result.extend(pending);
            return result;
        };
        let mut body: Vec<_> = pending.drain(..=last).collect();
        let Some(equals) = body.iter().position(|n| n.first().text == "=") else {
            result.extend(body);
            continue;
        };
        let mut split = equals + 1;
        while body.get(split).is_some_and(|n| {
            !matches!(n.first().kind, SourcePieceKind::Token(_)) && !n.first().newline_before
        }) {
            split += 1;
        }
        let tail = body.split_off(split);
        result.push(Node::Field {
            header: body,
            result: tail,
        });
    }
    result.extend(pending);
    result
}

// Locate an AST child's start in its enclosing delimiter sequence. Groups
// without retained AST spans (notably () and tuples) are matched by parsing
// the complete group. This uses the existing grammar without changing it.
fn argument_node(nodes: &[Node<'_>], term: &Term, tokens: &[Token]) -> Option<usize> {
    if let Some(span) = term.source_span() {
        return nodes.iter().position(|node| {
            let (SourcePieceKind::Token(first), SourcePieceKind::Token(last)) =
                (node.first().kind, node.last().kind)
            else {
                return false;
            };
            {
                let pos = |p: crate::FilePos| (p.r, p.c);
                pos(tokens[first].span().start) <= pos(span.start)
                    && pos(span.start) < pos(tokens[last].span().end)
            }
        });
    }
    nodes.iter().position(|node| {
        let Node::Group { open, close, .. } = node else {
            return false;
        };
        let (SourcePieceKind::Token(start), SourcePieceKind::Token(end)) = (open.kind, close.kind)
        else {
            return false;
        };
        // A square suffix holds its argument directly; parentheses are part
        // of the argument AST (Group/Tuple/Unit/TypedBinder).
        let range = if open.text == "[" {
            start + 1..end
        } else {
            start..end + 1
        };
        let len = range.len();
        let mut isolated = tokens[range].to_vec();
        isolated.push(tokens.last().unwrap().clone()); // existing EOF sentinel
        let mut next = 0;
        matches!(Term::parse(&isolated, &mut next), Ok(Some(ref parsed))
            if next == len && parsed == term)
    })
}

// The leading node is the callee or #continue keyword. The parser has
// already separated the actual argument/state terms; map those back to trivia.
fn argument_breaks(nodes: &[Node<'_>], arguments: &[Term], tokens: &[Token]) -> Option<Vec<usize>> {
    let mut breaks = Vec::new();
    let mut after = 1;
    for argument in arguments {
        let at = after + argument_node(nodes.get(after..)?, argument, tokens)?;
        // Numeric suffixes are applications in the AST, but stay glued.
        if !nodes[at].first().glued_before {
            breaks.push(at);
        }
        after = at + 1;
    }
    (!breaks.is_empty()).then_some(breaks)
}

fn application_candidate(
    nodes: &[Node<'_>],
    tokens: &[Token],
    start: usize,
    stop_at_left_brace: bool,
    stop_at_match_arm_boundary: bool,
) -> Option<(Term, usize)> {
    let mut end = start;
    let option = TermParseOption {
        stop_at_left_brace,
        stop_at_match_arm_boundary,
    };
    let parsed = Term::parse_with_option(tokens, &mut end, Some(option)).ok()??;
    match parsed {
        app @ Term::Application { .. } => Some((app, end)),
        Term::Arrow(arrow) => {
            // The application domain is an actual child of the Arrow AST.
            // Its end is the first arrow at this delimiter depth, not an
            // arrow nested inside an argument's parentheses or brackets.
            let crate::ArrowParameter::Domain(domain) = arrow.parameter else {
                return None;
            };
            if !matches!(*domain, Term::Application { .. }) {
                return None;
            }
            let arrow = nodes.iter().find(|n| n.first().text == "->")?;
            let SourcePieceKind::Token(end) = arrow.first().kind else {
                return None;
            };
            Some((*domain, end))
        }
        _ => None,
    }
}

// Header grammar stops at a brace, while expression applications can own
// unparenthesized struct/block/control-flow arguments. Accept only the parse
// that matches an actual application in the original source AST.
fn application_at(
    nodes: &[Node<'_>],
    tokens: &[Token],
    start: usize,
    layouts: &SyntaxLayouts<'_>,
) -> Option<(Term, usize)> {
    for stop_at_left_brace in [true, false] {
        for stop_at_match_arm_boundary in [true, false] {
            if let Some((term, end)) = application_candidate(
                nodes,
                tokens,
                start,
                stop_at_left_brace,
                stop_at_match_arm_boundary,
            ) && layouts.application(&term)
            {
                return Some((term, end));
            }
        }
    }
    None
}

// Reserved item keywords are confirmed by the real declaration parser.
// Nested delimiters are opaque here, including punctuation inside binder types.
fn declaration_header(nodes: &[Node<'_>], tokens: &[Token]) -> Option<(usize, Vec<usize>)> {
    let first = nodes.first()?.first();
    let SourcePieceKind::Token(start) = first.kind else {
        return None;
    };
    let implementation = first.text == "#impl";
    let mut parsed_end = start;
    if implementation {
        crate::ImplementationDeclaration::parse(tokens, &mut parsed_end).ok()??;
    } else if matches!(first.text, "#fn" | "#pub") {
        crate::FunctionDeclaration::parse(tokens, &mut parsed_end).ok()??;
    } else if first.text != "#action" {
        return None;
    }
    let end = nodes.iter().position(|n| n.first().text == "{")?;
    let mut boundaries = Vec::new();
    let mut in_binders = implementation;
    for (i, node) in nodes.iter().enumerate().take(end).skip(1) {
        let a = node.first();
        if !matches!(a.kind, SourcePieceKind::Token(_)) {
            continue;
        }
        if in_binders && a.text == "(" {
            boundaries.push(i);
        } else if in_binders && a.text == ":" {
            boundaries.push(i);
            in_binders = false;
        } else if matches!(a.text, "#requires" | "#with" | "#when") {
            boundaries.push(i);
        } else {
            in_binders = false;
        }
    }
    (!boundaries.is_empty()).then_some((end, boundaries))
}

fn structure<'a>(
    nodes: Vec<Node<'a>>,
    tokens: &[Token],
    layouts: &SyntaxLayouts<'_>,
) -> Vec<Node<'a>> {
    let mut result = Vec::new();
    let mut nodes = std::collections::VecDeque::from(nodes);
    while !nodes.is_empty() {
        // Match arm ranges come from the complete source AST, including arms
        // whose block result has no comma. Nested delimiters are opaque here.
        let first = nodes.front().unwrap().first();
        if let SourcePieceKind::Token(start) = first.kind {
            let pos = tokens[start].span().start;
            if let Some(arm) = layouts.arms.get(&(pos.r, pos.c))
                && let Some(span) = arm.span
                && let Some(end) = nodes.iter().position(|n| {
                    matches!(n.last().kind, SourcePieceKind::Token(i) if tokens[i].span().end == span.end)
                })
                && let Some(arrow) = nodes.iter().take(end + 1).position(|n| {
                    n.first().text == "=>" && matches!(n.first().kind, SourcePieceKind::Token(_))
                })
            {
                let mut body: Vec<_> = nodes.drain(..=end).collect();
                let mut split = arrow + 1;
                while body.get(split).is_some_and(|n| {
                    !matches!(n.first().kind, SourcePieceKind::Token(_))
                        && !n.first().newline_before
                }) {
                    split += 1;
                }
                let tail = body.split_off(split);
                let header = structure(body, tokens, layouts);
                let tail = structure(tail, tokens, layouts);
                result.push(Node::MatchArm { header, result: tail });
                continue;
            }
        }
        if let Some((end, boundaries)) = declaration_header(nodes.make_contiguous(), tokens) {
            let header: Vec<_> = nodes.drain(..end).collect();
            let mut sections = Vec::new();
            let mut iter = header.into_iter();
            let mut previous = 0;
            for boundary in boundaries.into_iter().chain(std::iter::once(end)) {
                let mut section: Vec<_> = iter.by_ref().take(boundary - previous).collect();
                previous = boundary;
                // Avoid recognizing this header again while retaining the
                // existing application layout within each type/target.
                let head = section.remove(0);
                let mut structured = vec![head];
                structured.extend(structure(section, tokens, layouts));
                sections.push(structured);
            }
            result.push(Node::Header { sections });
            continue;
        }
        let mut run = None;
        if let SourcePieceKind::Token(start) = nodes.front().unwrap().first().kind {
            let contiguous = nodes.make_contiguous();
            if let Some((parsed, end)) = application_at(contiguous, tokens, start, layouts) {
                let Term::Application { arguments, .. } = &parsed else {
                    unreachable!()
                };
                if let Some(last) = nodes.iter().position(
                    |n| matches!(n.last().kind, SourcePieceKind::Token(i) if i + 1 == end),
                ) {
                    let body = &nodes.make_contiguous()[..=last];
                    if let Some(breaks) = argument_breaks(body, arguments, tokens) {
                        run = Some((last + 1, breaks, false));
                    }
                }
            }

            let first = nodes.front().unwrap();
            if run.is_none() && first.first().text == "#loop" {
                let mut end = start + 1;
                if let Ok(Some(loop_)) = LoopStatement::parse(tokens, &mut end) {
                    // The loop body is outside the state-header layout.
                    let states: Vec<_> = nodes
                        .iter()
                        .enumerate()
                        .skip(1)
                        .take_while(|(_, n)| n.first().text != "{")
                        .filter_map(|(i, n)| (n.first().text == "(").then_some(i))
                        .collect();
                    if !states.is_empty() && states.len() == loop_.parameters.len() {
                        run = Some((states.last().unwrap() + 1, states, true));
                    }
                }
            } else if run.is_none() && first.first().text == "#continue" {
                let pos = tokens[start].span().start;
                if let Some((span, states)) = layouts.continuations.get(&(pos.r, pos.c))
                    && let Some(end) = nodes.iter().position(|n| {
                        n.first().text == ";"
                            && matches!(n.first().kind,
                            SourcePieceKind::Token(i) if tokens[i].span().end == span.end)
                    })
                    && let Some(breaks) =
                        argument_breaks(&nodes.make_contiguous()[..end], states, tokens)
                {
                    run = Some((end, breaks, false));
                }
            }
        }
        if let Some((end, mut breaks, loop_header)) = run {
            let mut body: Vec<_> = nodes.drain(..end).collect();
            if !loop_header
                && body
                    .iter()
                    .any(|n| matches!(n.first().text, "{" | "#if" | "#match" | "#loop"))
            {
                // Each compound argument owns its header/body indent. Keeping
                // these nodes directly in the call run would align closing
                // braces with the callee and reset subsequent argument indent.
                let original_breaks = breaks;
                breaks = Vec::new();
                let end = body.len();
                let mut raw = body.into_iter();
                body = structure(
                    raw.by_ref().take(original_breaks[0]).collect(),
                    tokens,
                    layouts,
                );
                let mut previous = original_breaks[0];
                for boundary in original_breaks
                    .into_iter()
                    .skip(1)
                    .chain(std::iter::once(end))
                {
                    breaks.push(body.len());
                    body.push(Node::Argument {
                        body: structure(
                            raw.by_ref().take(boundary - previous).collect(),
                            tokens,
                            layouts,
                        ),
                    });
                    previous = boundary;
                }
            }
            result.push(Node::Layout {
                body,
                breaks,
                loop_header,
            });
        } else {
            result.push(nodes.pop_front().unwrap());
        }
    }
    result
}

#[derive(Default)]
struct Writer {
    output: String,
    column: usize,
    pending_line: bool,
}

impl Writer {
    fn newline(&mut self, blank: bool) {
        if !self.output.is_empty() && !self.output.ends_with('\n') {
            self.output.push('\n');
        }
        if blank && !self.output.is_empty() && !self.output.ends_with("\n\n") {
            self.output.push('\n');
        }
        self.column = 0;
        self.pending_line = false;
    }
    fn text(&mut self, text: &str, indent: usize, spaced: bool) {
        if self.column == 0 {
            self.output.push_str(&"    ".repeat(indent));
            self.column = indent * 4;
        } else if spaced {
            self.output.push(' ');
            self.column += 1;
        }
        self.output.push_str(text);
        self.column = text
            .rsplit_once('\n')
            .map_or(self.column + text.chars().count(), |(_, tail)| {
                tail.chars().count()
            });
    }
    fn flat_nodes(&mut self, nodes: &[Node<'_>], indent: usize) {
        let mut previous = None;
        for node in nodes {
            let a = node.first();
            let spaced = previous.is_some_and(|p| {
                a.kind == SourcePieceKind::BlockComment || !a.glued_before && space(p, a.text)
            });
            match node {
                Node::Atom(a) => self.text(a.text, indent, spaced),
                Node::Group {
                    open,
                    body,
                    close,
                    compact,
                } => {
                    self.text(open.text, indent, spaced);
                    if *compact && !body.is_empty() {
                        self.text(" ", indent, false);
                    }
                    self.flat_nodes(body, indent);
                    self.text(close.text, indent, *compact && !body.is_empty());
                }
                Node::Layout { body, .. } | Node::Argument { body } => {
                    if spaced && self.column > 0 {
                        self.text(" ", indent, false);
                    }
                    self.flat_nodes(body, indent);
                }
                Node::Header { .. } | Node::Field { .. } | Node::MatchArm { .. } => {
                    unreachable!("declaration/arm cannot be a compact tail")
                }
            }
            previous = Some(node.last().text);
        }
    }
    fn nodes(&mut self, nodes: &[Node<'_>], indent: usize, broken: bool) {
        self.nodes_with_breaks(nodes, indent, broken, &[]);
    }
    fn nodes_with_breaks(
        &mut self,
        nodes: &[Node<'_>],
        indent: usize,
        broken: bool,
        breaks: &[usize],
    ) {
        let arrow_breaks = arrow_breaks(nodes, WIDTH.saturating_sub(self.column.max(indent * 4)));
        let mut previous: Option<&str> = None;
        let mut continuation = false;
        let mut forall_binders = 0usize;
        for (i, node) in nodes.iter().enumerate() {
            let atom = node.first();
            let comment = matches!(
                atom.kind,
                SourcePieceKind::LineComment | SourcePieceKind::BlockComment
            );
            let trailing_comment = comment && !atom.newline_before && previous.is_some();
            let mut spaced = previous.is_some_and(|p| !atom.glued_before && space(p, atom.text));
            if comment && previous.is_some() {
                spaced = true;
            }
            if arrow_breaks[i] == ArrowBreak::Required || breaks.contains(&i) {
                self.newline(false);
                continuation = true;
            } else if (self.pending_line && !trailing_comment) || (comment && atom.newline_before) {
                self.newline(atom.blank_before);
                continuation = false;
            } else if !trailing_comment && spaced && self.column > indent * 4 {
                // A syntax unit remains flat if it fits; otherwise break at its
                // boundary. Indivisible tokens/comments are allowed to exceed 100.
                let arrow_width = nodes.get(i + 1).map_or(0, |next| {
                    if matches!(next.first().kind, SourcePieceKind::Token(_)) {
                        match next.first().text {
                            "->" | "=>" => 3,
                            "-?>" => 4,
                            _ => 0,
                        }
                    } else {
                        0
                    }
                });
                let width = match node {
                    // Keep the callee/header on the preceding line when it fits;
                    // the run itself decides whether to expand its arguments.
                    Node::Layout { body, breaks, .. } => flat_width(&body[..breaks[0]]),
                    Node::Header { sections } => flat_width(&sections[0]),
                    Node::Field { header, .. } | Node::MatchArm { header, .. } => {
                        flat_width(header)
                    }
                    Node::Group { open, .. } if open.text == "(" => {
                        // A commented group that would expand even on a fresh
                        // line only needs room for its opener. Expansion can
                        // introduce hard breaks around the comments.
                        node.flat_width().filter(|width| {
                            (indent + 1) * 4 + width <= WIDTH || !node.has_block_comment()
                        })
                    }
                    _ => node.flat_width(),
                }
                .unwrap_or(1)
                    + arrow_width;
                if !matches!(atom.text, "->" | "-?>" | "=>" | "{")
                    && self.column + 1 + width > WIDTH
                {
                    self.newline(false);
                    // A width break after a block comment becomes a hard
                    // boundary on the next pass. Use the same indent that an
                    // explicit line break would use, including for type bodies.
                    continuation = nodes[i - 1].last().kind != SourcePieceKind::BlockComment
                        || arrow_breaks[i] == ArrowBreak::IfNeeded;
                }
            }
            let current_indent = indent + usize::from(continuation);
            match node {
                Node::Field { header, result } | Node::MatchArm { header, result } => {
                    let fits = node.flat_width().is_some_and(|width| {
                        self.column.max(current_indent * 4)
                            + usize::from(spaced && self.column > 0)
                            + width
                            <= WIDTH
                    });
                    if spaced && self.column > 0 {
                        self.text(" ", current_indent, false);
                    }
                    let guard = header.iter().position(|n| {
                        n.first().text == "#if"
                            && matches!(n.first().kind, SourcePieceKind::Token(_))
                    });
                    let header_fits = flat_width(header)
                        .is_some_and(|width| self.column.max(current_indent * 4) + width <= WIDTH);
                    if !header_fits && let Some(guard) = guard {
                        self.nodes(&header[..guard], current_indent, false);
                        self.newline(false);
                        self.nodes(&header[guard..], current_indent + 1, false);
                    } else {
                        self.nodes(header, current_indent, false);
                    }
                    if fits {
                        self.text(" ", current_indent, false);
                    } else {
                        self.newline(false);
                    }
                    self.nodes(result, current_indent + usize::from(!fits), false);
                    self.pending_line = true;
                }
                Node::Argument { body } => {
                    if spaced && self.column > 0 {
                        self.text(" ", current_indent, false);
                    }
                    self.nodes(body, current_indent, false);
                }
                Node::Header { sections } => {
                    let suffix = if matches!(nodes.get(i + 1), Some(Node::Group { body, .. }) if body.is_empty())
                    {
                        3
                    } else {
                        2
                    };
                    let fits = node.flat_width().is_some_and(|width| {
                        self.column.max(current_indent * 4)
                            + usize::from(spaced && self.column > 0)
                            + width
                            + suffix
                            <= WIDTH
                    });
                    if spaced && self.column > 0 {
                        self.text(" ", current_indent, false);
                    }
                    for (section_index, section) in sections.iter().enumerate() {
                        if section_index > 0 {
                            if fits {
                                self.text(" ", current_indent, false);
                            } else {
                                self.newline(false);
                            }
                        }
                        self.nodes(
                            section,
                            current_indent + usize::from(!fits && section_index > 0),
                            false,
                        );
                    }
                    if !fits {
                        self.pending_line = true;
                    }
                }
                Node::Layout {
                    body,
                    breaks,
                    loop_header,
                } => {
                    let suffix = if *loop_header {
                        2 // space and opening body brace
                    } else {
                        nodes.get(i + 1).map_or(0, |next| match next.first().text {
                            ";" | "," => 1,
                            "->" | "=>" => 3,
                            "-?>" => 4,
                            _ => 0,
                        })
                    };
                    let fits = node.flat_width().is_some_and(|w| {
                        self.column.max(current_indent * 4)
                            + usize::from(spaced && self.column > 0)
                            + w
                            + suffix
                            <= WIDTH
                    });
                    // Spacing before this run belongs to the outer sequence.
                    if spaced && self.column > 0 {
                        self.text(" ", current_indent, false);
                    }
                    self.nodes_with_breaks(
                        body,
                        current_indent,
                        false,
                        if fits { &[] } else { breaks },
                    );
                    if *loop_header && !fits {
                        self.pending_line = true;
                    }
                }
                Node::Atom(a) => {
                    self.text(a.text, current_indent, spaced);
                    if a.text == "#forall" {
                        forall_binders += 1;
                    }
                    let list_comma = a.text == "," && forall_binders == 0;
                    if a.text == "," {
                        forall_binders = forall_binders.saturating_sub(1);
                    }
                    if a.kind == SourcePieceKind::LineComment
                        || a.text == ";"
                        || (broken && list_comma)
                    {
                        self.pending_line = true;
                    }
                    if a.kind == SourcePieceKind::BlockComment
                        && nodes.get(i + 1).is_some_and(|n| n.first().newline_before)
                    {
                        self.pending_line = true;
                    }
                }
                Node::Group {
                    open,
                    body,
                    close,
                    compact,
                } => {
                    let fits = node.flat_width().is_some_and(|w| {
                        self.column.max(current_indent * 4)
                            + usize::from(spaced && self.column > 0)
                            + w
                            + if *compact {
                                compact_suffix_width(&nodes[i + 1..])
                            } else {
                                0
                            }
                            <= WIDTH
                    });
                    self.text(open.text, current_indent, spaced);
                    if body.is_empty() {
                        self.text(
                            close.text,
                            if open.text == "{" {
                                indent
                            } else {
                                current_indent
                            },
                            false,
                        );
                    } else if fits {
                        if *compact {
                            self.text(" ", current_indent, false);
                        }
                        if *compact {
                            self.flat_nodes(body, current_indent);
                        } else {
                            self.nodes(body, current_indent, false);
                        }
                        self.text(
                            close.text,
                            if open.text == "{" {
                                indent
                            } else {
                                current_indent
                            },
                            *compact,
                        );
                    } else {
                        self.newline(false);
                        self.nodes(
                            body,
                            if open.text == "{" {
                                indent + 1
                            } else {
                                current_indent + 1
                            },
                            true,
                        );
                        self.newline(false);
                        self.text(
                            close.text,
                            if open.text == "{" {
                                indent
                            } else {
                                current_indent
                            },
                            false,
                        );
                    }
                    if open.text == "{"
                        && nodes[i + 1..]
                            .iter()
                            .find(|n| matches!(n.first().kind, SourcePieceKind::Token(_)))
                            .is_some_and(|n| {
                                !matches!(n.first().text, ";" | "," | "#else" | "." | ".>")
                            })
                    {
                        self.pending_line = true;
                    }
                }
            }
            previous = Some(node.last().text);
        }
    }
}

/// Four-space delimiter layout, normalized horizontal spacing, LF trivia and a
/// 100-Unicode-scalar line-width target. Literal/comment bytes are opaque. Both
/// token/comment preservation and position-free parsed syntax are verified.
pub fn format_source(source: &str) -> Result<String> {
    let original = LosslessSource::parse(source)?;
    // At EOF the scanner includes a lone CR in a line comment. Appending LF
    // would reclassify that CR as a CRLF terminator and change protected bytes.
    if source.ends_with('\r')
        && original
            .pieces()
            .last()
            .is_some_and(|p| p.kind == SourcePieceKind::LineComment)
    {
        return Err(Error::MessageWithSpan(
            "cannot add final LF after a line comment ending in lone CR without changing comment bytes".into(),
            original.tokens().last().unwrap().span(),
        ));
    }
    let mut previous_end = 0;
    let mut previous_numeric = false;
    let atoms = original.pieces().iter().filter(|p| p.kind != SourcePieceKind::Whitespace).map(|p| {
        let gap = &source[previous_end..p.range.start];
        previous_end = p.range.end;
        let glued_before = previous_numeric && gap.is_empty() && matches!(p.kind, SourcePieceKind::Token(i) if matches!(original.tokens()[i], crate::Token::Identifier(_)));
        previous_numeric = matches!(p.kind, SourcePieceKind::Token(i) if matches!(original.tokens()[i], crate::Token::IntegerLiteral(_)));
        Atom { text: &source[p.range.clone()], kind: p.kind,
            glued_before, newline_before: gap.contains(['\n', '\r']),
            blank_before: gap.chars().filter(|c| *c == '\n').count() > 1 }
    });
    let layouts = SyntaxLayouts::new(original.syntax());
    let nodes = group(&mut atoms.peekable(), None, original.tokens(), &layouts)?;
    let mut writer = Writer::default();
    writer.nodes(&nodes, 0, false);
    writer.newline(false);
    let candidate = LosslessSource::parse(&writer.output)?;
    if !original.same_non_whitespace(&candidate)
        || !original.same_syntax_without_positions(&candidate)?
    {
        return Err(Error::Message(
            "formatter changed tokens, comments, or position-free syntax".into(),
        ));
    }
    Ok(writer.output)
}
