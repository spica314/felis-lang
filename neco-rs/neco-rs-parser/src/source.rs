use crate::{
    Parse, Result, SourceFile, Token,
    lexer::{self, TokenEndOfFile},
};

pub fn parse_source(source: &str) -> Result<(Vec<Token>, Option<SourceFile>)> {
    let tokens = lexer::lex(source)?;

    let syntax = parse_tokens(&tokens)?;
    Ok((tokens, syntax))
}

pub(crate) fn parse_tokens(tokens: &[Token]) -> Result<Option<SourceFile>> {
    let mut i = 0;
    let syntax = SourceFile::parse(tokens, &mut i)?;
    let _ = TokenEndOfFile::parse(tokens, &mut i)?;
    if i != tokens.len() {
        return Err(
            crate::Error::Message("unexpected token after source file".to_string())
                .with_span(tokens[i.min(tokens.len() - 1)].span()),
        );
    }

    Ok(syntax)
}
