use crate::{Result, Token};

pub trait Parse: Sized {
    type ParseOption;

    fn parse_with_option(
        tokens: &[Token],
        i: &mut usize,
        option: Option<Self::ParseOption>,
    ) -> Result<Option<Self>>;

    fn parse(tokens: &[Token], i: &mut usize) -> Result<Option<Self>> {
        let start = *i;
        Self::parse_with_option(tokens, i, None).map_err(|error| match tokens.get(start) {
            Some(token) => error.with_fallback_span(token.span()),
            None => error,
        })
    }
}
