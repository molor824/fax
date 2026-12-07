use crate::parser::token::TokenError;

mod token;

pub struct Parser<T, E = Error>(pub Box<dyn for<'a> FnOnce(&'a str) -> PResult<'a, T, E>>);

impl<T, E> Parser<T, E> {
    pub fn new(func: impl for<'a> FnOnce(&'a str) -> PResult<'a, T, E> + 'static) -> Self {
        Self(Box::new(func))
    }
    pub fn parse<'a>(self, input: &'a str) -> PResult<'a, T, E> {
        self.0(input)
    }
    pub fn none() -> Self {
        Self::new(move |_| None)
    }
}
impl<T: 'static, E: 'static> Parser<T, E> {
    pub fn ok(value: T) -> Parser<T, E> {
        Parser::new(move |src| Some((src, Ok(value))))
    }
    pub fn err(err: E) -> Parser<T, E> {
        Parser::new(move |src| Some((src, Err(err))))
    }
    pub fn and<T2>(self, other: impl FnOnce(T) -> Parser<T2, E> + 'static) -> Parser<T2, E> {
        Parser::new(move |src| match self.parse(src)? {
            (next, Ok(a)) => other(a).parse(next),
            (next, Err(e)) => Some((next, Err(e))),
        })
    }
    pub fn or(self, other: impl FnOnce() -> Parser<T, E> + 'static) -> Parser<T, E> {
        Parser::new(move |src| match self.parse(src) {
            None => other().parse(src),
            rest => rest,
        })
    }
    pub fn map<T2>(self, map: impl FnOnce(T) -> T2 + 'static) -> Parser<T2, E> {
        Parser::new(move |src| match self.parse(src)? {
            (next, Ok(a)) => Some((next, Ok(map(a)))),
            (next, Err(e)) => Some((next, Err(e))),
        })
    }
    pub fn map_err<E2>(self, map: impl FnOnce(E) -> E2 + 'static) -> Parser<T, E2> {
        Parser::new(move |src| match self.parse(src)? {
            (next, Err(e)) => Some((next, Err(map(e)))),
            (next, Ok(a)) => Some((next, Ok(a))),
        })
    }
    pub fn discard_err<E2>(self) -> Parser<T, E2> {
        Parser::new(|src| match self.parse(src)? {
            (_, Err(_)) => None,
            (next, Ok(a)) => Some((next, Ok(a))),
        })
    }
}

pub fn any_char() -> Parser<char, ()> {
    Parser::new(|src| src.chars().next().map(|ch| (&src[ch.len_utf8()..], Ok(ch))))
}
pub fn eq_char(cmp: char) -> Parser<char, ()> {
    any_char().and(move |ch| {
        if ch == cmp {
            Parser::ok(ch)
        } else {
            Parser::none()
        }
    })
}
pub fn match_char(mut predicate: impl FnMut(char) -> bool + 'static) -> Parser<char, ()> {
    any_char().and(move |ch| {
        if predicate(ch) {
            Parser::ok(ch)
        } else {
            Parser::none()
        }
    })
}
pub fn string(str: &'static str) -> Parser<&'static str, ()> {
    Parser::new(move |src| {
        if src.starts_with(str) {
            Some((&src[str.len()..], Ok(str)))
        } else {
            None
        }
    })
}
pub fn fold<I, A: 'static, E>(
    mut parser: impl FnMut() -> Parser<I, E> + 'static,
    mut accumulator: impl FnMut(A, I) -> A + 'static,
    mut initial: A,
) -> Parser<A, E> {
    Parser::new(move |mut src| {
        loop {
            match parser().parse(src) {
                Some((next, Ok(a))) => {
                    src = next;
                    initial = accumulator(initial, a);
                }
                Some((next, Err(e))) => return Some((next, Err(e))),
                None => return Some((src, Ok(initial))),
            }
        }
    })
}

type PResult<'a, T, E = Error> = Option<(&'a str, Result<T, E>)>;

#[derive(Debug, Clone, thiserror::Error)]
pub enum Error {
    #[error("{0}")]
    Token(#[from] TokenError),
}
