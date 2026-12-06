use crate::parser::token::TokenError;

mod token;

#[derive(Clone, Copy)]
pub struct Source<'a> {
    pub source: &'a str,
    pub cursor: usize,
}
impl<'a> Source<'a> {
    pub fn new(source: &'a str) -> Self {
        Self { source, cursor: 0 }
    }
    pub fn any_char(&mut self) -> Option<char> {
        let Some(ch) = self.source[self.cursor..].chars().next() else {
            return None;
        };
        self.cursor += ch.len_utf8();
        Some(ch)
    }
    pub fn eq_char(&mut self, compare: char) -> Option<char> {
        self.match_char(|ch| ch == compare)
    }
    pub fn match_char(&mut self, predicate: impl FnOnce(char) -> bool) -> Option<char> {
        let prev = self.cursor;
        let ch = self.any_char()?;
        if predicate(ch) {
            Some(ch)
        } else {
            self.cursor = prev;
            None
        }
    }
    pub fn str_sequence<'b>(&mut self, seq: &'b str) -> Option<&'b str> {
        if self.source.starts_with(seq) {
            self.cursor += seq.len();
            Some(seq)
        } else {
            None
        }
    }
    pub fn oneof_str<'b>(&mut self, seqs: impl IntoIterator<Item = &'b str>) -> Option<&'b str> {
        for seq in seqs {
            if let Some(s) = self.str_sequence(seq) {
                return Some(s);
            }
        }
        None
    }
    pub fn fold<I, A, E>(
        &mut self,
        mut p: impl FnMut(&mut Self) -> PResult<I, E>,
        mut accumulator: impl FnMut(A, I) -> A,
        mut initial: A,
    ) -> PResult<A, E> {
        loop {
            match p(self)? {
                Some(item) => initial = accumulator(initial, item),
                None => return Ok(Some(initial)),
            }
        }
    }
}

type PResult<T, E = Error> = Result<Option<T>, E>;

#[derive(Debug, thiserror::Error)]
pub enum Error {
    #[error("{0}")]
    Token(#[from] TokenError),
}
