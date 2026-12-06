use num_bigint::BigUint;

use crate::parser::{PResult, Source};

impl<'a> Source<'a> {
    fn digit(&mut self, radix: u32) -> PResult<u32, TokenError> {
        Ok(self
            .match_char(|ch| {
                if radix <= 10 {
                    ch.is_ascii_digit()
                } else {
                    ch.is_ascii_alphanumeric()
                }
            })
            .and_then(|ch| match ch.to_digit(radix) {
                Some(d) => Some(d),
                None => None,
            }))
    }
    fn integer(&mut self, radix: u32) -> PResult<BigUint, TokenError> {
        self.fold(
            |src| src.digit(radix),
            |bigint: Option<BigUint>, digit| {
                Some(bigint.unwrap_or_else(|| BigUint::from(digit)) * radix + digit)
            },
            None,
        )
        .and_then(|num| Ok(num.flatten()))
    }
    fn full_integer(&mut self) -> PResult<(u32, BigUint), TokenError> {
        let radix = self
            .oneof_str(["0x", "0o", "0b"])
            .map(|seq| match seq {
                "0x" => 16,
                "0o" => 8,
                "0b" => 2,
                _ => unreachable!(),
            })
            .unwrap_or(10);
        let Some(int) = self.integer(radix)? else {
            return if radix != 10 {
                Err(TokenError::ExpectedInt)
            } else {
                Ok(None)
            };
        };
        Ok(Some((radix, int)))
    }
}

#[derive(Debug, thiserror::Error)]
pub enum TokenError {
    #[error("{0:?} is an invalid digit")]
    InvalidDigit(char),
    #[error("expected integer after base prefix")]
    ExpectedInt,
}

#[cfg(test)]
mod tests {
    use crate::parser::Source;

    #[test]
    fn integers() {
        let mut src = Source::new("0x123456789abcdef0123456789abcdef0");
        println!("{:?}", src.full_integer());
    }
}
