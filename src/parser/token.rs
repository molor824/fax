use num_bigint::BigUint;

use crate::parser::{Parser, fold, match_char, string};

fn digit(radix: u32) -> Parser<u32, TokenError> {
    match_char(move |ch| {
        if radix <= 10 {
            ch.is_ascii_digit()
        } else {
            ch.is_alphanumeric()
        }
    })
    .discard_err()
    .and(move |ch| match ch.to_digit(radix) {
        Some(d) => Parser::ok(d),
        None => Parser::err(TokenError::InvalidDigit(ch)),
    })
}
fn integer(radix: u32) -> Parser<BigUint, TokenError> {
    fold(
        move || digit(radix),
        move |bigint: Option<BigUint>, digit| {
            Some(bigint.unwrap_or_else(|| BigUint::from(digit)) * radix + digit)
        },
        None,
    )
    .and(|num| match num {
        Some(n) => Parser::ok(n),
        None => Parser::none(),
    })
}
fn full_integer() -> Parser<(u32, BigUint), TokenError> {
    let radix = string("0b")
        .map(|_| 2)
        .or(|| string("0o").map(|_| 8))
        .or(|| string("0x").map(|_| 16))
        .or(|| Parser::ok(10));
    radix
        .discard_err()
        .and(|radix| integer(radix).map(move |num| (radix, num)))
}

#[derive(Debug, Clone, thiserror::Error)]
pub enum TokenError {
    #[error("{0:?} is an invalid digit")]
    InvalidDigit(char),
    #[error("expected integer after base prefix")]
    ExpectedInt,
}

#[cfg(test)]
mod tests {
    use crate::parser::token::full_integer;

    #[test]
    fn integers() {
        let src = "0x123456789abcdef0123456789abcdef0";
        println!("{:?}", full_integer().parse(src));
    }
}
