#[cfg(not(target_arch = "wasm32"))]
mod properties {
    use hew_lexer::{lex, Token};
    use hew_parser::ast::{Expr, IntRadix, Item, Literal, Stmt};
    use proptest::prelude::*;

    fn assert_literal(spelling: &str, token: Token<'_>, expected: Literal) {
        let adjacent = format!("{spelling} {spelling}");
        let tokens: Vec<_> = lex(&adjacent).into_iter().map(|(token, _)| token).collect();
        assert_eq!(tokens, [token.clone(), token], "{spelling:?}");

        let result = hew_parser::parse(&format!("fn main() {{ let x = {spelling}; }}"));
        assert!(
            result.errors.is_empty(),
            "{spelling:?}: {:?}",
            result.errors
        );
        let Item::Function(function) = &result.program.items[0].0 else {
            panic!("expected function");
        };
        let Stmt::Let {
            value: Some((expr, _)),
            ..
        } = &function.body.stmts[0].0
        else {
            panic!("expected initialised binding");
        };
        assert_eq!(*expr, Expr::Literal(expected), "{spelling:?}");
    }

    // Generate source alongside its scalar, independently of Hew's decoder.
    fn spelled_char(quote: char) -> impl Strategy<Value = (String, char)> {
        let named = prop::sample::select(vec![
            (r"\n".to_owned(), '\n'),
            (r"\t".to_owned(), '\t'),
            (r"\r".to_owned(), '\r'),
            (r"\0".to_owned(), '\0'),
            (r"\\".to_owned(), '\\'),
            (format!("\\{quote}"), quote),
        ]);
        // A newline ends a character literal, so there it is spelled only by
        // its escape; a string holds it as written.
        let plain = any::<char>()
            .prop_filter("unescaped character", move |&ch| {
                ch != quote && ch != '\\' && !(quote == '\'' && ch == '\n')
            })
            .prop_map(|ch| (ch.to_string(), ch));
        let byte = (0u8..=0x7F, any::<bool>()).prop_map(|(b, upper)| {
            let spelling = if upper {
                format!(r"\x{b:02X}")
            } else {
                format!(r"\x{b:02x}")
            };
            (spelling, char::from(b))
        });
        let scalar = prop_oneof![any::<char>(), any::<u8>().prop_map(char::from)];
        let unicode = (scalar, 1..=6_usize, any::<bool>()).prop_map(|(ch, width, upper)| {
            let value = u32::from(ch);
            let spelling = if upper {
                format!(r"\u{{{value:0width$X}}}")
            } else {
                format!(r"\u{{{value:0width$x}}}")
            };
            (spelling, ch)
        });
        prop_oneof![plain, named, byte, unicode]
    }

    proptest! {
        #![proptest_config(ProptestConfig::with_cases(128))]

        #[test]
        fn char_spellings_round_trip((body, ch) in spelled_char('\'')) {
            let spelling = format!("'{body}'");
            assert_literal(&spelling, Token::CharLit(&spelling), Literal::Char(ch));
        }

        #[test]
        fn string_escapes_round_trip(chars in prop::collection::vec(spelled_char('"'), 0..24)) {
            let body: String = chars.iter().map(|(spelling, _)| spelling.as_str()).collect();
            let expected: String = chars.iter().map(|&(_, ch)| ch).collect();
            let spelling = format!("\"{body}\"");
            assert_literal(&spelling, Token::StringLit(&spelling), Literal::String(expected));
        }

        #[test]
        fn integer_spellings_preserve_value_and_radix(
            value in prop_oneof![8 => any::<u64>(), 1 => Just(0), 1 => Just(u64::MAX)],
            gaps in any::<u64>(),
            uppercase in any::<u64>(),
            upper_prefix in any::<bool>(),
        ) {
            for (prefix, digits, radix) in [
                ("", value.to_string(), IntRadix::Decimal),
                ("0x", format!("{value:x}"), IntRadix::Hex),
                ("0o", format!("{value:o}"), IntRadix::Octal),
                ("0b", format!("{value:b}"), IntRadix::Binary),
            ] {
                let mut spelling = if upper_prefix {
                    prefix.to_ascii_uppercase()
                } else {
                    prefix.to_owned()
                };
                for (index, digit) in digits.chars().enumerate() {
                    if index > 0 && gaps & (1 << index) != 0 {
                        spelling.push('_');
                    }
                    let digit = if uppercase & (1 << index) != 0 {
                        digit.to_ascii_uppercase()
                    } else {
                        digit
                    };
                    spelling.push(digit);
                }
                assert_literal(
                    &spelling,
                    Token::Integer(&spelling),
                    Literal::Integer { value: i128::from(value), radix },
                );
            }
        }
    }
}

#[test]
fn char_literal_rejects_unterminated_unicode_escape() {
    // The lexer regex requires a closing `}`; an unterminated escape must not
    // silently parse — fail closed.
    let result = hew_parser::parse(r"fn main() { let c = '\u{202E'; }");
    assert!(
        !result.errors.is_empty(),
        "unterminated \\u{{ escape must be rejected"
    );
}
