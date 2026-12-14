use rowan::ast::AstNode;

use crate::{SyntaxToken, TextRange, TextSize, syntax_kind::SyntaxKind as SK};

use super::ast_node;

ast_node! {
    pub struct Lit,
    SK::Lit
}
impl Lit {
    pub fn kind(&self) -> LitKind {
        let token = self.syntax().first_token().unwrap();
        match token.kind() {
            SK::Int => LitKind::Int(LitInt { token }),
            SK::TrueKw | SK::FalseKw => LitKind::Bool(LitBool { token }),
            SK::String => LitKind::String(LitString { token }),
            SK::Byte => LitKind::Byte(LitByte { token }),
            SK::ByteString => LitKind::ByteString(LitByteString { token }),
            _ => unreachable!(),
        }
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LitInt {
    pub(super) token: SyntaxToken,
}
impl LitInt {
    pub fn token(&self) -> &SyntaxToken {
        &self.token
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LitBool {
    token: SyntaxToken,
}
impl LitBool {
    pub fn token(&self) -> &SyntaxToken {
        &self.token
    }
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LitString {
    token: SyntaxToken,
}
impl LitString {
    pub fn token(&self) -> &SyntaxToken {
        &self.token
    }

    /// Decodes a lexed string literal. Error ranges are relative to its token.
    pub fn value(&self) -> Result<String, (&'static str, TextRange)> {
        decode_string_literal(self.token.text())
    }
}

/// The lexer retains source spelling; all semantic consumers use decoded text.
/// Keep the documented quote, backslash and control escapes in one place.
pub(crate) fn decode_string_literal(text: &str) -> Result<String, (&'static str, TextRange)> {
    let contents = &text[1..text.len() - 1];
    let mut decoded = String::with_capacity(contents.len());
    let mut chars = contents.char_indices().peekable();
    while let Some((start, ch)) = chars.next() {
        if ch == '\r' {
            decoded.push(char::from(decode_source_cr(start + 1, &mut chars)?));
            continue;
        }
        if ch != '\\' {
            decoded.push(ch);
            continue;
        }
        let start = TextSize::try_from(start + 1).expect("token offset fits TextSize");
        let (end, escape) = chars.next().ok_or((
            "invalid string escape",
            TextRange::at(start, TextSize::from(1)),
        ))?;
        let value = match escape {
            '"' => '"',
            '\\' => '\\',
            'n' => '\n',
            'r' => '\r',
            't' => '\t',
            _ => {
                let end = TextSize::try_from(end + 1 + escape.len_utf8())
                    .expect("token offset fits TextSize");
                return Err(("invalid string escape", TextRange::new(start, end)));
            }
        };
        decoded.push(value);
    }
    Ok(decoded)
}

/// Decode a source line break at a CR within a string token.
fn decode_source_cr(
    offset: usize,
    chars: &mut std::iter::Peekable<std::str::CharIndices<'_>>,
) -> Result<u8, (&'static str, TextRange)> {
    if chars.next_if(|&(_, ch)| ch == '\n').is_some() {
        return Ok(b'\n');
    }
    let offset = TextSize::try_from(offset).expect("token offset fits TextSize");
    Err((
        "bare carriage return in a literal; write `\\r`",
        TextRange::at(offset, TextSize::from(1)),
    ))
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LitByte {
    token: SyntaxToken,
}
impl LitByte {
    pub fn token(&self) -> &SyntaxToken {
        &self.token
    }

    /// Decodes a lexed byte literal. Error ranges are relative to its token.
    pub fn value(&self) -> Result<u8, (&'static str, TextRange)> {
        decode_byte_literal(self.token.text())
    }
}

/// Decodes one escape sequence after `\` inside a byte or byte string literal.
/// `start` is the byte offset of `\` inside `contents`.
fn decode_byte_escape(
    start: usize,
    contents: &str,
    chars: &mut std::iter::Peekable<std::str::CharIndices<'_>>,
    range: impl Fn(usize, usize) -> TextRange,
) -> Result<u8, (&'static str, TextRange)> {
    // The lexer ends a terminated literal only after an escape's character.
    let (esc_idx, escape) = chars.next().expect("escaped character");
    match escape {
        'n' => Ok(b'\n'),
        'r' => Ok(b'\r'),
        't' => Ok(b'\t'),
        '0' => Ok(0),
        '\\' => Ok(b'\\'),
        '\'' => Ok(b'\''),
        '"' => Ok(b'"'),
        'x' => {
            let digits: String = chars.by_ref().take(2).map(|(_, ch)| ch).collect();
            let end = chars.peek().map_or(contents.len(), |&(end, _)| end);
            if digits.len() != 2 || !digits.bytes().all(|b| b.is_ascii_hexdigit()) {
                return Err(("invalid byte escape", range(start, end)));
            }
            Ok(u8::from_str_radix(&digits, 16).expect("two hex digits"))
        }
        _ => Err((
            "invalid byte escape",
            range(start, esc_idx + escape.len_utf8()),
        )),
    }
}

/// Decodes a byte literal `b'..'`: one ASCII character, or an escape for a
/// control character, a quote, a backslash or any byte (`\xNN`).
pub(crate) fn decode_byte_literal(text: &str) -> Result<u8, (&'static str, TextRange)> {
    // Offsets within the literal's contents, which follow `b'`.
    let range = |start: usize, end: usize| {
        TextRange::new(
            TextSize::try_from(start + 2).expect("token offset fits TextSize"),
            TextSize::try_from(end + 2).expect("token offset fits TextSize"),
        )
    };
    let contents = &text[2..text.len() - 1];
    let mut chars = contents.char_indices().peekable();
    let byte = match chars.next() {
        None => {
            let len = TextSize::try_from(text.len()).expect("token length fits TextSize");
            return Err(("empty byte literal", TextRange::up_to(len)));
        }
        Some((start, '\\')) => decode_byte_escape(start, contents, &mut chars, range)?,
        Some((_, ch)) if ch.is_ascii() => ch as u8,
        Some((_, ch)) => {
            return Err((
                "non-ASCII character in byte literal; use a `\\x` escape",
                range(0, ch.len_utf8()),
            ));
        }
    };
    if chars.peek().is_some() {
        return Err((
            "byte literal holds more than one character",
            range(0, contents.len()),
        ));
    }
    Ok(byte)
}

#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub struct LitByteString {
    token: SyntaxToken,
}
impl LitByteString {
    pub fn token(&self) -> &SyntaxToken {
        &self.token
    }

    /// Decodes a lexed byte string literal. Error ranges are relative to its token.
    pub fn value(&self) -> Result<Vec<u8>, (&'static str, TextRange)> {
        decode_byte_string_literal(self.token.text())
    }
}

/// Returns the inner contents of a terminated `b"..."` token, or `None` if
/// the token reached EOF without an unescaped closing `"`.
fn byte_string_contents(text: &str) -> Option<&str> {
    let body = text.strip_prefix("b\"")?;
    let mut chars = body.char_indices();
    while let Some((idx, ch)) = chars.next() {
        match ch {
            '"' => return Some(&body[..idx]),
            '\\' => {
                chars.next()?;
            }
            _ => {}
        }
    }
    None
}

/// Decodes a byte string literal `b"..."`: zero or more ASCII characters or
/// byte escapes (`\"`, `\\`, `\n`, `\r`, `\t`, `\0`, `\'`, `\xNN`).
pub(crate) fn decode_byte_string_literal(text: &str) -> Result<Vec<u8>, (&'static str, TextRange)> {
    let Some(contents) = byte_string_contents(text) else {
        let len = TextSize::try_from(text.len()).expect("token length fits TextSize");
        return Err(("unterminated byte string literal", TextRange::up_to(len)));
    };
    // Offsets within the literal's contents, which follow `b"`.
    let range = |start: usize, end: usize| {
        TextRange::new(
            TextSize::try_from(start + 2).expect("token offset fits TextSize"),
            TextSize::try_from(end + 2).expect("token offset fits TextSize"),
        )
    };
    let mut decoded = Vec::with_capacity(contents.len());
    let mut chars = contents.char_indices().peekable();
    while let Some((start, ch)) = chars.next() {
        let byte = match ch {
            '\\' => decode_byte_escape(start, contents, &mut chars, range)?,
            '\r' => decode_source_cr(start + 2, &mut chars)?,
            ch if ch.is_ascii() => ch as u8,
            ch => {
                return Err((
                    "non-ASCII character in byte string literal; use a `\\x` escape",
                    range(start, start + ch.len_utf8()),
                ));
            }
        };
        decoded.push(byte);
    }
    Ok(decoded)
}

#[derive(Debug, Clone, PartialEq, Eq, Hash, derive_more::From, derive_more::TryInto)]
pub enum LitKind {
    Int(LitInt),
    Bool(LitBool),
    String(LitString),
    Byte(LitByte),
    ByteString(LitByteString),
}

#[cfg(test)]
mod tests {
    use super::{decode_byte_string_literal, decode_string_literal};
    use crate::{RecoveryMode, SyntaxNode, parse_source_file};

    #[test]
    fn string_source_line_endings() {
        for (source, expected) in [
            ("a\nb", "a\nb"),
            ("a\r\nb", "a\nb"),
            (r"a\nb", "a\nb"),
            (r"a\rb", "a\rb"),
            (r"a\r\nb", "a\r\nb"),
        ] {
            let string = format!("\"{source}\"");
            let bytes = format!("b{string}");
            assert_eq!(decode_string_literal(&string).unwrap(), expected);
            assert_eq!(
                decode_byte_string_literal(&bytes).unwrap(),
                expected.as_bytes()
            );
        }
        assert_eq!(decode_string_literal("\"é\r\n終\"").unwrap(), "é\n終");

        let source = include_str!("../../tests/fixtures/string_bare_cr.fe");
        let expected: Vec<_> = source
            .match_indices('\r')
            .map(|(offset, _)| offset)
            .collect();
        assert_eq!(expected.len(), 2);
        for recovery in [RecoveryMode::Recover, RecoveryMode::NoRecover] {
            let (green, errors) = parse_source_file(source, recovery);
            assert_eq!(SyntaxNode::new_root(green).to_string(), source);
            let mut actual: Vec<_> = errors
                .iter()
                .map(|error| {
                    assert_eq!(
                        error.msg(),
                        "bare carriage return in a literal; write `\\r`"
                    );
                    let range = error.range();
                    assert_eq!(usize::from(range.len()), 1);
                    usize::from(range.start())
                })
                .collect();
            actual.sort_unstable();
            assert_eq!(actual, expected);
        }
    }
}
