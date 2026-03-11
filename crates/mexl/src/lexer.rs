use crate::token::*;

macro_rules! new_token {
    ($kind:expr, $($byte:expr),+) => {
        Token {
            token_type: $kind,
            literal: String::from_utf8(vec![$($byte),+]).expect("Invalid UTF-8 bytes"),
        }
    };
}

/// Returns the TokenType for a given keyword string, if it is a keyword.
fn keyword_token_type(input: &str) -> Option<TokenType> {
    match input.to_lowercase().as_str() {
        "true" => Some(TokenType::True),
        "false" => Some(TokenType::False),
        "null" => Some(TokenType::Null),
        "and" => Some(TokenType::And),
        "or" => Some(TokenType::Or),
        "not" => Some(TokenType::Bang),
        "eq" => Some(TokenType::Equal),
        "ne" => Some(TokenType::NotEqual),
        "lt" => Some(TokenType::LessThan),
        "le" => Some(TokenType::LessThanEqual),
        "gt" => Some(TokenType::GreaterThan),
        "ge" => Some(TokenType::GreaterThanEqual),
        "in" => Some(TokenType::In),
        "sw" => Some(TokenType::StartsWith),
        "ew" => Some(TokenType::EndsWith),
        "as" => Some(TokenType::As),
        _ => None,
    }
}

/// Lexer for tokenizing input strings.
pub struct Lexer<'a> {
    input: &'a [u8],
    pos: usize,
    read_pos: usize,
    ch: u8,
}

impl<'a> Lexer<'a> {
    /// Creates a new Lexer for the given input string.
    pub fn new(input: &'a str) -> Self {
        let mut l = Self {
            input: input.as_bytes(),
            pos: 0,
            read_pos: 0,
            ch: 0,
        };

        l.read_char();
        l
    }

    /// Returns the next token from the input.
    pub fn next_token(&mut self) -> Token {
        self.skip_whitespace();
        let mut skip_read = false;

        let token = match self.ch {
            0 => Token::new(TokenType::Eof, String::new()),
            b'+' => new_token!(TokenType::Plus, self.ch),
            b'-' => new_token!(TokenType::Minus, self.ch),
            b'*' => new_token!(TokenType::Asterisk, self.ch),
            b'/' => new_token!(TokenType::Slash, self.ch),
            b',' => new_token!(TokenType::Comma, self.ch),
            b'(' => new_token!(TokenType::LParen, self.ch),
            b')' => new_token!(TokenType::RParen, self.ch),
            b'[' => new_token!(TokenType::LBracket, self.ch),
            b']' => new_token!(TokenType::RBracket, self.ch),
            b'%' => new_token!(TokenType::Percent, self.ch),
            b'=' => self.expect_next_char(b'=', TokenType::Equal),
            b'!' => self.try_next_char(b'=', TokenType::NotEqual, TokenType::Bang),
            b'<' => self.try_next_char(b'=', TokenType::LessThanEqual, TokenType::LessThan),
            b'>' => self.try_next_char(b'=', TokenType::GreaterThanEqual, TokenType::GreaterThan),
            b'&' => self.expect_next_char(b'&', TokenType::And),
            b'|' => self.expect_next_char(b'|', TokenType::Or),
            b'"' => {
                skip_read = true;
                self.read_string()
            }
            b'.' => match self.peek_char() {
                c if c.is_ascii_digit() => {
                    skip_read = true;
                    self.read_number()
                }
                _ => new_token!(TokenType::Stop, self.ch),
            },
            c if c.is_ascii_digit() => {
                skip_read = true;
                self.read_number()
            }
            c if is_word_start(c) => {
                skip_read = true;
                self.read_word()
            }
            _ => new_token!(TokenType::Illegal, self.ch),
        };

        if !skip_read {
            self.read_char();
        }
        token
    }

    /// Peeks at the next character without advancing the lexer.
    fn peek_char(&mut self) -> u8 {
        if self.read_pos >= self.input.len() {
            return 0;
        }
        self.input[self.read_pos]
    }

    /// Advances the lexer to the next character.
    fn read_char(&mut self) {
        if self.read_pos >= self.input.len() {
            self.ch = 0;
        } else {
            self.ch = self.input[self.read_pos];
        }
        self.pos = self.read_pos;
        self.read_pos += 1;
    }

    /// Tries to match the next character against an expected byte. If it matches, returns a token of the match_type.
    fn try_next_char(
        &mut self,
        expected: u8,
        match_type: TokenType,
        default_type: TokenType,
    ) -> Token {
        let ch = self.ch;
        if self.peek_char() == expected {
            self.read_char();
            new_token!(match_type, ch, self.ch)
        } else {
            new_token!(default_type, ch)
        }
    }

    /// Expects the next character to match the expected byte. If it matches, returns a token of the match_type; otherwise returns an Illegal token.
    fn expect_next_char(&mut self, expected: u8, match_type: TokenType) -> Token {
        self.try_next_char(expected, match_type, TokenType::Illegal)
    }

    /// Reads a number (integer or float) from the input.
    fn read_number(&mut self) -> Token {
        let start = self.pos;
        let mut token_type = TokenType::Integer;

        loop {
            match (self.ch, token_type) {
                (b'.', TokenType::Integer) => {
                    token_type = TokenType::Float;
                    self.read_char();
                }
                (b'.', TokenType::Float) => {
                    token_type = TokenType::Illegal;
                    self.read_char();
                }
                (c, _) if c.is_ascii_digit() => {
                    self.read_char();
                }
                _ => break,
            }
        }

        Token::new(
            token_type,
            str::from_utf8(&self.input[start..self.pos])
                .unwrap()
                .to_string(),
        )
    }

    /// Reads a word (identifier or keyword) from the input.
    fn read_word(&mut self) -> Token {
        let start = self.pos;
        loop {
            match self.ch {
                c if is_word_char(c) => {
                    self.read_char();
                }
                _ => break,
            }
        }

        let literal = str::from_utf8(&self.input[start..self.pos]).expect("valid utf-8");
        let token_type = match keyword_token_type(literal) {
            Some(t) => t,
            None => TokenType::Ident,
        };

        Token::new(token_type, literal.into())
    }

    /// Reads a string literal from the input, handling escape sequences.
    fn read_string(&mut self) -> Token {
        let start = self.pos;
        self.read_char(); // consume the opening quote

        let mut found_closing_quote = false;
        loop {
            match self.ch {
                b'"' => {
                    found_closing_quote = true;
                    self.read_char();
                    break;
                }
                b'\\' => {
                    self.read_char(); // consume the backslash
                    self.read_char();
                }
                0 => break, // EOF without closing quote
                _ => self.read_char(),
            }
        }

        let literal = str::from_utf8(&self.input[start..self.pos]).expect("valid utf-8");

        if found_closing_quote {
            Token::new(TokenType::String, literal.into())
        } else {
            Token::new(TokenType::Illegal, literal.into())
        }
    }

    /// Skips whitespace characters in the input.
    fn skip_whitespace(&mut self) {
        while let b' ' | b'\t' | b'\n' | b'\r' = self.ch {
            self.read_char();
        }
    }
}

/// Check if character can start an identifier (letter or underscore).
fn is_word_start(c: u8) -> bool {
    c.is_ascii_alphabetic() || c == b'_'
}

/// Check if character can appear in an identifier (alphanumeric, underscore, or hyphen).
/// Allows identifiers like `foo-bar` for natural language style variable names.
fn is_word_char(c: u8) -> bool {
    c.is_ascii_alphanumeric() || c == b'_' || c == b'-'
}

#[cfg(test)]
mod tests {
    use super::*;

    macro_rules! next_token_test {
        ($($name:ident: $input:expr => $expected:expr),+ $(,)?) => {
            $(
                paste::paste! {
                    #[test]
                    fn [<test_next_token_ $name>]() {
                        let mut lexer = Lexer::new($input);
                        let token = lexer.next_token();
                        assert_eq!(token, $expected);
                    }
                }
            )+
        };
    }

    next_token_test! {
        illegal: "~" => new_token!(TokenType::Illegal, b'~'),
        plus: "+" => new_token!(TokenType::Plus, b'+'),
        minus: "-" => new_token!(TokenType::Minus, b'-'),
        asterisk: "*" => new_token!(TokenType::Asterisk, b'*'),
        slash: "/" => new_token!(TokenType::Slash, b'/'),
        percent: "%" => new_token!(TokenType::Percent, b'%'),
        stop: "." => new_token!(TokenType::Stop, b'.'),
        comma: "," => new_token!(TokenType::Comma, b','),
        lparen: "(" => new_token!(TokenType::LParen, b'('),
        rparen: ")" => new_token!(TokenType::RParen, b')'),
        lbracket: "[" => new_token!(TokenType::LBracket, b'['),
        rbracket: "]" => new_token!(TokenType::RBracket, b']'),
        bang: "!" => new_token!(TokenType::Bang, b'!'),
        and: "&&" => new_token!(TokenType::And, b'&', b'&'),
        or: "||" => new_token!(TokenType::Or, b'|', b'|'),
        equal: "==" => new_token!(TokenType::Equal, b'=', b'='),
        not_equal: "!=" => new_token!(TokenType::NotEqual, b'!', b'='),
        less_than: "<" => new_token!(TokenType::LessThan, b'<'),
        less_than_equal: "<=" => new_token!(TokenType::LessThanEqual, b'<', b'='),
        greater_than: ">" => new_token!(TokenType::GreaterThan, b'>'),
        greater_than_equal: ">=" => new_token!(TokenType::GreaterThanEqual, b'>', b'='),
        ident: "a" => new_token!(TokenType::Ident, b'a'),
        integer: "1" => new_token!(TokenType::Integer, b'1'),
        float: "1.2" => new_token!(TokenType::Float, b'1', b'.', b'2'),
        float_leading_dot: ".1" => new_token!(TokenType::Float, b'.', b'1'),
        float_trailing_dot: "1." => new_token!(TokenType::Float, b'1', b'.'),
        float_multiple_dots: "1.2.3" => Token::new(TokenType::Illegal, "1.2.3".to_string()),
        string: r#""a""# => Token::new(TokenType::String, r#""a""#.to_string()),
        string_empty: r#""""# => Token::new(TokenType::String, r#""""#.to_string()),
        string_with_escapes: r#""a \"b\"""# => Token::new(TokenType::String, r#""a \"b\"""#.to_string()),
        unterminated_string: r#""unterminated"# => Token::new(TokenType::Illegal, r#""unterminated"#.to_string()),
        true_kw: "true" => Token::new(TokenType::True, "true".to_string()),
        false_kw: "false" => Token::new(TokenType::False, "false".to_string()),
        null_kw: "null" => Token::new(TokenType::Null, "null".to_string()),
        and_kw: "and" => Token::new(TokenType::And, "and".to_string()),
        or_kw: "or" => Token::new(TokenType::Or, "or".to_string()),
        not_kw: "not" => Token::new(TokenType::Bang, "not".to_string()),
        equal_kw: "eq" => Token::new(TokenType::Equal, "eq".to_string()),
        not_equal_kw: "ne" => Token::new(TokenType::NotEqual, "ne".to_string()),
        less_than_kw: "lt" => Token::new(TokenType::LessThan, "lt".to_string()),
        less_than_equal_kw: "le" => Token::new(TokenType::LessThanEqual, "le".to_string()),
        greater_than_kw: "gt" => Token::new(TokenType::GreaterThan, "gt".to_string()),
        greater_than_equal_kw: "ge" => Token::new(TokenType::GreaterThanEqual, "ge".to_string()),
        in_kw: "in" => Token::new(TokenType::In, "in".to_string()),
        starts_with_kw: "sw" => Token::new(TokenType::StartsWith, "sw".to_string()),
        ends_with_kw: "ew" => Token::new(TokenType::EndsWith, "ew".to_string()),
        as_kw: "as" => Token::new(TokenType::As, "as".to_string()),
        ident_hyphen_prefix: "-a" => new_token!(TokenType::Minus, b'-'),
        ident_hyphen_suffix: "a-" => Token::new(TokenType::Ident, "a-".to_string()),
        ident_hyphen_infix: "a-b" => Token::new(TokenType::Ident, "a-b".to_string()),
        ident_hyphen_underscore: "_a-_b" => Token::new(TokenType::Ident, "_a-_b".to_string()),
    }

    #[test]
    fn test_next_token_complex() {
        let input = r#"(orders + 5 <= 10) && email ew "company.com""#.to_owned();
        let expected = vec![
            new_token!(TokenType::LParen, b'('),
            Token::new(TokenType::Ident, "orders".to_string()),
            new_token!(TokenType::Plus, b'+'),
            new_token!(TokenType::Integer, b'5'),
            new_token!(TokenType::LessThanEqual, b'<', b'='),
            new_token!(TokenType::Integer, b'1', b'0'),
            new_token!(TokenType::RParen, b')'),
            new_token!(TokenType::And, b'&', b'&'),
            Token::new(TokenType::Ident, "email".to_string()),
            Token::new(TokenType::EndsWith, "ew".to_string()),
            Token::new(TokenType::String, "\"company.com\"".to_string()),
        ];

        let mut lexer = Lexer::new(&input);
        let mut tokens = Vec::new();
        loop {
            let token = lexer.next_token();
            if token.token_type == TokenType::Eof {
                break;
            };
            tokens.push(token);
        }

        assert_eq!(tokens, *expected)
    }
}
