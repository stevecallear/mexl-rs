use crate::MexlError;
use crate::ast::{
    CallExpression, CastExpression, Expression, Identifier, IndexExpression, InfixExpression,
    MemberExpression, PrefixExpression,
};
use crate::lexer::Lexer;
use crate::token::{Token, TokenType};

/// Represents the precedence levels of different operators.
#[derive(Clone, Debug, PartialEq, PartialOrd)]
pub enum Precedence {
    Lowest,
    Or,
    And,
    Equals,
    Comparison,
    Sum,
    Product,
    Prefix,
    Cast,
    Call,
    Index,
}

/// Gets the precedence level for a given token type.
fn get_precedence(token_type: &TokenType) -> Precedence {
    match token_type {
        TokenType::Or => Precedence::Or,
        TokenType::And => Precedence::And,
        TokenType::Equal | TokenType::NotEqual => Precedence::Equals,
        TokenType::LessThan
        | TokenType::LessThanEqual
        | TokenType::GreaterThan
        | TokenType::GreaterThanEqual
        | TokenType::In
        | TokenType::StartsWith
        | TokenType::EndsWith => Precedence::Comparison,
        TokenType::Plus | TokenType::Minus => Precedence::Sum,
        TokenType::Asterisk | TokenType::Slash | TokenType::Percent => Precedence::Product,
        TokenType::LParen => Precedence::Call,
        TokenType::LBracket | TokenType::Stop => Precedence::Index,
        TokenType::As => Precedence::Cast,
        _ => Precedence::Lowest,
    }
}

/// The Parser struct that holds the lexer and current/peek tokens.
pub struct Parser<'a> {
    lexer: Lexer<'a>,
    curr_token: Token,
    peek_token: Token,
    errors: Vec<String>,
}

impl<'a> Parser<'a> {
    /// Creates a new Parser instance with the given lexer.
    pub fn new(mut lexer: Lexer<'a>) -> Self {
        let curr = lexer.next_token();
        let peek = lexer.next_token();

        Self {
            lexer,
            curr_token: curr,
            peek_token: peek,
            errors: Vec::new(),
        }
    }

    /// Parses the input and returns the resulting Expression or an error message.
    pub fn parse(&mut self) -> Result<Expression, MexlError> {
        if let Some(e) = self.parse_expression(Precedence::Lowest)
            && self.expect_peek(TokenType::Eof)
        {
            return Ok(e);
        }

        match self.errors.len() {
            0 => Err(MexlError::Parse("unknown parser error".into())),
            _ => Err(MexlError::Parse(self.errors.join("\n"))),
        }
    }

    /// Parses an expression based on the given precedence level.
    fn parse_expression(&mut self, precedence: Precedence) -> Option<Expression> {
        let mut exp = match self.curr_token.token_type {
            TokenType::Ident => self.parse_identifier(),
            TokenType::Integer => self.parse_number::<i64, _>(Expression::IntegerLiteral),
            TokenType::Float => self.parse_number::<f64, _>(Expression::FloatLiteral),
            TokenType::String => self.parse_string_literal(),
            TokenType::True | TokenType::False => self.parse_boolean(),
            TokenType::Null => Some(Expression::Null),
            TokenType::Bang | TokenType::Minus => self.parse_prefix_expression(),
            TokenType::LParen => self.parse_grouped_expression(),
            TokenType::LBracket => self.parse_array_literal(),
            _ => return None,
        };

        while !self.peek_token_is(TokenType::Eof) && precedence < self.peek_precedence() {
            exp = match self.peek_token.token_type {
                TokenType::Plus
                | TokenType::Minus
                | TokenType::Slash
                | TokenType::Asterisk
                | TokenType::Percent
                | TokenType::And
                | TokenType::Or
                | TokenType::Equal
                | TokenType::NotEqual
                | TokenType::LessThan
                | TokenType::LessThanEqual
                | TokenType::GreaterThan
                | TokenType::GreaterThanEqual
                | TokenType::In
                | TokenType::StartsWith
                | TokenType::EndsWith => self.parse_infix_expression(exp.unwrap()),
                TokenType::LParen => self.parse_call_expression(exp.unwrap()),
                TokenType::LBracket => self.parse_index_expression(exp.unwrap()),
                TokenType::Stop => self.parse_member_expression(exp.unwrap()),
                TokenType::As => self.parse_cast_expression(exp.unwrap()),
                _ => return exp,
            }
        }
        exp
    }

    /// Parses an identifier expression.
    fn parse_identifier(&mut self) -> Option<Expression> {
        Some(Expression::Identifier(Identifier {
            value: self.curr_token.literal.clone(),
        }))
    }

    /// Parses a number literal (integer or float).
    fn parse_number<T, F>(&mut self, mapper: F) -> Option<Expression>
    where
        T: std::str::FromStr,
        F: Fn(T) -> Expression,
    {
        match self.curr_token.literal.parse::<T>() {
            Ok(v) => Some(mapper(v)),
            Err(_) => {
                self.errors.push(format!(
                    "could not parse number: {}",
                    self.curr_token.literal
                ));
                None
            }
        }
    }

    /// Parses a string literal.
    fn parse_string_literal(&mut self) -> Option<Expression> {
        let literal = unescape_literal(self.curr_token.literal.as_str());
        Some(Expression::StringLiteral(literal))
    }

    /// Parses a boolean literal.
    fn parse_boolean(&self) -> Option<Expression> {
        match self.curr_token.token_type {
            TokenType::True => Some(Expression::Boolean(true)),
            TokenType::False => Some(Expression::Boolean(false)),
            _ => None,
        }
    }

    /// Parses an array literal.
    fn parse_array_literal(&mut self) -> Option<Expression> {
        let args = self.parse_expression_list(TokenType::RBracket)?;
        Some(Expression::ArrayLiteral(args))
    }

    /// Parses a list of expressions until the specified closing token type is encountered.
    fn parse_expression_list(&mut self, close_token_type: TokenType) -> Option<Vec<Expression>> {
        let mut list = Vec::new();

        if self.peek_token_is(close_token_type) {
            self.next_token();
            return Some(list);
        }

        self.next_token();
        // If the first token after '(' is a comma, that's an error: expected an expression
        if self.curr_token.token_type == TokenType::Comma {
            let msg = format!(
                "invalid expression list: got {}, expected expression",
                self.curr_token.token_type.as_str()
            );
            self.errors.push(msg);
            return None;
        }

        list.push(self.parse_expression(Precedence::Lowest)?);

        while self.peek_token_is(TokenType::Comma) {
            self.next_token(); // consume the comma
            self.next_token();
            // If we hit the closing token right after a comma, it's an error: expected an expression
            if self.curr_token.token_type == close_token_type {
                let msg = format!(
                    "invalid expression list: got {}, expected expression",
                    self.curr_token.token_type.as_str()
                );
                self.errors.push(msg);
                return None;
            }
            let exp = self.parse_expression(Precedence::Lowest)?;
            list.push(exp);
        }

        if !self.expect_peek(close_token_type) {
            return None;
        }

        Some(list)
    }

    /// Parses a prefix expression.
    fn parse_prefix_expression(&mut self) -> Option<Expression> {
        let token = self.curr_token.clone();
        let operator = token.literal.to_lowercase();

        self.next_token();

        let right = self.parse_expression(Precedence::Prefix)?;

        Some(Expression::Prefix(Box::new(PrefixExpression {
            token,
            operator,
            right: Box::new(right),
        })))
    }

    /// Parses an infix expression.
    fn parse_infix_expression(&mut self, left: Expression) -> Option<Expression> {
        self.next_token();

        let token = self.curr_token.clone();
        let operator = token.literal.to_lowercase();
        let precedence = self.curr_precedence();
        self.next_token();

        let right = self.parse_expression(precedence)?;

        Some(Expression::Infix(Box::new(InfixExpression {
            token,
            left: Box::new(left),
            operator,
            right: Box::new(right),
        })))
    }

    /// Parses a grouped expression enclosed in parentheses.
    fn parse_grouped_expression(&mut self) -> Option<Expression> {
        self.next_token();

        let exp = self.parse_expression(Precedence::Lowest)?;

        if !self.expect_peek(TokenType::RParen) {
            return None;
        }

        Some(exp)
    }

    /// Parses an index expression.
    fn parse_index_expression(&mut self, left: Expression) -> Option<Expression> {
        self.next_token(); // curr token is bracket
        self.next_token(); // curr token is first expression inside bracket

        let index = self.parse_expression(Precedence::Lowest)?;

        if !self.expect_peek(TokenType::RBracket) {
            return None;
        }

        Some(Expression::Index(Box::new(IndexExpression {
            left: Box::new(left),
            index: Box::new(index),
        })))
    }

    /// Parses a member access expression.
    fn parse_member_expression(&mut self, left: Expression) -> Option<Expression> {
        self.next_token();

        if !self.expect_peek(TokenType::Ident) {
            return None;
        }

        let member = Identifier {
            value: self.curr_token.literal.clone(),
        };

        Some(Expression::Member(Box::new(MemberExpression {
            left: Box::new(left),
            member,
        })))
    }

    /// Parses a type cast expression.
    fn parse_cast_expression(&mut self, left: Expression) -> Option<Expression> {
        self.next_token();

        if !self.expect_peek(TokenType::Ident) {
            return None;
        }

        let target_type = Identifier {
            value: self.curr_token.literal.clone(),
        };

        Some(Expression::Cast(Box::new(CastExpression {
            left: Box::new(left),
            target_type,
        })))
    }

    /// Parses a function call expression.
    fn parse_call_expression(&mut self, left: Expression) -> Option<Expression> {
        self.next_token();

        let args = self.parse_expression_list(TokenType::RParen)?;
        Some(Expression::Call(Box::new(CallExpression {
            function: Box::new(left),
            arguments: args,
        })))
    }

    /// Advances to the next token in the lexer.
    fn next_token(&mut self) {
        self.curr_token = std::mem::replace(&mut self.peek_token, self.lexer.next_token())
    }

    /// Checks if the peek token matches the given token type.
    fn peek_token_is(&self, token_type: TokenType) -> bool {
        self.peek_token.token_type == token_type
    }

    /// Expects the peek token to match the given token type and advances if it does.
    fn expect_peek(&mut self, token_type: TokenType) -> bool {
        if self.peek_token.token_type == token_type {
            self.next_token();
            true
        } else {
            self.errors.push(format!(
                "invalid expression: got {}, expected {}",
                self.peek_token.token_type.as_str(),
                token_type.as_str()
            ));
            false
        }
    }

    /// Gets the precedence of the current token.
    fn curr_precedence(&self) -> Precedence {
        get_precedence(&self.curr_token.token_type)
    }

    /// Gets the precedence of the peek token.
    fn peek_precedence(&self) -> Precedence {
        get_precedence(&self.peek_token.token_type)
    }
}

/// Unescapes a string literal by handling escape sequences.
fn unescape_literal(raw: &str) -> String {
    if raw.len() < 2 {
        return String::new();
    }

    let content = &raw[1..raw.len() - 1];

    let mut output = String::with_capacity(content.len());
    let mut chars = content.chars();

    while let Some(c) = chars.next() {
        if c == '\\' {
            match chars.next() {
                Some('n') => output.push('\n'),
                Some('r') => output.push('\r'),
                Some('t') => output.push('\t'),
                Some('"') => output.push('"'),
                Some('\\') => output.push('\\'),
                Some(other) => output.push(other),
                None => output.push('\\'),
            }
        } else {
            output.push(c);
        }
    }

    output
}

#[cfg(test)]
mod tests {
    use super::*;

    macro_rules! parser_test {
        ($($name:ident: $input:expr => $expected:expr),+ $(,)?) => {
            $(
                paste::paste! {
                    #[test]
                    fn [<test_parse_ $name>]() {
                        let mut parser = Parser::new(Lexer::new($input));
                        let node = parser.parse().unwrap();
                        assert_eq!(format!("{}", node), $expected);
                    }
                }
            )+
        };
    }

    parser_test! {
        whitespace_1: "   42   " => "42",
        whitespace_2: "\n\ttrue\n" => "true",
        whitespace_3: "  \"abc\"  " => "\"abc\"",
        arithmetic_1: "1 + 2" => "(1 + 2)",
        arithmetic_2: "x * (y + 2)" => "(x * (y + 2))",
        comparison_1: "x != y" => "(x != y)",
        comparison_2: "x != null" => "(x != null)",
        in_operator_1: "1 in x" => "(1 in x)",
        in_operator_2: "x in [1, \"a\"]" => "(x in [1, \"a\"])",
        string_operators: r#""hello" sw "h" + "e""# => r#"("hello" sw ("h" + "e"))"#,
        array_literals_1: "[]" => "[]",
        array_literals_2: "[1, 2, 3]" => "[1, 2, 3]",
        call_expressions_1: "fn()" => "fn()",
        call_expressions_2: "fn(1+2, x)" => "fn((1 + 2), x)",
        call_expressions_3: "a(b())" => "a(b())",
        index_expressions_1: "arr[0]" => "(arr[0])",
        index_expressions_2: "matrix[1][2]" => "((matrix[1])[2])",
        member_expression_1: "a.b" => "(a.b)",
        member_expression_2: "a.b.c" => "((a.b).c)",
        member_call_expression_1: "a.b()" => "(a.b)()",
        member_call_expression_2: "a().b" => "(a().b)",
        cast_expression: "x as float * y" => "((x as float) * y)",
        negative_float: "-1.5" => "(-1.5)",
        left_associativity_divide: "a / b / c" => "((a / b) / c)",
        left_associativity_multiply: "a * b * c" => "((a * b) * c)",
        left_associativity_multiply_divide: "a * b / c" => "((a * b) / c)",
        left_associativity_divide_multiply: "a / b * c" => "((a / b) * c)",
        left_associativity_modulo: "a % b % c" => "((a % b) % c)",
        left_associativity_multiply_modulo: "a * b % c" => "((a * b) % c)",
        left_associativity_modulo_divide: "a % b / c" => "((a % b) / c)",
        unary_and_comparison: "!a && b" => "((!a) && b)",
        unary_or_comparison: "!a || b" => "((!a) || b)",
        unary_double_negative: "- -5" => "(-(-5))",
        unary_not_and_comparison: "not a and b" => "((not a) and b)",
    }

    macro_rules! parser_error_test {
        ($($name:ident: $input:expr),+ $(,)?) => {
            $(
                paste::paste! {
                    #[test]
                    fn [<test_parse_ $name>]() {
                        let mut parser = Parser::new(Lexer::new($input));
                        let result = parser.parse();
                        assert!(matches!(result, Err(MexlError::Parse(_))));
                    }
                }
            )+
        };
    }

    parser_error_test! {
        empty_input: "",
        mismatched_parentheses: "(1 + 2]",
        mismatched_brackets: "[1, 2)",
        invalid_cast: "true as 1",
        invalid_member_access: "m.true",
        trailing_comma_in_call_1: "fn(1, 2,)",
        trailing_comma_in_call_2: "fn(1, )",
        leading_comma_in_call: "fn(,1)",
        missing_operator_between_literals: "true true",
    }
}
