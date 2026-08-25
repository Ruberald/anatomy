use crate::token::{Position, Token, TokenType};

#[derive(Debug, PartialEq, Eq, Clone)]
pub struct LexError {
    pub message: String,
    pub line: usize,
    pub column: usize,
}

impl std::fmt::Display for LexError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(
            f,
            "Lexer error at line {}, column {}: {}",
            self.line, self.column, self.message
        )
    }
}

impl std::error::Error for LexError {}

pub struct Lexer {
    input: String,
    position: usize,
    read_position: usize,
    ch: Option<char>,
    line: usize,
    column: usize,
    pub errors: Vec<LexError>,
}

impl Lexer {
    pub fn new(input: String) -> Self {
        let mut l = Lexer {
            input,
            position: 0,
            read_position: 0,
            ch: None,
            line: 1,
            column: 0,
            errors: Vec::new(),
        };
        l.read_char();
        l
    }

    pub fn source(&self) -> &str {
        &self.input
    }

    pub fn errors(&self) -> &[LexError] {
        &self.errors
    }

    pub fn has_errors(&self) -> bool {
        !self.errors.is_empty()
    }

    #[allow(dead_code)]
    pub fn current_position(&self) -> Position {
        Position {
            line: self.line,
            column: self.column,
        }
    }

    fn peek_char(&self) -> Option<char> {
        if self.read_position >= self.input.len() {
            None
        } else {
            self.input[self.read_position..].chars().next()
        }
    }

    fn read_char(&mut self) {
        if let Some(c) = self.ch {
            if c == '\n' {
                self.line += 1;
                self.column = 1;
            } else {
                self.column += 1;
            }
        } else {
            self.column = 1;
        }

        if self.read_position >= self.input.len() {
            self.ch = None;
            self.position = self.read_position;
        } else {
            let rest = &self.input[self.read_position..];
            let next_ch = rest.chars().next().unwrap();
            self.position = self.read_position;
            self.read_position += next_ch.len_utf8();
            self.ch = Some(next_ch);
        }
    }

    fn skip_whitespace(&mut self) {
        while let Some(c) = self.ch {
            if c.is_whitespace() {
                self.read_char();
            } else {
                break;
            }
        }
    }

    fn is_ident_start(c: char) -> bool {
        c.is_alphabetic() || c == '_'
    }

    fn is_ident_part(c: char) -> bool {
        c.is_alphanumeric() || c == '_'
    }

    #[rustfmt::skip]
    fn lookup_ident(ident: &str, position: Position) -> Token {
        match ident {
            "let" => Token::new(TokenType::LET, None, position),
            "fn" => Token::new(TokenType::FUNCTION, None, position),
            "if" => Token::new(TokenType::IF, None, position),
            "else" => Token::new(TokenType::ELSE, None, position),
            "while" => Token::new(TokenType::WHILE, None, position),
            "return" => Token::new(TokenType::RETURN, None, position),
            "break" => Token::new(TokenType::BREAK, None, position),
            "true" => Token::new(TokenType::TRUE, None, position),
            "false" => Token::new(TokenType::FALSE, None, position),
            _ => Token::new(TokenType::IDENT, Some(ident.to_string()), position),
        }
    }

    // TODO: other number types (float, hex, etc.)
    fn read_number(&mut self) -> Token {
        let start = self.position;
        let position = self.current_position();

        while let Some(c) = self.peek_char() {
            if c.is_ascii_digit() {
                self.read_char();
            } else {
                break;
            }
        }

        if let Some(c) = self.peek_char() {
            if Self::is_ident_start(c) || c.is_alphanumeric() {
                while let Some(next_c) = self.peek_char() {
                    if Self::is_ident_part(next_c) {
                        self.read_char();
                    } else {
                        break;
                    }
                }
                let lit = self.input[start..self.read_position].to_string();
                self.errors.push(LexError {
                    message: format!("invalid number literal '{}'", lit),
                    line: position.line,
                    column: position.column,
                });
                return Token::new(TokenType::ILLEGAL, Some(lit), position);
            }
        }

        let lit = self.input[start..self.read_position].to_string();

        Token::new(TokenType::INT, Some(lit), position)
    }

    fn read_identifier(&mut self) -> Token {
        let start = self.position;
        let position = self.current_position();
        while let Some(c) = self.peek_char() {
            if Self::is_ident_part(c) {
                self.read_char();
            } else {
                break;
            }
        }

        let lit = self.input[start..self.read_position].to_string();

        Self::lookup_ident(&lit, position)
    }

    pub fn next_token(&mut self) -> Token {
        self.skip_whitespace();

        let position = self.current_position();

        #[rustfmt::skip]
        let tok = match self.ch {
            Some('=') => {
                if self.peek_char() == Some('=') {
                    self.read_char();
                    Token::new(TokenType::EQ, None, position)
                } else {
                    Token::new(TokenType::ASSIGN, None, position)
                }
            },
            // Some('+') => Token { token_type: TokenType::PLUS, literal: None, },
            // Some(',') => Token { token_type: TokenType::COMMA, literal: None, },
            // Some(';') => Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Some('(') => Token { token_type: TokenType::LPAREN, literal: None, },
            // Some(')') => Token { token_type: TokenType::RPAREN, literal: None, },
            // Some('{') => Token { token_type: TokenType::LBRACE, literal: None, },
            // Some('}') => Token { token_type: TokenType::RBRACE, literal: None, },
            Some('+') => Token::new(TokenType::PLUS, None, position),
            Some(',') => Token::new(TokenType::COMMA, None, position),
            Some(';') => Token::new(TokenType::SEMICOLON, None, position),
            Some('(') => Token::new(TokenType::LPAREN, None, position),
            Some(')') => Token::new(TokenType::RPAREN, None, position),
            Some('{') => Token::new(TokenType::LBRACE, None, position),
            Some('}') => Token::new(TokenType::RBRACE, None, position),
            Some('!') => {
                if self.peek_char() == Some('=') {
                    self.read_char();
                    Token::new(TokenType::NOT_EQ, None, position)
                } else {
                    Token::new(TokenType::BANG, None, position)
                }
            },
            //Some('-') => Token { token_type: TokenType::MINUS, literal: None, },
            //Some('/') => Token { token_type: TokenType::SLASH, literal: None, },
            //Some('*') => Token { token_type: TokenType::ASTERISK, literal: None, },
            //Some('%') => Token { token_type: TokenType::MODULO, literal: None, },
            //Some('<') => Token { token_type: TokenType::LT, literal: None, },
            //Some('>') => Token { token_type: TokenType::GT, literal: None, },
            Some('-') => Token::new(TokenType::MINUS, None, position),
            Some('/') => Token::new(TokenType::SLASH, None, position),
            Some('*') => Token::new(TokenType::ASTERISK, None, position),
            Some('%') => Token::new(TokenType::MODULO, None, position),
            Some('<') => Token::new(TokenType::LT, None, position),
            Some('>') => Token::new(TokenType::GT, None, position),
            Some(c) if c.is_ascii_digit() => self.read_number(),
            Some(c) if Self::is_ident_start(c) => self.read_identifier(),
            Some(c) => {
                self.errors.push(LexError {
                    message: format!("unexpected character '{}'", c),
                    line: position.line,
                    column: position.column,
                });
                Token::new(TokenType::ILLEGAL, Some(c.to_string()), position)
            }

            _ => Token::new(TokenType::EOF, None, position),
        };

        self.read_char();

        tok
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    // assert eq helper for Token without position
    fn assert_token_eq(tok: &Token, expected: &Token) {
        assert_eq!(tok.token_type, expected.token_type);
        assert_eq!(tok.literal, expected.literal);
    }

    #[test]
    fn test_next_token() {
        let input = String::from("let x = y + z;");
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            // Token { token_type: TokenType::LET, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            // Token { token_type: TokenType::ASSIGN, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            // Token { token_type: TokenType::PLUS, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("z".to_string()), },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::EOF, literal: None, },
            Token::new(TokenType::LET, None, Position { line: 1, column: 1 }),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position { line: 1, column: 5 }),
            Token::new(TokenType::ASSIGN, None, Position { line: 1, column: 7 }),
            Token::new(TokenType::IDENT, Some("y".to_string()), Position { line: 1, column: 9 }),
            Token::new(TokenType::PLUS, None, Position { line: 1, column: 11 }),
            Token::new(TokenType::IDENT, Some("z".to_string()), Position { line: 1, column: 13 }),
            Token::new(TokenType::SEMICOLON, None, Position { line: 1, column: 14 }),
            Token::new(TokenType::EOF, None, Position { line: 1, column: 15 })
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
        }
    }

    #[test]
    fn test_complex_program() {
        let input = String::from(
            "
            let five = 5;
            let ten = 10;
            let add = fn(x, y) {
                x + y;
            };
            let result = add(five, ten);
            ",
        );
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            // Token { token_type: TokenType::LET, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("five".to_string()), },
            // Token { token_type: TokenType::ASSIGN, literal: None, },
            // Token { token_type: TokenType::INT, literal: Some("5".to_string()), },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::LET, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()), },
            // Token { token_type: TokenType::ASSIGN, literal: None, },
            // Token { token_type: TokenType::INT, literal: Some("10".to_string()), },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::LET, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("add".to_string()), },
            // Token { token_type: TokenType::ASSIGN, literal: None, },
            // Token { token_type: TokenType::FUNCTION, literal: None, },
            // Token { token_type: TokenType::LPAREN, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            // Token { token_type: TokenType::COMMA, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            // Token { token_type: TokenType::RPAREN, literal: None, },
            // Token { token_type: TokenType::LBRACE, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            // Token { token_type: TokenType::PLUS, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::RBRACE, literal: None, },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::LET, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("result".to_string()), },
            // Token { token_type: TokenType::ASSIGN, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("add".to_string()), },
            // Token { token_type: TokenType::LPAREN, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("five".to_string()), },
            // Token { token_type: TokenType::COMMA, literal: None, },
            // Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()), },
            // Token { token_type: TokenType::RPAREN, literal: None, },
            // Token { token_type: TokenType::SEMICOLON, literal: None, },
            // Token { token_type: TokenType::EOF, literal: None, },
            // just use default position for all tokens in this test
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("five".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("ten".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("add".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::FUNCTION, None, Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::COMMA, None, Position::default()),
            Token::new(TokenType::IDENT, Some("y".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::PLUS, None, Position::default()),
            Token::new(TokenType::IDENT, Some("y".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("result".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("add".to_string()), Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("five".to_string()), Position::default()),
            Token::new(TokenType::COMMA, None, Position::default()),
            Token::new(TokenType::IDENT, Some("ten".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }
    }

    #[test]
    fn test_complex_program_with_operators() {
        let input = String::from(
            "
            let five = 5;
            let ten = 10;
            let add = fn(x, y) {
                x + y;
            };
            let result = add(five, ten);
            !-/*5;
            5 < 10 > 5;

            if (5 < 10) {
                return true;
            } else {
                return false;
            }

            while (x < 10) {
                x = x + 1;
            }

            10 == 10;
            10 != 9;
            ",
        );

        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("five".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("ten".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("add".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::FUNCTION, None, Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::COMMA, None, Position::default()),
            Token::new(TokenType::IDENT, Some("y".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::PLUS, None, Position::default()),
            Token::new(TokenType::IDENT, Some("y".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("result".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("add".to_string()), Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("five".to_string()), Position::default()),
            Token::new(TokenType::COMMA, None, Position::default()),
            Token::new(TokenType::IDENT, Some("ten".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            // NEW SECTION: "!-/*5;"
            Token::new(TokenType::BANG, None, Position::default()),
            Token::new(TokenType::MINUS, None, Position::default()),
            Token::new(TokenType::SLASH, None, Position::default()),
            Token::new(TokenType::ASTERISK, None, Position::default()),
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            // NEW SECTION: "5 < 10 > 5;"
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::LT, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::GT, None, Position::default()),
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            // NEW SECTION: "if (5 < 10) { return true; } else { return false; }"
            Token::new(TokenType::IF, None, Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::INT, Some("5".to_string()), Position::default()),
            Token::new(TokenType::LT, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::RETURN, None, Position::default()),
            Token::new(TokenType::TRUE, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),
            Token::new(TokenType::ELSE, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::RETURN, None, Position::default()),
            Token::new(TokenType::FALSE, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),

            // NEW SECTION: "while (x < 10) { x = x + 1; }"
            Token::new(TokenType::WHILE, None, Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::LT, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::IDENT, Some("x".to_string()), Position::default()),
            Token::new(TokenType::PLUS, None, Position::default()),
            Token::new(TokenType::INT, Some("1".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),

            // NEW SECTION: "10 == 10;"
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::EQ, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            // NEW SECTION: "10 != 9;"
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::NOT_EQ, None, Position::default()),
            Token::new(TokenType::INT, Some("9".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),

            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }
    }

    #[test]
    fn test_break_token() {
        let input = String::from("while (true) { break; }");
        let mut lexer = Lexer::new(input);

        let expected_tokens = vec![
            Token::new(TokenType::WHILE, None, Position::default()),
            Token::new(TokenType::LPAREN, None, Position::default()),
            Token::new(TokenType::TRUE, None, Position::default()),
            Token::new(TokenType::RPAREN, None, Position::default()),
            Token::new(TokenType::LBRACE, None, Position::default()),
            Token::new(TokenType::BREAK, None, Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::RBRACE, None, Position::default()),
            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }
    }

    #[test]
    fn test_illegal_characters() {
        let input = String::from("@ # $ ~");
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            Token::new( TokenType::ILLEGAL, Some("@".to_string()), Position::default(),),
            Token::new( TokenType::ILLEGAL, Some("#".to_string()), Position::default(),),
            Token::new( TokenType::ILLEGAL, Some("$".to_string()), Position::default(),),
            Token::new( TokenType::ILLEGAL, Some("~".to_string()), Position::default(),),
            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }

        assert!(lexer.has_errors());
        assert_eq!(lexer.errors().len(), 4);
        assert_eq!(
            lexer.errors()[0],
            LexError {
                message: "unexpected character '@'".to_string(),
                line: 1,
                column: 1,
            }
        );
        assert_eq!(
            lexer.errors()[1],
            LexError {
                message: "unexpected character '#'".to_string(),
                line: 1,
                column: 3,
            }
        );
        assert_eq!(
            lexer.errors()[2],
            LexError {
                message: "unexpected character '$'".to_string(),
                line: 1,
                column: 5,
            }
        );
        assert_eq!(
            lexer.errors()[3],
            LexError {
                message: "unexpected character '~'".to_string(),
                line: 1,
                column: 7,
            }
        );
    }

    #[test]
    fn test_utf8_support() {
        let input = String::from("let café = 10;\nlet 变量 = 20;\n🦀;");
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("café".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("10".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::LET, None, Position::default()),
            Token::new(TokenType::IDENT, Some("变量".to_string()), Position::default()),
            Token::new(TokenType::ASSIGN, None, Position::default()),
            Token::new(TokenType::INT, Some("20".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::ILLEGAL, Some("🦀".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }

        assert_eq!(lexer.errors().len(), 1);
        assert_eq!(
            lexer.errors()[0],
            LexError {
                message: "unexpected character '🦀'".to_string(),
                line: 3,
                column: 1,
            }
        );
    }

    #[test]
    fn test_invalid_number_literal() {
        let input = String::from("123abc 456_def 789;");
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            Token::new(TokenType::ILLEGAL, Some("123abc".to_string()), Position::default()),
            Token::new(TokenType::ILLEGAL, Some("456_def".to_string()), Position::default()),
            Token::new(TokenType::INT, Some("789".to_string()), Position::default()),
            Token::new(TokenType::SEMICOLON, None, Position::default()),
            Token::new(TokenType::EOF, None, Position::default()),
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_token_eq(&tok, &expected);
        }

        assert_eq!(lexer.errors().len(), 2);
        assert_eq!(
            lexer.errors()[0],
            LexError {
                message: "invalid number literal '123abc'".to_string(),
                line: 1,
                column: 1,
            }
        );
        assert_eq!(
            lexer.errors()[1],
            LexError {
                message: "invalid number literal '456_def'".to_string(),
                line: 1,
                column: 8,
            }
        );
    }

    #[test]
    fn test_error_accumulation_and_location() {
        let input = String::from(
            "let x = 1;\n\
             @\n\
             let y = 123foo;\n\
             $",
        );
        let mut lexer = Lexer::new(input);

        while lexer.next_token().token_type != TokenType::EOF {}

        assert_eq!(lexer.errors().len(), 3);
        assert_eq!(
            lexer.errors()[0],
            LexError {
                message: "unexpected character '@'".to_string(),
                line: 2,
                column: 1,
            }
        );
        assert_eq!(
            lexer.errors()[1],
            LexError {
                message: "invalid number literal '123foo'".to_string(),
                line: 3,
                column: 9,
            }
        );
        assert_eq!(
            lexer.errors()[2],
            LexError {
                message: "unexpected character '$'".to_string(),
                line: 4,
                column: 1,
            }
        );

        let formatted = format!("{}", lexer.errors()[0]);
        assert_eq!(
            formatted,
            "Lexer error at line 2, column 1: unexpected character '@'"
        );

        let pos = lexer.current_position();
        assert_eq!(pos, Position { line: 4, column: 1 });
    }
}
