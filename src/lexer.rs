#[derive(Debug, PartialEq, Clone, Eq, Hash)]
pub enum TokenType {
    ILLEGAL,
    EOF,
    TRUE,
    FALSE,

    PLUS,
    COMMA,
    BANG,
    MINUS,
    SLASH,
    MODULO,
    ASTERISK,
    LT,
    GT,
    EQ,
    NOT_EQ,

    INT,

    ASSIGN,

    SEMICOLON,
    LPAREN,
    RPAREN,
    LBRACE,
    RBRACE,

    FUNCTION,
    LET,
    IF,
    ELSE,
    WHILE,
    RETURN,
    BREAK,
    IDENT,
}

impl ToString for TokenType {
    fn to_string(&self) -> String {
        match self {
            TokenType::ILLEGAL => "ILLEGAL".to_string(),
            TokenType::EOF => "EOF".to_string(),
            TokenType::TRUE => "true".to_string(),
            TokenType::FALSE => "false".to_string(),
            TokenType::PLUS => "+".to_string(),
            TokenType::COMMA => ",".to_string(),
            TokenType::BANG => "!".to_string(),
            TokenType::MINUS => "-".to_string(),
            TokenType::SLASH => "/".to_string(),
            TokenType::MODULO => "%".to_string(),
            TokenType::ASTERISK => "*".to_string(),
            TokenType::LT => "<".to_string(),
            TokenType::GT => ">".to_string(),
            TokenType::EQ => "==".to_string(),
            TokenType::NOT_EQ => "!=".to_string(),
            TokenType::INT => "INT".to_string(),
            TokenType::ASSIGN => "=".to_string(),
            TokenType::SEMICOLON => ";".to_string(),
            TokenType::LPAREN => "(".to_string(),
            TokenType::RPAREN => ")".to_string(),
            TokenType::LBRACE => "{".to_string(),
            TokenType::RBRACE => "}".to_string(),
            TokenType::FUNCTION => "fn".to_string(),
            TokenType::LET => "let".to_string(),
            TokenType::IF => "if".to_string(),
            TokenType::ELSE => "else".to_string(),
            TokenType::WHILE => "while".to_string(),
            TokenType::RETURN => "return".to_string(),
            TokenType::BREAK => "break".to_string(),
            TokenType::IDENT => "IDENT".to_string(),
        }
    }
}

#[derive(Debug, PartialEq, Eq, Clone, Copy, Default, Hash)]
pub struct Position {
    pub line: usize,
    pub column: usize,
}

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

#[derive(Debug, PartialEq, Clone)]
pub struct Token {
    pub token_type: TokenType,
    pub literal: Option<String>,
}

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
    fn lookup_ident(ident: &str) -> Token {
        match ident {
            "let" => Token { token_type: TokenType::LET, literal: None, },
            "fn" => Token { token_type: TokenType::FUNCTION, literal: None, },
            "if" => Token { token_type: TokenType::IF, literal: None, },
            "else" => Token { token_type: TokenType::ELSE, literal: None, },
            "while" => Token { token_type: TokenType::WHILE, literal: None, },
            "return" => Token { token_type: TokenType::RETURN, literal: None, },
            "break" => Token { token_type: TokenType::BREAK, literal: None, },
            "true" => Token { token_type: TokenType::TRUE, literal: None, },
            "false" => Token { token_type: TokenType::FALSE, literal: None, },
            _ => Token { token_type: TokenType::IDENT, literal: Some(ident.to_string()), },
        }
    }

    // TODO: other number types (float, hex, etc.)
    fn read_number(&mut self) -> Token {
        let start = self.position;
        let token_line = self.line;
        let token_col = self.column;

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
                    line: token_line,
                    column: token_col,
                });
                return Token {
                    token_type: TokenType::ILLEGAL,
                    literal: Some(lit),
                };
            }
        }

        let lit = self.input[start..self.read_position].to_string();

        Token {
            token_type: TokenType::INT,
            literal: Some(lit),
        }
    }

    fn read_identifier(&mut self) -> Token {
        let start = self.position;
        while let Some(c) = self.peek_char() {
            if Self::is_ident_part(c) {
                self.read_char();
            } else {
                break;
            }
        }

        let lit = self.input[start..self.read_position].to_string();

        Self::lookup_ident(&lit)
    }

    pub fn next_token(&mut self) -> Token {
        self.skip_whitespace();

        let token_line = self.line;
        let token_col = self.column;

        #[rustfmt::skip]
        let tok = match self.ch {
            Some('=') => {
                if self.peek_char() == Some('=') {
                    self.read_char();
                    Token { token_type: TokenType::EQ, literal: None, }
                } else {
                    Token { token_type: TokenType::ASSIGN, literal: None, }
                }
            },
            Some('+') => Token { token_type: TokenType::PLUS, literal: None, },
            Some(',') => Token { token_type: TokenType::COMMA, literal: None, },
            Some(';') => Token { token_type: TokenType::SEMICOLON, literal: None, },
            Some('(') => Token { token_type: TokenType::LPAREN, literal: None, },
            Some(')') => Token { token_type: TokenType::RPAREN, literal: None, },
            Some('{') => Token { token_type: TokenType::LBRACE, literal: None, },
            Some('}') => Token { token_type: TokenType::RBRACE, literal: None, },
            Some('!') => {
                if self.peek_char() == Some('=') {
                    self.read_char();
                    Token { token_type: TokenType::NOT_EQ, literal: None, }
                } else {
                    Token { token_type: TokenType::BANG, literal: None, }
                }
            },
            Some('-') => Token { token_type: TokenType::MINUS, literal: None, },
            Some('/') => Token { token_type: TokenType::SLASH, literal: None, },
            Some('*') => Token { token_type: TokenType::ASTERISK, literal: None, },
            Some('%') => Token { token_type: TokenType::MODULO, literal: None, },
            Some('<') => Token { token_type: TokenType::LT, literal: None, },
            Some('>') => Token { token_type: TokenType::GT, literal: None, },
            Some(c) if c.is_ascii_digit() => self.read_number(),
            Some(c) if Self::is_ident_start(c) => self.read_identifier(),
            Some(c) => {
                self.errors.push(LexError {
                    message: format!("unexpected character '{}'", c),
                    line: token_line,
                    column: token_col,
                });
                Token {
                    token_type: TokenType::ILLEGAL,
                    literal: Some(c.to_string()),
                }
            }

            _ => Token {
                token_type: TokenType::EOF,
                literal: None,
            },
        };

        self.read_char();

        tok
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_next_token() {
        let input = String::from("let x = y + z;");
        let mut lexer = Lexer::new(input);

        #[rustfmt::skip]
        let expected_tokens = vec![
            Token { token_type: TokenType::LET, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            Token { token_type: TokenType::ASSIGN, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            Token { token_type: TokenType::PLUS, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("z".to_string()), },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::EOF, literal: None, },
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
            Token { token_type: TokenType::LET, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("five".to_string()), },
            Token { token_type: TokenType::ASSIGN, literal: None, },
            Token { token_type: TokenType::INT, literal: Some("5".to_string()), },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::LET, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()), },
            Token { token_type: TokenType::ASSIGN, literal: None, },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()), },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::LET, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("add".to_string()), },
            Token { token_type: TokenType::ASSIGN, literal: None, },
            Token { token_type: TokenType::FUNCTION, literal: None, },
            Token { token_type: TokenType::LPAREN, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            Token { token_type: TokenType::COMMA, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            Token { token_type: TokenType::RPAREN, literal: None, },
            Token { token_type: TokenType::LBRACE, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()), },
            Token { token_type: TokenType::PLUS, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("y".to_string()), },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::RBRACE, literal: None, },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::LET, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("result".to_string()), },
            Token { token_type: TokenType::ASSIGN, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("add".to_string()), },
            Token { token_type: TokenType::LPAREN, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("five".to_string()), },
            Token { token_type: TokenType::COMMA, literal: None, },
            Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()), },
            Token { token_type: TokenType::RPAREN, literal: None, },
            Token { token_type: TokenType::SEMICOLON, literal: None, },
            Token { token_type: TokenType::EOF, literal: None, },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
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
            Token { token_type: TokenType::LET, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("five".to_string()) },
            Token { token_type: TokenType::ASSIGN, literal: None },
            Token { token_type: TokenType::INT, literal: Some("5".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            Token { token_type: TokenType::LET, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()) },
            Token { token_type: TokenType::ASSIGN, literal: None },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            Token { token_type: TokenType::LET, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("add".to_string()) },
            Token { token_type: TokenType::ASSIGN, literal: None },
            Token { token_type: TokenType::FUNCTION, literal: None },
            Token { token_type: TokenType::LPAREN, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()) },
            Token { token_type: TokenType::COMMA, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("y".to_string()) },
            Token { token_type: TokenType::RPAREN, literal: None },
            Token { token_type: TokenType::LBRACE, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()) },
            Token { token_type: TokenType::PLUS, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("y".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },
            Token { token_type: TokenType::RBRACE, literal: None },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            Token { token_type: TokenType::LET, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("result".to_string()) },
            Token { token_type: TokenType::ASSIGN, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("add".to_string()) },
            Token { token_type: TokenType::LPAREN, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("five".to_string()) },
            Token { token_type: TokenType::COMMA, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("ten".to_string()) },
            Token { token_type: TokenType::RPAREN, literal: None },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            // NEW SECTION: "!-/*5;"
            Token { token_type: TokenType::BANG, literal: None },
            Token { token_type: TokenType::MINUS, literal: None },
            Token { token_type: TokenType::SLASH, literal: None },
            Token { token_type: TokenType::ASTERISK, literal: None },
            Token { token_type: TokenType::INT, literal: Some("5".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            // NEW SECTION: "5 < 10 > 5;"
            Token { token_type: TokenType::INT, literal: Some("5".to_string()) },
            Token { token_type: TokenType::LT, literal: None },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::GT, literal: None },
            Token { token_type: TokenType::INT, literal: Some("5".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            // NEW SECTION: "if (5 < 10) { return true; } else { return false; }"
            Token { token_type: TokenType::IF, literal: None },
            Token { token_type: TokenType::LPAREN, literal: None },
            Token { token_type: TokenType::INT, literal: Some("5".to_string()) },
            Token { token_type: TokenType::LT, literal: None },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::RPAREN, literal: None },
            Token { token_type: TokenType::LBRACE, literal: None },
            Token { token_type: TokenType::RETURN, literal: None },
            Token { token_type: TokenType::TRUE, literal: None },
            Token { token_type: TokenType::SEMICOLON, literal: None },
            Token { token_type: TokenType::RBRACE, literal: None },
            Token { token_type: TokenType::ELSE, literal: None },
            Token { token_type: TokenType::LBRACE, literal: None },
            Token { token_type: TokenType::RETURN, literal: None },
            Token { token_type: TokenType::FALSE, literal: None },
            Token { token_type: TokenType::SEMICOLON, literal: None },
            Token { token_type: TokenType::RBRACE, literal: None },

            // NEW SECTION: "while (x < 10) { x = x + 1; }"
            Token { token_type: TokenType::WHILE, literal: None },
            Token { token_type: TokenType::LPAREN, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()) },
            Token { token_type: TokenType::LT, literal: None },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::RPAREN, literal: None },
            Token { token_type: TokenType::LBRACE, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()) },
            Token { token_type: TokenType::ASSIGN, literal: None },
            Token { token_type: TokenType::IDENT, literal: Some("x".to_string()) },
            Token { token_type: TokenType::PLUS, literal: None },
            Token { token_type: TokenType::INT, literal: Some("1".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },
            Token { token_type: TokenType::RBRACE, literal: None },

            // NEW SECTION: "10 == 10;"
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::EQ, literal: None },
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            // NEW SECTION: "10 != 9;"
            Token { token_type: TokenType::INT, literal: Some("10".to_string()) },
            Token { token_type: TokenType::NOT_EQ, literal: None },
            Token { token_type: TokenType::INT, literal: Some("9".to_string()) },
            Token { token_type: TokenType::SEMICOLON, literal: None },

            Token { token_type: TokenType::EOF, literal: None },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
        }
    }

    #[test]
    fn test_break_token() {
        let input = String::from("while (true) { break; }");
        let mut lexer = Lexer::new(input);

        let expected_tokens = vec![
            Token {
                token_type: TokenType::WHILE,
                literal: None,
            },
            Token {
                token_type: TokenType::LPAREN,
                literal: None,
            },
            Token {
                token_type: TokenType::TRUE,
                literal: None,
            },
            Token {
                token_type: TokenType::RPAREN,
                literal: None,
            },
            Token {
                token_type: TokenType::LBRACE,
                literal: None,
            },
            Token {
                token_type: TokenType::BREAK,
                literal: None,
            },
            Token {
                token_type: TokenType::SEMICOLON,
                literal: None,
            },
            Token {
                token_type: TokenType::RBRACE,
                literal: None,
            },
            Token {
                token_type: TokenType::EOF,
                literal: None,
            },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
        }
    }

    #[test]
    fn test_illegal_characters() {
        let input = String::from("@ # $ ~");
        let mut lexer = Lexer::new(input);

        let expected_tokens = vec![
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("@".to_string()),
            },
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("#".to_string()),
            },
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("$".to_string()),
            },
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("~".to_string()),
            },
            Token {
                token_type: TokenType::EOF,
                literal: None,
            },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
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

        let expected_tokens = vec![
            Token {
                token_type: TokenType::LET,
                literal: None,
            },
            Token {
                token_type: TokenType::IDENT,
                literal: Some("café".to_string()),
            },
            Token {
                token_type: TokenType::ASSIGN,
                literal: None,
            },
            Token {
                token_type: TokenType::INT,
                literal: Some("10".to_string()),
            },
            Token {
                token_type: TokenType::SEMICOLON,
                literal: None,
            },
            Token {
                token_type: TokenType::LET,
                literal: None,
            },
            Token {
                token_type: TokenType::IDENT,
                literal: Some("变量".to_string()),
            },
            Token {
                token_type: TokenType::ASSIGN,
                literal: None,
            },
            Token {
                token_type: TokenType::INT,
                literal: Some("20".to_string()),
            },
            Token {
                token_type: TokenType::SEMICOLON,
                literal: None,
            },
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("🦀".to_string()),
            },
            Token {
                token_type: TokenType::SEMICOLON,
                literal: None,
            },
            Token {
                token_type: TokenType::EOF,
                literal: None,
            },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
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

        let expected_tokens = vec![
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("123abc".to_string()),
            },
            Token {
                token_type: TokenType::ILLEGAL,
                literal: Some("456_def".to_string()),
            },
            Token {
                token_type: TokenType::INT,
                literal: Some("789".to_string()),
            },
            Token {
                token_type: TokenType::SEMICOLON,
                literal: None,
            },
            Token {
                token_type: TokenType::EOF,
                literal: None,
            },
        ];

        for expected in expected_tokens {
            let tok = lexer.next_token();
            assert_eq!(tok, expected);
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
