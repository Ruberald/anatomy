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

#[derive(Debug, PartialEq, Clone)]
pub struct Token {
    pub token_type: TokenType,
    pub literal: Option<String>,
    pub position: Position,
}

impl Token {
    pub fn new(token_type: TokenType, literal: Option<String>, position: Position) -> Self {
        Token {
            token_type,
            literal,
            position,
        }
    }
}
