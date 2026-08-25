use std::any::Any;

use crate::token::Position;
use crate::token::Token;
use crate::token::TokenType;

pub trait Node: Any {
    fn token_type(&self) -> TokenType;
    fn as_any(&self) -> &dyn Any;
    fn string(&self) -> String;
}

pub trait Statement: Node {}

pub trait Expression: Node {}

pub struct Program {
    pub statements: Vec<Box<dyn Statement>>,
}

impl Node for Program {
    fn token_type(&self) -> TokenType {
        if !self.statements.is_empty() {
            self.statements[0].token_type()
        } else {
            TokenType::EOF
        }
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        for stmt in &self.statements {
            out.push_str(&stmt.string());
        }
        out
    }
}

pub struct Identifier {
    pub token: Token, // the token.IDENT token
    pub value: String,
}
impl Expression for Identifier {}
impl Node for Identifier {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        self.value.clone()
    }
}

pub struct LetStatement {
    pub token: Token, // the token.LET token
    pub name: Identifier,
    pub value: Box<dyn Expression>,
}

impl Statement for LetStatement {}
impl Node for LetStatement {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str(&self.token.token_type.to_string());
        out.push(' ');
        out.push_str(&self.name.string());
        out.push_str(" = ");
        out.push_str(&self.value.string());
        out.push(';');
        out
    }
}

pub struct ReturnStatement {
    pub token: Token, // the 'return' token
    pub return_value: Box<dyn Expression>,
}

impl Statement for ReturnStatement {}
impl Node for ReturnStatement {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str(&self.token.token_type.to_string());
        out.push(' ');
        out.push_str(&self.return_value.string());
        out.push(';');
        out
    }
}

pub struct BreakStatement {
    pub token: Token, // the 'break' token
}

impl Statement for BreakStatement {}
impl Node for BreakStatement {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str(&self.token.token_type.to_string());
        out.push(';');
        out
    }
}

pub struct BlockStatement {
    pub token: Token, // the { token
    pub statements: Vec<Box<dyn Statement>>,
}
impl Statement for BlockStatement {}
impl Expression for BlockStatement {}
impl Node for BlockStatement {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }
    fn as_any(&self) -> &dyn Any {
        self
    }
    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str("{ ");
        for stmt in &self.statements {
            out.push_str(&stmt.string());
        }
        out.push_str(" }");
        out
    }
}

pub struct ExpressionStatement {
    pub token: Token, // the first token of the expression
    pub expression: Box<dyn Expression>,
}

impl Statement for ExpressionStatement {}
impl Node for ExpressionStatement {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        self.expression.string()
    }
}

pub struct InfixExpression {
    pub token: Token, // The operator token, e.g. +
    pub left: Box<dyn Expression>,
    pub operator: String,
    pub right: Box<dyn Expression>,
}

impl Node for InfixExpression {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push('(');
        out.push_str(&self.left.string());
        out.push(' ');
        out.push_str(&self.operator);
        out.push(' ');
        out.push_str(&self.right.string());
        out.push(')');
        out
    }
}

impl Expression for InfixExpression {}

pub struct PrefixExpression {
    pub token: Token, // The prefix token, e.g. !
    pub operator: String,
    pub right: Box<dyn Expression>,
}

impl Node for PrefixExpression {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push('(');
        out.push_str(&self.operator);
        out.push_str(&self.right.string());
        out.push(')');
        out
    }
}
impl Expression for PrefixExpression {}

pub struct IntegerLiteral {
    pub token: Token,
    pub value: i64,
}

impl Node for IntegerLiteral {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        self.token.literal.clone().unwrap_or_default()
    }
}
impl Expression for IntegerLiteral {}

pub struct Boolean {
    pub token: Token,
    pub value: bool,
}

impl Node for Boolean {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        self.token_type().to_string()
    }
}
impl Expression for Boolean {}

pub struct IfExpression {
    pub token: Token, // The 'if' token
    pub condition: Box<dyn Expression>,
    pub consequence: BlockStatement,
    pub alternative: Option<Box<dyn Expression>>, // This can be another IfExpression or a BlockStatement
}

impl Node for IfExpression {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();

        out.push_str("if");
        out.push_str(&self.condition.string());
        out.push(' ');
        out.push_str(&self.consequence.string());

        if let Some(alt) = &self.alternative {
            out.push_str("else ");
            out.push_str(&alt.string());
        }

        out
    }
}
impl Expression for IfExpression {}

pub struct WhileExpression {
    pub token: Token, // The 'while' token
    pub condition: Box<dyn Expression>,
    pub body: BlockStatement,
}

impl Node for WhileExpression {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str("while");
        out.push_str(&self.condition.string());
        out.push(' ');
        out.push_str(&self.body.string());
        out
    }
}
impl Expression for WhileExpression {}

pub struct FunctionLiteral {
    pub token: Token, // The 'fn' token
    pub parameters: Vec<Identifier>,
    pub body: BlockStatement,
}

impl Node for FunctionLiteral {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str(&self.token.token_type.to_string());
        out.push('(');
        let params: Vec<String> = self.parameters.iter().map(|p| p.string()).collect();
        out.push_str(&params.join(", "));
        out.push(')');
        out.push_str(&self.body.string());
        out
    }
}
impl Expression for FunctionLiteral {}

pub struct CallExpression {
    pub token: Token,                  // The '(' token
    pub function: Box<dyn Expression>, // Identifier or FunctionLiteral
    pub arguments: Vec<Box<dyn Expression>>,
}

impl Node for CallExpression {
    fn token_type(&self) -> TokenType {
        self.token.token_type.clone()
    }

    fn as_any(&self) -> &dyn Any {
        self
    }

    fn string(&self) -> String {
        let mut out = String::new();
        out.push_str(&self.function.string());
        out.push('(');
        let args: Vec<String> = self.arguments.iter().map(|a| a.string()).collect();
        out.push_str(&args.join(", "));
        out.push(')');
        out
    }
}
impl Expression for CallExpression {}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn test_let_statement_string() {
        let let_stmt = LetStatement {
            token: Token::new(TokenType::LET, Some("let".to_string()), Position::default()),
            name: Identifier {
                token: Token::new(
                    TokenType::IDENT,
                    Some("myVar".to_string()),
                    Position::default(),
                ),
                value: "myVar".to_string(),
            },
            value: Box::new(Identifier {
                token: Token::new(
                    TokenType::IDENT,
                    Some("anotherVar".to_string()),
                    Position::default(),
                ),
                value: "anotherVar".to_string(),
            }),
        };
        assert_eq!(let_stmt.string(), "let myVar = anotherVar;");
    }

    #[test]
    fn test_break_statement_string() {
        let break_stmt = BreakStatement {
            token: Token::new(
                TokenType::BREAK,
                Some("break".to_string()),
                Position::default(),
            ),
        };
        assert_eq!(break_stmt.string(), "break;");
    }
}
