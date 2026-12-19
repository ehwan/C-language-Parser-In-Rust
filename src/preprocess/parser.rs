use super::context::*;
use super::expression::Expr;
use super::parser_lr_expanded as preprocessor_parser;
use super::preprocessor::*;
use crate::token::vocabulary::ident_to_keyword_map;
use crate::token::Token;

pub struct PreprocessorParser {}

impl PreprocessorParser {
    pub fn new() -> Self {
        Self {}
    }

    pub fn tokenize(&self, source: &str) -> Vec<Token> {
        crate::token::tokenize::tokenize(source)
    }

    pub fn parse_lines(&self, tokens: &[Token]) -> Vec<Line> {
        let mut parser_context =
            preprocessor_parser::PreprocessingFileContext::with_default_userdata();
        for token in tokens.iter().cloned() {
            parser_context
                .feed(token)
                .expect("Failed to parse preprocessor tokens");
        }

        parser_context
            .accept()
            .expect("Failed to parse preprocessor tokens")
            .0
    }

    pub fn parse_expression(&self, tokens: &[Token]) -> Expr {
        let mut parser_context =
            preprocessor_parser::PreprocessingExpressionContext::with_default_userdata();
        for token in tokens
            .iter()
            .filter(|token| token != &&Token::Whitespace)
            .cloned()
        {
            parser_context
                .feed(token)
                .expect("Failed to parse preprocessing expression");
        }

        parser_context
            .accept()
            .expect("Failed to parse preprocessing expression")
            .0
    }

    pub fn preprocess(&self, lines: &[Line]) -> Vec<Vec<Token>> {
        let mut context = PreprocessorContext::new();
        let mut preprocessing_token_stream = Vec::new();

        for line in lines.iter() {
            let line_tokens = line.emit(&mut context, self);
            if line_tokens.is_empty() == false {
                preprocessing_token_stream.push(line_tokens);
            }
        }

        if context.conditional_inclusion_stack.is_empty() == false {
            panic!("#if block is not closed");
        }

        let keyword_environment = ident_to_keyword_map();
        for line in preprocessing_token_stream.iter_mut() {
            for token in line.iter_mut() {
                if let Token::Identifier(name) = token {
                    if let Some(keyword_token) = keyword_environment.get(name) {
                        *token = keyword_token.clone();
                    }
                }
            }
        }

        preprocessing_token_stream
    }

    pub fn replace(
        &self,
        source_tokens: &[Token],
        ctx: &PreprocessorContext,
    ) -> (bool, Vec<Token>) {
        let mut target_tokens = Vec::new();
        let mut source_index = 0;
        let mut substitution_occurred = false;

        while let Some(token) = source_tokens.get(source_index).cloned() {
            match token {
                Token::Identifier(name) => {
                    let macro_definition = ctx.macro_environment.get(&name);
                    match macro_definition {
                        Some(MacroDefinition::ObjectLike { replacement_list }) => {
                            target_tokens.extend(replacement_list.iter().cloned());
                            source_index += 1;
                            substitution_occurred = true;
                        }
                        Some(MacroDefinition::FunctionLike {
                            arity,
                            replacement_list,
                        }) => {
                            let invocation_suffix = &source_tokens[source_index + 1..];
                            let (mut arguments, residual_tokens) =
                                self.parse_macro_invocation_tail(invocation_suffix);

                            if *arity == 1 && arguments.is_empty() {
                                arguments.push(Vec::new());
                            }

                            if arguments.len() != *arity {
                                panic!("Invalid number of arguments for macro {}", name);
                            }

                            for replacement_token in replacement_list.iter() {
                                if let Token::PreprocessorPlaceholder(argument_index) =
                                    replacement_token
                                {
                                    target_tokens
                                        .extend(arguments[*argument_index].iter().cloned());
                                } else {
                                    target_tokens.push(replacement_token.clone());
                                }
                            }

                            let consumed_suffix_len =
                                invocation_suffix.len() - residual_tokens.len();
                            source_index += 1 + consumed_suffix_len;
                            substitution_occurred = true;
                        }
                        None => {
                            target_tokens.push(Token::Identifier(name));
                            source_index += 1;
                        }
                    }
                }
                _ => {
                    target_tokens.push(token);
                    source_index += 1;
                }
            }
        }

        (substitution_occurred, target_tokens)
    }

    pub fn replace_recursive(
        &self,
        source_tokens: &[Token],
        ctx: &PreprocessorContext,
    ) -> Vec<Token> {
        let mut current_tokens = source_tokens.to_vec();
        loop {
            let (substitution_occurred, next_tokens) = self.replace(&current_tokens, ctx);
            if substitution_occurred == false {
                break next_tokens;
            }
            current_tokens = next_tokens;
        }
    }

    fn parse_macro_invocation_tail(&self, tokens: &[Token]) -> (Vec<Vec<Token>>, Vec<Token>) {
        let mut parser_context =
            preprocessor_parser::MacroInvocationTailContext::with_default_userdata();
        for token in tokens.iter().cloned() {
            parser_context
                .feed(token)
                .expect("Failed to parse function-like macro invocation");
        }

        parser_context
            .accept()
            .expect("Failed to parse function-like macro invocation")
            .0
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn separates_only_top_level_macro_arguments_and_keeps_the_tail() {
        use Token::*;
        let parser = PreprocessorParser::new();
        let (args, tail) = parser.parse_macro_invocation_tail(&[
            LeftParen,
            Comma,
            LeftParen,
            ConstantInteger(1),
            Comma,
            ConstantInteger(2),
            RightParen,
            Comma,
            RightParen,
            Plus,
            ConstantInteger(3),
        ]);
        assert_eq!(args.len(), 3);
        assert!(args[0].is_empty() && args[2].is_empty());
        assert!(matches!(
            args[1].as_slice(),
            [
                LeftParen,
                ConstantInteger(1),
                Comma,
                ConstantInteger(2),
                RightParen
            ]
        ));
        assert!(matches!(tail.as_slice(), [Plus, ConstantInteger(3)]));
        let (args, tail) = parser.parse_macro_invocation_tail(&[LeftParen, RightParen]);
        assert!(args.is_empty() && tail.is_empty());
    }

    #[test]
    fn distinguishes_empty_parameters_from_a_parenthesized_replacement() {
        let parser = PreprocessorParser::new();
        let tokens = parser.tokenize(
            "#define ZERO( ) 0\n#define ONE (1)\n#define SUM( x , y ) x + y\n\
             #if 1 + 2 * 3 == 7\nSUM(ZERO(), ONE)\n#endif\n",
        );
        let lines = parser.preprocess(&parser.parse_lines(&tokens));
        assert!(
            matches!(lines.as_slice(), [line] if matches!(line.as_slice(),
            [Token::ConstantInteger(0), Token::Plus, Token::LeftParen,
             Token::ConstantInteger(1), Token::RightParen]))
        );
    }
}
