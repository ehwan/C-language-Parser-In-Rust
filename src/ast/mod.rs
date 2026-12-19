mod declarator;
mod expression;
mod parser_lr_expanded;
mod statement;

use parser_lr_expanded as parser_lr;

pub use parser_lr::translation_unitContext;
pub use parser_lr::ParseError as translation_unitParseError;
pub use parser_lr::Parser as translation_unitParser;

pub use declarator::DeclArrayFixed;
pub use declarator::DeclArrayUnbounded;
pub use declarator::DeclBitField;
pub use declarator::DeclConst;
pub use declarator::DeclFunction;
pub use declarator::DeclIdentifier;
pub use declarator::DeclInit;
pub use declarator::DeclPointer;
pub use declarator::DeclVolatile;
pub use declarator::Declarator;

pub use declarator::DeclarationSpecifier;
pub use declarator::EnumSpecifier;
pub use declarator::Enumerator;
pub use declarator::ParameterDeclaration;
pub use declarator::ParameterList;
pub use declarator::SpecifierQualifier;
pub use declarator::StorageClassSpecifier;
pub use declarator::StructDeclaration;
pub use declarator::StructOrUnionSpecifier;
pub use declarator::TypeQualifier;
pub use declarator::TypeSpecifier;
pub use declarator::Typename;

pub use expression::ExprArrow;
pub use expression::ExprBinary;
pub use expression::ExprBinaryOperator;
pub use expression::ExprBracket;
pub use expression::ExprCast;
pub use expression::ExprConditional;
pub use expression::ExprConstantCharacter;
pub use expression::ExprConstantDouble;
pub use expression::ExprConstantFloat;
pub use expression::ExprConstantInteger;
pub use expression::ExprConstantLong;
pub use expression::ExprConstantUnsignedInteger;
pub use expression::ExprConstantUnsignedLong;
pub use expression::ExprIdentifier;
pub use expression::ExprInitializerList;
pub use expression::ExprMember;
pub use expression::ExprParen;
pub use expression::ExprSizeOfExpr;
pub use expression::ExprSizeOfType;
pub use expression::ExprString;
pub use expression::ExprUnary;
pub use expression::ExprUnaryOperator;
pub use expression::Expression;

pub use statement::Statement;
pub use statement::StmtBreak;
pub use statement::StmtCase;
pub use statement::StmtCompound;
pub use statement::StmtContinue;
pub use statement::StmtDeclaration;
pub use statement::StmtDefault;
pub use statement::StmtDoWhile;
pub use statement::StmtExpression;
pub use statement::StmtFor;
pub use statement::StmtFunctionDefinition;
pub use statement::StmtGoto;
pub use statement::StmtIf;
pub use statement::StmtLabeled;
pub use statement::StmtNull;
pub use statement::StmtReturn;
pub use statement::StmtSwitch;
pub use statement::StmtWhile;
pub use statement::TranslationUnit;

#[cfg(test)]
mod tests {
    use super::*;
    use crate::preprocess::parser::PreprocessorParser;

    fn parse(source: &str) -> Result<TranslationUnit, translation_unitParseError> {
        let pp = PreprocessorParser::new();
        let lines = pp.parse_lines(&pp.tokenize(source));
        let mut ctx = translation_unitContext::default();
        for token in pp.preprocess(&lines).into_iter().flatten() {
            ctx.feed(token)?;
        }
        ctx.accept().map(|(unit, _)| unit)
    }

    #[test]
    fn restores_typedef_after_a_shadowing_block() {
        let unit = parse("typedef int T; int f() { { int T; T = 1; } T x; return (T)x; }").unwrap();
        let Statement::FunctionDefinition(f) = &unit.statements[1] else {
            panic!()
        };
        let Statement::Compound(body) = &*f.body else {
            panic!()
        };
        assert!(matches!(
            body.statements.as_slice(),
            [
                Statement::Compound(_),
                Statement::Declaration(_),
                Statement::Return(_)
            ]
        ));
        assert!(parse("int f() { { typedef int Hidden; } Hidden x; }").is_err());
    }

    #[test]
    fn parses_named_and_abstract_parameters_and_requires_a_fixed_parameter_before_ellipsis() {
        let unit = parse("int f(int a[][3], int (*)(int), char *, ...);").unwrap();
        let Statement::Declaration(decl) = &unit.statements[0] else {
            panic!()
        };
        let Declarator::Function(f) = &*decl.inits.as_ref().unwrap()[0].declarator else {
            panic!()
        };
        assert!(f.params.variadic);
        let params = &f.params.params;
        assert_eq!(params.len(), 3);
        assert!(matches!(
            params[0].declarator.as_deref(),
            Some(Declarator::ArrayFixed(_))
        ));
        assert!(matches!(
            params[1].declarator.as_deref(),
            Some(Declarator::Function(_))
        ));
        assert!(matches!(
            params[2].declarator.as_deref(),
            Some(Declarator::Pointer(_))
        ));
        assert!(parse("int f(...);").is_err());
        assert!(parse("int f(int,);").is_err());
    }

    #[test]
    fn assignment_is_right_associative() {
        let unit = parse("int result = a += b = c;").unwrap();
        let Statement::Declaration(decl) = &unit.statements[0] else {
            panic!()
        };
        let Some(Expression::Binary(outer)) = &decl.inits.as_ref().unwrap()[0].initializer else {
            panic!()
        };
        assert!(matches!(outer.op, ExprBinaryOperator::AddAssign));
        assert!(matches!(&*outer.rhs, Expression::Binary(inner)
            if matches!(inner.op, ExprBinaryOperator::Assign(false))));
    }
}
