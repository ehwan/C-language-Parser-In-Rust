
// ================================User Codes Begin================================
#![allow(non_camel_case_types)]
use std::collections::HashMap;
use super::declarator;
use super::declarator::Declarator;
use super::expression;
use super::expression::{
    Expression, ExprBinaryOperator as BinaryOp, ExprUnaryOperator as UnaryOp,
};
use super::statement;
use super::statement::Statement;
use crate::token::Token;
#[derive(Debug, Clone)]
pub struct ParserState {
    scopes: Vec<HashMap<String, bool>>,
}
impl Default for ParserState {
    fn default() -> Self {
        Self {
            scopes: vec![HashMap::new()],
        }
    }
}
impl ParserState {
    pub fn push_scope(&mut self) {
        self.scopes.push(HashMap::new());
    }
    pub fn pop_scope(&mut self) {
        if self.scopes.len() > 1 {
            self.scopes.pop();
        }
    }
    pub fn define_typename(&mut self, name: String) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name, true);
        }
    }
    pub fn define_value(&mut self, name: String) {
        if let Some(scope) = self.scopes.last_mut() {
            scope.insert(name, false);
        }
    }
    pub fn is_typename(&self, name: &str) -> bool {
        for scope in self.scopes.iter().rev() {
            if let Some(&is_type) = scope.get(name) {
                return is_type;
            }
        }
        false
    }
}
#[derive(Debug, Clone)]
pub enum ParseSemanticError {
    NotATypeName(String),
    TypeNameAsExpression(String),
}
fn unary_expr(op: UnaryOp, src: Expression) -> Expression {
    Expression::Unary(expression::ExprUnary {
        op,
        src: Box::new(src),
    })
}
fn binary_expr(op: BinaryOp, lhs: Expression, rhs: Expression) -> Expression {
    Expression::Binary(expression::ExprBinary {
        op,
        lhs: Box::new(lhs),
        rhs: Box::new(rhs),
    })
}
fn wrap_pointer_qualifiers(
    mut type_qualifiers: Vec<declarator::TypeQualifier>,
    mut inner: Option<Declarator>,
) -> Declarator {
    while let Some(type_qual) = type_qualifiers.pop() {
        inner = Some(
            match type_qual {
                declarator::TypeQualifier::Const => {
                    Declarator::Const(declarator::DeclConst {
                        declarator: inner.map(Box::new),
                    })
                }
                declarator::TypeQualifier::Volatile => {
                    Declarator::Volatile(declarator::DeclVolatile {
                        declarator: inner.map(Box::new),
                    })
                }
            },
        );
    }
    Declarator::Pointer(declarator::DeclPointer {
        declarator: inner.map(Box::new),
    })
}
fn array_declarator(inner: Option<Declarator>, size: Option<Expression>) -> Declarator {
    let declarator = inner.map(Box::new);
    match size {
        Some(size) => {
            Declarator::ArrayFixed(declarator::DeclArrayFixed {
                declarator,
                size,
            })
        }
        None => {
            Declarator::ArrayUnbounded(declarator::DeclArrayUnbounded {
                declarator,
            })
        }
    }
}
fn declarator_name(decl: &Declarator) -> Option<String> {
    match decl {
        Declarator::Identifier(d) => Some(d.name.clone()),
        Declarator::Const(d) => d.declarator.as_deref().and_then(declarator_name),
        Declarator::Pointer(d) => d.declarator.as_deref().and_then(declarator_name),
        Declarator::Volatile(d) => d.declarator.as_deref().and_then(declarator_name),
        Declarator::ArrayFixed(d) => d.declarator.as_deref().and_then(declarator_name),
        Declarator::ArrayUnbounded(d) => {
            d.declarator.as_deref().and_then(declarator_name)
        }
        Declarator::Function(d) => d.declarator.as_deref().and_then(declarator_name),
        Declarator::BitField(d) => d.declarator.as_deref().and_then(declarator_name),
    }
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 88
# of states: 581

0: Constant -> constant_character
1: Constant -> constant_integer
2: Constant -> constant_long
3: Constant -> constant_unsigned_integer
4: Constant -> constant_unsigned_long
5: Constant -> constant_float
6: Constant -> constant_double
7: primary_expression -> ident
8: primary_expression -> Constant
9: primary_expression -> string_literal
10: primary_expression -> lparen expression rparen
11: postfix_expression -> primary_expression
12: postfix_expression -> postfix_expression lbracket expression rbracket
13: postfix_expression -> postfix_expression lparen $sep(assignment_expression, comma, *) rparen
14: postfix_expression -> postfix_expression dot ident
15: postfix_expression -> postfix_expression ptr_op ident
16: postfix_expression -> postfix_expression inc_op
17: postfix_expression -> postfix_expression dec_op
18: unary_expression -> postfix_expression
19: unary_expression -> inc_op unary_expression
20: unary_expression -> dec_op unary_expression
21: unary_expression -> ampersand cast_expression
22: unary_expression -> star cast_expression
23: unary_expression -> plus cast_expression
24: unary_expression -> minus cast_expression
25: unary_expression -> tilde cast_expression
26: unary_expression -> exclamation cast_expression
27: unary_expression -> sizeof unary_expression
28: unary_expression -> sizeof lparen type_name rparen
29: cast_expression -> unary_expression
30: cast_expression -> lparen type_name rparen cast_expression
31: binary_expression -> cast_expression
32: binary_expression -> binary_expression star binary_expression
33: binary_expression -> binary_expression slash binary_expression
34: binary_expression -> binary_expression percent binary_expression
35: binary_expression -> binary_expression plus binary_expression
36: binary_expression -> binary_expression minus binary_expression
37: binary_expression -> binary_expression left_op binary_expression
38: binary_expression -> binary_expression right_op binary_expression
39: binary_expression -> binary_expression less binary_expression
40: binary_expression -> binary_expression greater binary_expression
41: binary_expression -> binary_expression le binary_expression
42: binary_expression -> binary_expression ge binary_expression
43: binary_expression -> binary_expression eq binary_expression
44: binary_expression -> binary_expression ne binary_expression
45: binary_expression -> binary_expression ampersand binary_expression
46: binary_expression -> binary_expression caret binary_expression
47: binary_expression -> binary_expression pipe binary_expression
48: binary_expression -> binary_expression and_op binary_expression
49: binary_expression -> binary_expression or_op binary_expression
50: conditional_expression -> binary_expression
51: conditional_expression -> binary_expression question expression colon conditional_expression
52: assignment_expression -> conditional_expression
53: assignment_expression -> unary_expression assignment_operator assignment_expression
54: assignment_operator -> assign
55: assignment_operator -> mul_assign
56: assignment_operator -> div_assign
57: assignment_operator -> mod_assign
58: assignment_operator -> add_assign
59: assignment_operator -> sub_assign
60: assignment_operator -> left_assign
61: assignment_operator -> right_assign
62: assignment_operator -> and_assign
63: assignment_operator -> xor_assign
64: assignment_operator -> or_assign
65: expression -> assignment_expression
66: expression -> expression comma assignment_expression
67: initializer -> assignment_expression
68: initializer -> lbrace $sep(initializer, comma, +) comma? rbrace
69: labeled_statement -> ident colon statement
70: labeled_statement -> case conditional_expression colon statement
71: labeled_statement -> default colon statement
72: scope_enter ->
73: compound_statement -> lbrace scope_enter (statement | declaration)* rbrace
74: expression_statement -> semicolon
75: expression_statement -> expression semicolon
76: selection_statement -> if_ lparen expression rparen statement
77: selection_statement -> if_ lparen expression rparen statement else_ statement
78: selection_statement -> switch lparen expression rparen statement
79: iteration_statement -> while_ lparen expression rparen statement
80: iteration_statement -> do_ statement while_ lparen expression rparen semicolon
81: iteration_statement -> for_ lparen (declaration | expression_statement) expression_statement expression? rparen statement
82: jump_statement -> goto_ ident semicolon
83: jump_statement -> continue_ semicolon
84: jump_statement -> break_ semicolon
85: jump_statement -> return_ expression? semicolon
86: declaration -> declaration_specifier+? $sep(init_declarator, comma, +)? semicolon
87: function_head -> declaration_specifier+? declarator
88: function_head -> declarator
89: function_definition -> function_head compound_statement
90: statement -> labeled_statement
91: statement -> compound_statement
92: statement -> expression_statement
93: statement -> selection_statement
94: statement -> iteration_statement
95: statement -> jump_statement
96: translation_unit -> (function_definition | declaration)*
97: type_qualifier -> const_
98: type_qualifier -> volatile
99: declarator -> direct_declarator
100: declarator -> star type_qualifier* declarator
101: direct_declarator -> ident
102: direct_declarator -> lparen declarator rparen
103: direct_declarator -> direct_declarator lbracket conditional_expression? rbracket
104: direct_declarator -> direct_declarator parameters
105: abstract_declarator -> star type_qualifier* abstract_declarator?
106: abstract_declarator -> direct_abstract_declarator
107: direct_abstract_declarator -> lparen abstract_declarator rparen
108: direct_abstract_declarator -> direct_abstract_declarator? lbracket conditional_expression? rbracket
109: direct_abstract_declarator -> parameters
110: direct_abstract_declarator -> direct_abstract_declarator parameters
111: specifier_qualifier -> type_qualifier
112: specifier_qualifier -> type_specifier
113: type_name -> specifier_qualifier+? abstract_declarator?
114: type_specifier -> void_
115: type_specifier -> char_
116: type_specifier -> short_
117: type_specifier -> int_
118: type_specifier -> long_
119: type_specifier -> float_
120: type_specifier -> double_
121: type_specifier -> signed
122: type_specifier -> unsigned
123: type_specifier -> ident
124: type_specifier -> struct_or_union_specifier
125: type_specifier -> enum_specifier
126: storage_class_specifier -> typedef
127: storage_class_specifier -> extern_
128: storage_class_specifier -> static_
129: storage_class_specifier -> auto
130: storage_class_specifier -> register
131: declaration_specifier -> storage_class_specifier
132: declaration_specifier -> type_specifier
133: declaration_specifier -> type_qualifier
134: parameter_declaration -> declaration_specifier+? (declarator | abstract_declarator)?
135: parameters -> lparen rparen
136: parameters -> lparen $sep(parameter_declaration, comma, +) (comma, ellipsis)? rparen
137: struct_or_union -> struct_
138: struct_or_union -> union_
139: struct_declarator -> declarator
140: struct_declarator -> declarator? colon conditional_expression
141: struct_declaration -> specifier_qualifier+? $sep(struct_declarator, comma, +) semicolon
142: struct_or_union_specifier -> struct_or_union Ident? lbrace struct_declaration* rbrace
143: struct_or_union_specifier -> struct_or_union ident
144: enum_specifier -> enum_ Ident? lbrace $sep(enumerator, comma, +) comma? rbrace
145: enum_specifier -> enum_ ident
146: enumerator -> ident (assign, conditional_expression)?
147: init_declarator -> declarator (assign, initializer)?
148: $sep(assignment_expression, comma, +) -> assignment_expression
149: $sep(assignment_expression, comma, +) -> $sep(assignment_expression, comma, +) comma assignment_expression
150: $sep(assignment_expression, comma, *) -> $sep(assignment_expression, comma, +)
151: $sep(assignment_expression, comma, *) ->
152: $sep(initializer, comma, +) -> initializer
153: $sep(initializer, comma, +) -> $sep(initializer, comma, +) comma initializer
154: $sep(initializer, comma, +) -> $sep(initializer, comma, +)
155: comma? -> comma
156: comma? ->
157: (statement | declaration) -> statement
158: (statement | declaration) -> declaration
159: (statement | declaration)+ -> (statement | declaration)
160: (statement | declaration)+ -> (statement | declaration)+ (statement | declaration)
161: (statement | declaration)* -> (statement | declaration)+
162: (statement | declaration)* ->
163: (declaration | expression_statement) -> declaration
164: (declaration | expression_statement) -> expression_statement
165: expression? -> expression
166: expression? ->
167: declaration_specifier+ -> declaration_specifier
168: declaration_specifier+ -> declaration_specifier+ declaration_specifier
169: declaration_specifier+? -> declaration_specifier+
170: $sep(init_declarator, comma, +) -> init_declarator
171: $sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +) comma init_declarator
172: $sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +)
173: $sep(init_declarator, comma, +)? -> $sep(init_declarator, comma, +)
174: $sep(init_declarator, comma, +)? ->
175: (function_definition | declaration) -> function_definition
176: (function_definition | declaration) -> declaration
177: (function_definition | declaration)+ -> (function_definition | declaration)
178: (function_definition | declaration)+ -> (function_definition | declaration)+ (function_definition | declaration)
179: (function_definition | declaration)* -> (function_definition | declaration)+
180: (function_definition | declaration)* ->
181: type_qualifier+ -> type_qualifier
182: type_qualifier+ -> type_qualifier+ type_qualifier
183: type_qualifier* -> type_qualifier+
184: type_qualifier* ->
185: conditional_expression? -> conditional_expression
186: conditional_expression? ->
187: abstract_declarator? -> abstract_declarator
188: abstract_declarator? ->
189: direct_abstract_declarator? -> direct_abstract_declarator
190: direct_abstract_declarator? ->
191: specifier_qualifier+ -> specifier_qualifier
192: specifier_qualifier+ -> specifier_qualifier+ specifier_qualifier
193: specifier_qualifier+? -> specifier_qualifier+
194: (declarator | abstract_declarator) -> declarator
195: (declarator | abstract_declarator) -> abstract_declarator
196: (declarator | abstract_declarator)? -> (declarator | abstract_declarator)
197: (declarator | abstract_declarator)? ->
198: $sep(parameter_declaration, comma, +) -> parameter_declaration
199: $sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +) comma parameter_declaration
200: $sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +)
201: (comma, ellipsis) -> comma ellipsis
202: (comma, ellipsis)? -> (comma, ellipsis)
203: (comma, ellipsis)? ->
204: declarator? -> declarator
205: declarator? ->
206: $sep(struct_declarator, comma, +) -> struct_declarator
207: $sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +) comma struct_declarator
208: $sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +)
209: Ident? -> ident
210: Ident? ->
211: struct_declaration+ -> struct_declaration
212: struct_declaration+ -> struct_declaration+ struct_declaration
213: struct_declaration* -> struct_declaration+
214: struct_declaration* ->
215: $sep(enumerator, comma, +) -> enumerator
216: $sep(enumerator, comma, +) -> $sep(enumerator, comma, +) comma enumerator
217: $sep(enumerator, comma, +) -> $sep(enumerator, comma, +)
218: (assign, conditional_expression) -> assign conditional_expression
219: (assign, conditional_expression)? -> (assign, conditional_expression)
220: (assign, conditional_expression)? ->
221: (assign, initializer) -> assign initializer
222: (assign, initializer)? -> (assign, initializer)
223: (assign, initializer)? ->
224: Augmented -> VirtualStart(0) translation_unit eof

*/
// =============================Generated Codes Begin==============================
///Alias of [`translation_unitDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type translation_unitContext = translation_unitDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type translation_unitDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    translation_unitExtracter,
    u16,
    2usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::DenseFlatTables<
    TerminalClasses,
    NonTerminals,
    ::rusty_lr::parser::table::ArrayVec<u8, 2usize>,
    u16,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    Token,
    ::rusty_lr::DefaultLocation,
    ParseSemanticError,
    ParserState,
>;
/// A enum that represents terminal classes
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
)]
#[repr(usize)]
pub enum TerminalClasses {
    ident,
    lparen,
    rparen,
    string_literal,
    constant_character,
    constant_integer,
    constant_long,
    constant_unsigned_integer,
    constant_unsigned_long,
    constant_float,
    constant_double,
    lbracket,
    rbracket,
    lbrace,
    rbrace,
    comma,
    semicolon,
    ellipsis,
    question,
    colon,
    dot,
    ptr_op,
    inc_op,
    dec_op,
    sizeof,
    ampersand,
    exclamation,
    tilde,
    minus,
    plus,
    star,
    slash,
    percent,
    left_op,
    right_op,
    less,
    greater,
    caret,
    pipe,
    le,
    ge,
    eq,
    ne,
    and_op,
    or_op,
    assign,
    mul_assign,
    div_assign,
    mod_assign,
    add_assign,
    sub_assign,
    left_assign,
    right_assign,
    and_assign,
    xor_assign,
    or_assign,
    case,
    default,
    if_,
    else_,
    switch,
    while_,
    do_,
    for_,
    goto_,
    continue_,
    break_,
    return_,
    typedef,
    extern_,
    static_,
    auto,
    register,
    const_,
    volatile,
    void_,
    char_,
    short_,
    int_,
    long_,
    float_,
    double_,
    signed,
    unsigned,
    struct_,
    union_,
    enum_,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 91usize, "Terminal class index {} is out of bounds (max {})", value,
            91usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = Token;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::ident => "ident",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::string_literal => "string_literal",
            TerminalClasses::constant_character => "constant_character",
            TerminalClasses::constant_integer => "constant_integer",
            TerminalClasses::constant_long => "constant_long",
            TerminalClasses::constant_unsigned_integer => "constant_unsigned_integer",
            TerminalClasses::constant_unsigned_long => "constant_unsigned_long",
            TerminalClasses::constant_float => "constant_float",
            TerminalClasses::constant_double => "constant_double",
            TerminalClasses::lbracket => "lbracket",
            TerminalClasses::rbracket => "rbracket",
            TerminalClasses::lbrace => "lbrace",
            TerminalClasses::rbrace => "rbrace",
            TerminalClasses::comma => "comma",
            TerminalClasses::semicolon => "semicolon",
            TerminalClasses::ellipsis => "ellipsis",
            TerminalClasses::question => "question",
            TerminalClasses::colon => "colon",
            TerminalClasses::dot => "dot",
            TerminalClasses::ptr_op => "ptr_op",
            TerminalClasses::inc_op => "inc_op",
            TerminalClasses::dec_op => "dec_op",
            TerminalClasses::sizeof => "sizeof",
            TerminalClasses::ampersand => "ampersand",
            TerminalClasses::exclamation => "exclamation",
            TerminalClasses::tilde => "tilde",
            TerminalClasses::minus => "minus",
            TerminalClasses::plus => "plus",
            TerminalClasses::star => "star",
            TerminalClasses::slash => "slash",
            TerminalClasses::percent => "percent",
            TerminalClasses::left_op => "left_op",
            TerminalClasses::right_op => "right_op",
            TerminalClasses::less => "less",
            TerminalClasses::greater => "greater",
            TerminalClasses::caret => "caret",
            TerminalClasses::pipe => "pipe",
            TerminalClasses::le => "le",
            TerminalClasses::ge => "ge",
            TerminalClasses::eq => "eq",
            TerminalClasses::ne => "ne",
            TerminalClasses::and_op => "and_op",
            TerminalClasses::or_op => "or_op",
            TerminalClasses::assign => "assign",
            TerminalClasses::mul_assign => "mul_assign",
            TerminalClasses::div_assign => "div_assign",
            TerminalClasses::mod_assign => "mod_assign",
            TerminalClasses::add_assign => "add_assign",
            TerminalClasses::sub_assign => "sub_assign",
            TerminalClasses::left_assign => "left_assign",
            TerminalClasses::right_assign => "right_assign",
            TerminalClasses::and_assign => "and_assign",
            TerminalClasses::xor_assign => "xor_assign",
            TerminalClasses::or_assign => "or_assign",
            TerminalClasses::case => "case",
            TerminalClasses::default => "default",
            TerminalClasses::if_ => "if_",
            TerminalClasses::else_ => "else_",
            TerminalClasses::switch => "switch",
            TerminalClasses::while_ => "while_",
            TerminalClasses::do_ => "do_",
            TerminalClasses::for_ => "for_",
            TerminalClasses::goto_ => "goto_",
            TerminalClasses::continue_ => "continue_",
            TerminalClasses::break_ => "break_",
            TerminalClasses::return_ => "return_",
            TerminalClasses::typedef => "typedef",
            TerminalClasses::extern_ => "extern_",
            TerminalClasses::static_ => "static_",
            TerminalClasses::auto => "auto",
            TerminalClasses::register => "register",
            TerminalClasses::const_ => "const_",
            TerminalClasses::volatile => "volatile",
            TerminalClasses::void_ => "void_",
            TerminalClasses::char_ => "char_",
            TerminalClasses::short_ => "short_",
            TerminalClasses::int_ => "int_",
            TerminalClasses::long_ => "long_",
            TerminalClasses::float_ => "float_",
            TerminalClasses::double_ => "double_",
            TerminalClasses::signed => "signed",
            TerminalClasses::unsigned => "unsigned",
            TerminalClasses::struct_ => "struct_",
            TerminalClasses::union_ => "union_",
            TerminalClasses::enum_ => "enum_",
            TerminalClasses::__rustylr_other_terminals => "__rustylr_other_terminals",
            TerminalClasses::error => "error",
            TerminalClasses::eof => "eof",
            TerminalClasses::VirtualStart0 => "virtual_start",
        }
    }
    #[inline]
    fn to_usize(&self) -> usize {
        *self as usize
    }
    #[inline]
    fn from_term(terminal: &Self::Term) -> Self {
        #[allow(unreachable_patterns, unused_variables)]
        match terminal {
            Token::Identifier(ident) => TerminalClasses::ident,
            Token::LeftParen => TerminalClasses::lparen,
            Token::RightParen => TerminalClasses::rparen,
            Token::StringLiteral(string_literal) => TerminalClasses::string_literal,
            Token::ConstantCharacter(constant_character) => {
                TerminalClasses::constant_character
            }
            Token::ConstantInteger(constant_integer) => TerminalClasses::constant_integer,
            Token::ConstantLong(constant_long) => TerminalClasses::constant_long,
            Token::ConstantUnsignedInteger(constant_unsigned_integer) => {
                TerminalClasses::constant_unsigned_integer
            }
            Token::ConstantUnsignedLong(constant_unsigned_long) => {
                TerminalClasses::constant_unsigned_long
            }
            Token::ConstantFloat(constant_float) => TerminalClasses::constant_float,
            Token::ConstantDouble(constant_double) => TerminalClasses::constant_double,
            Token::LeftBracket => TerminalClasses::lbracket,
            Token::RightBracket => TerminalClasses::rbracket,
            Token::LeftBrace => TerminalClasses::lbrace,
            Token::RightBrace => TerminalClasses::rbrace,
            Token::Comma => TerminalClasses::comma,
            Token::SemiColon => TerminalClasses::semicolon,
            Token::Ellipsis => TerminalClasses::ellipsis,
            Token::Question => TerminalClasses::question,
            Token::Colon => TerminalClasses::colon,
            Token::Dot => TerminalClasses::dot,
            Token::PtrOp => TerminalClasses::ptr_op,
            Token::IncOp => TerminalClasses::inc_op,
            Token::DecOp => TerminalClasses::dec_op,
            Token::Sizeof => TerminalClasses::sizeof,
            Token::Ampersand => TerminalClasses::ampersand,
            Token::Exclamation => TerminalClasses::exclamation,
            Token::Tilde => TerminalClasses::tilde,
            Token::Minus => TerminalClasses::minus,
            Token::Plus => TerminalClasses::plus,
            Token::Star => TerminalClasses::star,
            Token::Slash => TerminalClasses::slash,
            Token::Percent => TerminalClasses::percent,
            Token::LeftOp => TerminalClasses::left_op,
            Token::RightOp => TerminalClasses::right_op,
            Token::LessThan => TerminalClasses::less,
            Token::GreaterThan => TerminalClasses::greater,
            Token::Caret => TerminalClasses::caret,
            Token::Pipe => TerminalClasses::pipe,
            Token::LeOp => TerminalClasses::le,
            Token::GeOp => TerminalClasses::ge,
            Token::EqOp => TerminalClasses::eq,
            Token::NeOp => TerminalClasses::ne,
            Token::AndOp => TerminalClasses::and_op,
            Token::OrOp => TerminalClasses::or_op,
            Token::Equal => TerminalClasses::assign,
            Token::MulAssign => TerminalClasses::mul_assign,
            Token::DivAssign => TerminalClasses::div_assign,
            Token::ModAssign => TerminalClasses::mod_assign,
            Token::AddAssign => TerminalClasses::add_assign,
            Token::SubAssign => TerminalClasses::sub_assign,
            Token::LeftAssign => TerminalClasses::left_assign,
            Token::RightAssign => TerminalClasses::right_assign,
            Token::AndAssign => TerminalClasses::and_assign,
            Token::XorAssign => TerminalClasses::xor_assign,
            Token::OrAssign => TerminalClasses::or_assign,
            Token::Case => TerminalClasses::case,
            Token::Default => TerminalClasses::default,
            Token::If => TerminalClasses::if_,
            Token::Else => TerminalClasses::else_,
            Token::Switch => TerminalClasses::switch,
            Token::While => TerminalClasses::while_,
            Token::Do => TerminalClasses::do_,
            Token::For => TerminalClasses::for_,
            Token::Goto => TerminalClasses::goto_,
            Token::Continue => TerminalClasses::continue_,
            Token::Break => TerminalClasses::break_,
            Token::Return => TerminalClasses::return_,
            Token::Typedef => TerminalClasses::typedef,
            Token::Extern => TerminalClasses::extern_,
            Token::Static => TerminalClasses::static_,
            Token::Auto => TerminalClasses::auto,
            Token::Register => TerminalClasses::register,
            Token::Const => TerminalClasses::const_,
            Token::Volatile => TerminalClasses::volatile,
            Token::Void => TerminalClasses::void_,
            Token::Char => TerminalClasses::char_,
            Token::Short => TerminalClasses::short_,
            Token::Int => TerminalClasses::int_,
            Token::Long => TerminalClasses::long_,
            Token::Float => TerminalClasses::float_,
            Token::Double => TerminalClasses::double_,
            Token::Signed => TerminalClasses::signed,
            Token::Unsigned => TerminalClasses::unsigned,
            Token::Struct => TerminalClasses::struct_,
            Token::Union => TerminalClasses::union_,
            Token::Enum => TerminalClasses::enum_,
            _ => TerminalClasses::__rustylr_other_terminals,
        }
    }
    fn from_virtual_start(branch_idx: u32) -> Self {
        match branch_idx {
            0u32 => Self::VirtualStart0,
            _ => panic!("Invalid virtual start branch index: {}", branch_idx),
        }
    }
}
impl std::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
/// An enum that represents non-terminal symbols
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    std::hash::Hash,
    std::cmp::PartialEq,
    std::cmp::Eq,
    std::cmp::PartialOrd,
    std::cmp::Ord
)]
#[repr(usize)]
pub enum NonTerminals {
    Constant,
    primary_expression,
    postfix_expression,
    unary_expression,
    cast_expression,
    binary_expression,
    conditional_expression,
    assignment_expression,
    assignment_operator,
    expression,
    initializer,
    labeled_statement,
    scope_enter,
    compound_statement,
    expression_statement,
    selection_statement,
    iteration_statement,
    jump_statement,
    declaration,
    function_head,
    function_definition,
    statement,
    translation_unit,
    type_qualifier,
    declarator,
    direct_declarator,
    abstract_declarator,
    direct_abstract_declarator,
    specifier_qualifier,
    type_name,
    type_specifier,
    storage_class_specifier,
    declaration_specifier,
    parameter_declaration,
    parameters,
    struct_or_union,
    struct_declarator,
    struct_declaration,
    struct_or_union_specifier,
    enum_specifier,
    enumerator,
    init_declarator,
    _assignment_expressionSepPlusInner43,
    _assignment_expressionSepStar44,
    _initializerSepPlusInner45,
    _initializerSepPlus46,
    _commaQuestion47,
    _Group48,
    __Group48PlusInner49,
    __Group48Star50,
    _Group51,
    _expressionQuestion52,
    _declaration_specifierPlusInner53,
    _declaration_specifierPlusLazy54,
    _init_declaratorSepPlusInner55,
    _init_declaratorSepPlus56,
    __init_declaratorSepPlus56Question57,
    _Group58,
    __Group58PlusInner59,
    __Group58Star60,
    _type_qualifierPlusInner61,
    _type_qualifierStar62,
    _conditional_expressionQuestion63,
    _abstract_declaratorQuestion64,
    _direct_abstract_declaratorQuestion65,
    _specifier_qualifierPlusInner66,
    _specifier_qualifierPlusLazy67,
    _Group68,
    __Group68Question69,
    _parameter_declarationSepPlusInner70,
    _parameter_declarationSepPlus71,
    _Group72,
    __Group72Question73,
    _declaratorQuestion74,
    _struct_declaratorSepPlusInner75,
    _struct_declaratorSepPlus76,
    _IdentQuestion77,
    _struct_declarationPlusInner78,
    _struct_declarationStar79,
    _enumeratorSepPlusInner80,
    _enumeratorSepPlus81,
    _Group82,
    __Group82Question83,
    _Group84,
    __Group84Question85,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 86usize, "Non-terminal index {} is out of bounds (max {})", value,
            86usize
        );
        unsafe { ::std::mem::transmute(value as usize) }
    }
}
impl std::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl std::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::rusty_lr::parser::nonterminal::NonTerminal for NonTerminals {
    fn as_str(&self) -> &'static str {
        match self {
            NonTerminals::Constant => "Constant",
            NonTerminals::primary_expression => "primary_expression",
            NonTerminals::postfix_expression => "postfix_expression",
            NonTerminals::unary_expression => "unary_expression",
            NonTerminals::cast_expression => "cast_expression",
            NonTerminals::binary_expression => "binary_expression",
            NonTerminals::conditional_expression => "conditional_expression",
            NonTerminals::assignment_expression => "assignment_expression",
            NonTerminals::assignment_operator => "assignment_operator",
            NonTerminals::expression => "expression",
            NonTerminals::initializer => "initializer",
            NonTerminals::labeled_statement => "labeled_statement",
            NonTerminals::scope_enter => "scope_enter",
            NonTerminals::compound_statement => "compound_statement",
            NonTerminals::expression_statement => "expression_statement",
            NonTerminals::selection_statement => "selection_statement",
            NonTerminals::iteration_statement => "iteration_statement",
            NonTerminals::jump_statement => "jump_statement",
            NonTerminals::declaration => "declaration",
            NonTerminals::function_head => "function_head",
            NonTerminals::function_definition => "function_definition",
            NonTerminals::statement => "statement",
            NonTerminals::translation_unit => "translation_unit",
            NonTerminals::type_qualifier => "type_qualifier",
            NonTerminals::declarator => "declarator",
            NonTerminals::direct_declarator => "direct_declarator",
            NonTerminals::abstract_declarator => "abstract_declarator",
            NonTerminals::direct_abstract_declarator => "direct_abstract_declarator",
            NonTerminals::specifier_qualifier => "specifier_qualifier",
            NonTerminals::type_name => "type_name",
            NonTerminals::type_specifier => "type_specifier",
            NonTerminals::storage_class_specifier => "storage_class_specifier",
            NonTerminals::declaration_specifier => "declaration_specifier",
            NonTerminals::parameter_declaration => "parameter_declaration",
            NonTerminals::parameters => "parameters",
            NonTerminals::struct_or_union => "struct_or_union",
            NonTerminals::struct_declarator => "struct_declarator",
            NonTerminals::struct_declaration => "struct_declaration",
            NonTerminals::struct_or_union_specifier => "struct_or_union_specifier",
            NonTerminals::enum_specifier => "enum_specifier",
            NonTerminals::enumerator => "enumerator",
            NonTerminals::init_declarator => "init_declarator",
            NonTerminals::_assignment_expressionSepPlusInner43 => {
                "$sep(assignment_expression, comma, +)"
            }
            NonTerminals::_assignment_expressionSepStar44 => {
                "$sep(assignment_expression, comma, *)"
            }
            NonTerminals::_initializerSepPlusInner45 => "$sep(initializer, comma, +)",
            NonTerminals::_initializerSepPlus46 => "$sep(initializer, comma, +)",
            NonTerminals::_commaQuestion47 => "comma?",
            NonTerminals::_Group48 => "(statement | declaration)",
            NonTerminals::__Group48PlusInner49 => "(statement | declaration)+",
            NonTerminals::__Group48Star50 => "(statement | declaration)*",
            NonTerminals::_Group51 => "(declaration | expression_statement)",
            NonTerminals::_expressionQuestion52 => "expression?",
            NonTerminals::_declaration_specifierPlusInner53 => "declaration_specifier+",
            NonTerminals::_declaration_specifierPlusLazy54 => "declaration_specifier+?",
            NonTerminals::_init_declaratorSepPlusInner55 => {
                "$sep(init_declarator, comma, +)"
            }
            NonTerminals::_init_declaratorSepPlus56 => "$sep(init_declarator, comma, +)",
            NonTerminals::__init_declaratorSepPlus56Question57 => {
                "$sep(init_declarator, comma, +)?"
            }
            NonTerminals::_Group58 => "(function_definition | declaration)",
            NonTerminals::__Group58PlusInner59 => "(function_definition | declaration)+",
            NonTerminals::__Group58Star60 => "(function_definition | declaration)*",
            NonTerminals::_type_qualifierPlusInner61 => "type_qualifier+",
            NonTerminals::_type_qualifierStar62 => "type_qualifier*",
            NonTerminals::_conditional_expressionQuestion63 => "conditional_expression?",
            NonTerminals::_abstract_declaratorQuestion64 => "abstract_declarator?",
            NonTerminals::_direct_abstract_declaratorQuestion65 => {
                "direct_abstract_declarator?"
            }
            NonTerminals::_specifier_qualifierPlusInner66 => "specifier_qualifier+",
            NonTerminals::_specifier_qualifierPlusLazy67 => "specifier_qualifier+?",
            NonTerminals::_Group68 => "(declarator | abstract_declarator)",
            NonTerminals::__Group68Question69 => "(declarator | abstract_declarator)?",
            NonTerminals::_parameter_declarationSepPlusInner70 => {
                "$sep(parameter_declaration, comma, +)"
            }
            NonTerminals::_parameter_declarationSepPlus71 => {
                "$sep(parameter_declaration, comma, +)"
            }
            NonTerminals::_Group72 => "(comma, ellipsis)",
            NonTerminals::__Group72Question73 => "(comma, ellipsis)?",
            NonTerminals::_declaratorQuestion74 => "declarator?",
            NonTerminals::_struct_declaratorSepPlusInner75 => {
                "$sep(struct_declarator, comma, +)"
            }
            NonTerminals::_struct_declaratorSepPlus76 => {
                "$sep(struct_declarator, comma, +)"
            }
            NonTerminals::_IdentQuestion77 => "Ident?",
            NonTerminals::_struct_declarationPlusInner78 => "struct_declaration+",
            NonTerminals::_struct_declarationStar79 => "struct_declaration*",
            NonTerminals::_enumeratorSepPlusInner80 => "$sep(enumerator, comma, +)",
            NonTerminals::_enumeratorSepPlus81 => "$sep(enumerator, comma, +)",
            NonTerminals::_Group82 => "(assign, conditional_expression)",
            NonTerminals::__Group82Question83 => "(assign, conditional_expression)?",
            NonTerminals::_Group84 => "(assign, initializer)",
            NonTerminals::__Group84Question85 => "(assign, initializer)?",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Constant => None,
            NonTerminals::primary_expression => None,
            NonTerminals::postfix_expression => None,
            NonTerminals::unary_expression => None,
            NonTerminals::cast_expression => None,
            NonTerminals::binary_expression => None,
            NonTerminals::conditional_expression => None,
            NonTerminals::assignment_expression => None,
            NonTerminals::assignment_operator => None,
            NonTerminals::expression => None,
            NonTerminals::initializer => None,
            NonTerminals::labeled_statement => None,
            NonTerminals::scope_enter => None,
            NonTerminals::compound_statement => None,
            NonTerminals::expression_statement => None,
            NonTerminals::selection_statement => None,
            NonTerminals::iteration_statement => None,
            NonTerminals::jump_statement => None,
            NonTerminals::declaration => None,
            NonTerminals::function_head => None,
            NonTerminals::function_definition => None,
            NonTerminals::statement => None,
            NonTerminals::translation_unit => None,
            NonTerminals::type_qualifier => None,
            NonTerminals::declarator => None,
            NonTerminals::direct_declarator => None,
            NonTerminals::abstract_declarator => None,
            NonTerminals::direct_abstract_declarator => None,
            NonTerminals::specifier_qualifier => None,
            NonTerminals::type_name => None,
            NonTerminals::type_specifier => None,
            NonTerminals::storage_class_specifier => None,
            NonTerminals::declaration_specifier => None,
            NonTerminals::parameter_declaration => None,
            NonTerminals::parameters => None,
            NonTerminals::struct_or_union => None,
            NonTerminals::struct_declarator => None,
            NonTerminals::struct_declaration => None,
            NonTerminals::struct_or_union_specifier => None,
            NonTerminals::enum_specifier => None,
            NonTerminals::enumerator => None,
            NonTerminals::init_declarator => None,
            NonTerminals::_assignment_expressionSepPlusInner43 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_assignment_expressionSepStar44 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_initializerSepPlusInner45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_initializerSepPlus46 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_commaQuestion47 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group48 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group48PlusInner49 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__Group48Star50 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group51 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::_expressionQuestion52 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_declaration_specifierPlusInner53 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_declaration_specifierPlusLazy54 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_init_declaratorSepPlusInner55 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_init_declaratorSepPlus56 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::__init_declaratorSepPlus56Question57 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group58 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group58PlusInner59 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__Group58Star60 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_type_qualifierPlusInner61 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_type_qualifierStar62 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_conditional_expressionQuestion63 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_abstract_declaratorQuestion64 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_direct_abstract_declaratorQuestion65 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_specifier_qualifierPlusInner66 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_specifier_qualifierPlusLazy67 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group68 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group68Question69 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_parameter_declarationSepPlusInner70 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_parameter_declarationSepPlus71 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group72 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group72Question73 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_declaratorQuestion74 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_struct_declaratorSepPlusInner75 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_struct_declaratorSepPlus76 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_IdentQuestion77 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_struct_declarationPlusInner78 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_struct_declarationStar79 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_enumeratorSepPlusInner80 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_enumeratorSepPlus81 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group82 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group82Question83 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group84 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group84Question85 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::Augmented => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Augmented)
            }
        }
    }
    fn to_usize(&self) -> usize {
        *self as usize
    }
}
/// enum for each non-terminal and terminal symbol, that actually hold data
#[rustfmt::skip]
#[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types)]
#[doc(hidden)]
#[derive(Clone)]
pub enum __RustyLRData<
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
    __RustyLRData5,
    __RustyLRData6,
    __RustyLRData7,
    __RustyLRData8,
    __RustyLRData9,
    __RustyLRData10,
    __RustyLRData11,
    __RustyLRData12,
    __RustyLRData13,
    __RustyLRData14,
    __RustyLRData15,
    __RustyLRData16,
    __RustyLRData17,
    __RustyLRData18,
    __RustyLRData19,
    __RustyLRData20,
    __RustyLRData21,
    __RustyLRData22,
    __RustyLRData23,
    __RustyLRData24,
    __RustyLRData25,
    __RustyLRData26,
    __RustyLRData27,
    __RustyLRData28,
    __RustyLRData29,
    __RustyLRData30,
    __RustyLRData31,
    __RustyLRData32,
    __RustyLRData33,
    __RustyLRData34,
    __RustyLRData35,
    __RustyLRData36,
    __RustyLRData37,
    __RustyLRData38,
> {
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    __variant5(__RustyLRData5),
    __variant6(__RustyLRData6),
    __variant7(__RustyLRData7),
    __variant8(__RustyLRData8),
    __variant9(__RustyLRData9),
    __variant10(__RustyLRData10),
    __variant11(__RustyLRData11),
    __variant12(__RustyLRData12),
    __variant13(__RustyLRData13),
    __variant14(__RustyLRData14),
    __variant15(__RustyLRData15),
    __variant16(__RustyLRData16),
    __variant17(__RustyLRData17),
    __variant18(__RustyLRData18),
    __variant19(__RustyLRData19),
    __variant20(__RustyLRData20),
    __variant21(__RustyLRData21),
    __variant22(__RustyLRData22),
    __variant23(__RustyLRData23),
    __variant24(__RustyLRData24),
    __variant25(__RustyLRData25),
    __variant26(__RustyLRData26),
    __variant27(__RustyLRData27),
    __variant28(__RustyLRData28),
    __variant29(__RustyLRData29),
    __variant30(__RustyLRData30),
    __variant31(__RustyLRData31),
    __variant32(__RustyLRData32),
    __variant33(__RustyLRData33),
    __variant34(__RustyLRData34),
    __variant35(__RustyLRData35),
    __variant36(__RustyLRData36),
    __variant37(__RustyLRData37),
    __variant38(__RustyLRData38),
    Empty,
}
pub type Data = __RustyLRData<
    Token,
    ::std::boxed::Box<Expression>,
    BinaryOp,
    ::std::boxed::Box<Statement>,
    ::std::boxed::Box<(Option<Vec<declarator::DeclarationSpecifier>>, Declarator)>,
    statement::TranslationUnit,
    declarator::TypeQualifier,
    ::std::boxed::Box<Declarator>,
    ::std::boxed::Box<declarator::SpecifierQualifier>,
    ::std::boxed::Box<declarator::Typename>,
    ::std::boxed::Box<declarator::TypeSpecifier>,
    declarator::StorageClassSpecifier,
    ::std::boxed::Box<declarator::DeclarationSpecifier>,
    declarator::ParameterDeclaration,
    declarator::ParameterList,
    bool,
    ::std::boxed::Box<declarator::StructDeclaration>,
    ::std::boxed::Box<declarator::StructOrUnionSpecifier>,
    ::std::boxed::Box<declarator::EnumSpecifier>,
    ::std::boxed::Box<declarator::Enumerator>,
    ::std::boxed::Box<declarator::DeclInit>,
    Vec<Expression>,
    Statement,
    Vec<Statement>,
    Option<Expression>,
    Vec<declarator::DeclarationSpecifier>,
    Vec<declarator::DeclInit>,
    Option<Vec<declarator::DeclInit>>,
    Vec<declarator::TypeQualifier>,
    Option<Declarator>,
    Vec<declarator::SpecifierQualifier>,
    Declarator,
    Vec<declarator::ParameterDeclaration>,
    Option<Token>,
    Vec<Declarator>,
    Option<String>,
    Vec<declarator::StructDeclaration>,
    Vec<declarator::Enumerator>,
    Expression,
>;
impl ::std::fmt::Debug for Data {
    fn fmt(&self, f: &mut ::std::fmt::Formatter<'_>) -> ::std::fmt::Result {
        match self {
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::__variant2(..) => f.write_str(stringify!(__variant2)),
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::__variant4(..) => f.write_str(stringify!(__variant4)),
            Self::__variant5(..) => f.write_str(stringify!(__variant5)),
            Self::__variant6(..) => f.write_str(stringify!(__variant6)),
            Self::__variant7(..) => f.write_str(stringify!(__variant7)),
            Self::__variant8(..) => f.write_str(stringify!(__variant8)),
            Self::__variant9(..) => f.write_str(stringify!(__variant9)),
            Self::__variant10(..) => f.write_str(stringify!(__variant10)),
            Self::__variant11(..) => f.write_str(stringify!(__variant11)),
            Self::__variant12(..) => f.write_str(stringify!(__variant12)),
            Self::__variant13(..) => f.write_str(stringify!(__variant13)),
            Self::__variant14(..) => f.write_str(stringify!(__variant14)),
            Self::__variant15(..) => f.write_str(stringify!(__variant15)),
            Self::__variant16(..) => f.write_str(stringify!(__variant16)),
            Self::__variant17(..) => f.write_str(stringify!(__variant17)),
            Self::__variant18(..) => f.write_str(stringify!(__variant18)),
            Self::__variant19(..) => f.write_str(stringify!(__variant19)),
            Self::__variant20(..) => f.write_str(stringify!(__variant20)),
            Self::__variant21(..) => f.write_str(stringify!(__variant21)),
            Self::__variant22(..) => f.write_str(stringify!(__variant22)),
            Self::__variant23(..) => f.write_str(stringify!(__variant23)),
            Self::__variant24(..) => f.write_str(stringify!(__variant24)),
            Self::__variant25(..) => f.write_str(stringify!(__variant25)),
            Self::__variant26(..) => f.write_str(stringify!(__variant26)),
            Self::__variant27(..) => f.write_str(stringify!(__variant27)),
            Self::__variant28(..) => f.write_str(stringify!(__variant28)),
            Self::__variant29(..) => f.write_str(stringify!(__variant29)),
            Self::__variant30(..) => f.write_str(stringify!(__variant30)),
            Self::__variant31(..) => f.write_str(stringify!(__variant31)),
            Self::__variant32(..) => f.write_str(stringify!(__variant32)),
            Self::__variant33(..) => f.write_str(stringify!(__variant33)),
            Self::__variant34(..) => f.write_str(stringify!(__variant34)),
            Self::__variant35(..) => f.write_str(stringify!(__variant35)),
            Self::__variant36(..) => f.write_str(stringify!(__variant36)),
            Self::__variant37(..) => f.write_str(stringify!(__variant37)),
            Self::__variant38(..) => f.write_str(stringify!(__variant38)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct translation_unitExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data>
for translation_unitExtracter {
    type StartType = statement::TranslationUnit;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant5(val) => Some(val),
            _ => None,
        }
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    unused_variables,
    non_snake_case,
    unused_mut,
    dead_code,
    unreachable_patterns
)]
impl Data {
    fn custom_reduce_action_0(
        mut ident: Token,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<String, ParseSemanticError> {
        Ok({
            let Token::Identifier(ident) = ident else { unreachable!() };
            ident
        })
    }
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> Token {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__terminals(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant1<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Expression {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> BinaryOp {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant2(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant3<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Statement {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant4<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> (Option<Vec<declarator::DeclarationSpecifier>>, Declarator) {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant5<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> statement::TranslationUnit {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant5(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant6<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::TypeQualifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant6(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant7<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Declarator {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant7(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant8<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::SpecifierQualifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant8(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant9<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::Typename {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant9(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant10<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::TypeSpecifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant10(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant11<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::StorageClassSpecifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant11(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant12<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::DeclarationSpecifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant12(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant13<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::ParameterDeclaration {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant13(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant14<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::ParameterList {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant14(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant15<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> bool {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant15(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant16<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::StructDeclaration {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant16(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant17<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::StructOrUnionSpecifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant17(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant18<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::EnumSpecifier {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant18(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant19<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::Enumerator {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant19(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant20<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> declarator::DeclInit {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant20(value) = slot else { unreachable!() };
        *value
    }
    #[inline(always)]
    fn __take__variant21<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<Expression> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant21(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant22<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Statement {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant22(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant23<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<Statement> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant23(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant24<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Option<Expression> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant24(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant25<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::DeclarationSpecifier> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant25(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant26<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::DeclInit> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant26(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant27<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Option<Vec<declarator::DeclInit>> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant27(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant28<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::TypeQualifier> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant28(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant29<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Option<Declarator> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant29(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant30<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::SpecifierQualifier> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant30(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant31<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Declarator {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant31(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant32<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::ParameterDeclaration> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant32(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant33<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Option<Token> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant33(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant34<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<Declarator> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant34(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant35<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Option<String> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant35(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant36<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::StructDeclaration> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant36(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant37<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<declarator::Enumerator> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant37(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant38<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Expression {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant38(value) = slot else { unreachable!() };
        value
    }
    ///Constant -> constant_character
    #[inline]
    fn reduce_Constant_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_character = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantCharacter(constant_character) = constant_character else {
                unreachable!()
            };
            Expression::ConstantCharacter(expression::ExprConstantCharacter {
                value: constant_character,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_integer
    #[inline]
    fn reduce_Constant_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_integer = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantInteger(constant_integer) = constant_integer else {
                unreachable!()
            };
            Expression::ConstantInteger(expression::ExprConstantInteger {
                value: constant_integer,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_long
    #[inline]
    fn reduce_Constant_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_long = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantLong(constant_long) = constant_long else {
                unreachable!()
            };
            Expression::ConstantLong(expression::ExprConstantLong {
                value: constant_long,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_unsigned_integer
    #[inline]
    fn reduce_Constant_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_unsigned_integer = Self::__take__terminals::<
            true,
        >(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantUnsignedInteger(constant_unsigned_integer) = constant_unsigned_integer
            else { unreachable!() };
            Expression::ConstantUnsignedInteger(expression::ExprConstantUnsignedInteger {
                value: constant_unsigned_integer,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_unsigned_long
    #[inline]
    fn reduce_Constant_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_unsigned_long = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantUnsignedLong(constant_unsigned_long) = constant_unsigned_long
            else { unreachable!() };
            Expression::ConstantUnsignedLong(expression::ExprConstantUnsignedLong {
                value: constant_unsigned_long,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_float
    #[inline]
    fn reduce_Constant_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_float = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantFloat(constant_float) = constant_float else {
                unreachable!()
            };
            Expression::ConstantFloat(expression::ExprConstantFloat {
                value: constant_float,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///Constant -> constant_double
    #[inline]
    fn reduce_Constant_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut constant_double = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantDouble(constant_double) = constant_double else {
                unreachable!()
            };
            Expression::ConstantDouble(expression::ExprConstantDouble {
                value: constant_double,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///primary_expression -> ident
    #[inline]
    fn reduce_primary_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut ident = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = {
            if data.is_typename(&ident) {
                return Err(ParseSemanticError::TypeNameAsExpression(ident));
            }
            Expression::Identifier(expression::ExprIdentifier {
                name: ident,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///primary_expression -> string_literal
    #[inline]
    fn reduce_primary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut string_literal = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::StringLiteral(string_literal) = string_literal else {
                unreachable!()
            };
            Expression::String(expression::ExprString {
                value: string_literal,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///primary_expression -> lparen expression rparen
    #[inline]
    fn reduce_primary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = expression;
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression lbracket expression rbracket
    #[inline]
    fn reduce_postfix_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::Bracket(expression::ExprBracket {
                src: Box::new(postfix_expression),
                index: Box::new(expression),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression lparen $sep(assignment_expression, comma, *) rparen
    #[inline]
    fn reduce_postfix_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut args = Self::__take__variant21::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::Paren(expression::ExprParen {
                src: Box::new(postfix_expression),
                args,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression dot ident
    #[inline]
    fn reduce_postfix_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut member = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = {
            Expression::Member(expression::ExprMember {
                src: Box::new(postfix_expression),
                member,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression ptr_op ident
    #[inline]
    fn reduce_postfix_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut member = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = {
            Expression::Arrow(expression::ExprArrow {
                src: Box::new(postfix_expression),
                member,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression inc_op
    #[inline]
    fn reduce_postfix_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::IncrementPost, postfix_expression) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///postfix_expression -> postfix_expression dec_op
    #[inline]
    fn reduce_postfix_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut postfix_expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::DecrementPost, postfix_expression) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> inc_op unary_expression
    #[inline]
    fn reduce_unary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::IncrementPre, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> dec_op unary_expression
    #[inline]
    fn reduce_unary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::DecrementPre, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> ampersand cast_expression
    #[inline]
    fn reduce_unary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::AddressOf, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> star cast_expression
    #[inline]
    fn reduce_unary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::Dereference, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> plus cast_expression
    #[inline]
    fn reduce_unary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::Plus, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> minus cast_expression
    #[inline]
    fn reduce_unary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::Minus, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> tilde cast_expression
    #[inline]
    fn reduce_unary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::BitwiseNot, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> exclamation cast_expression
    #[inline]
    fn reduce_unary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOp::LogicalNot, __rustylr_data_1) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> sizeof unary_expression
    #[inline]
    fn reduce_unary_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut unary_expression = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::SizeofExpr(expression::ExprSizeOfExpr {
                expr: Box::new(unary_expression),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///unary_expression -> sizeof lparen type_name rparen
    #[inline]
    fn reduce_unary_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut type_name = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Expression::SizeofType(expression::ExprSizeOfType {
                typename: type_name,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///cast_expression -> lparen type_name rparen cast_expression
    #[inline]
    fn reduce_cast_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut cast_expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut type_name = Self::__take__variant9::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::Cast(expression::ExprCast {
                src: Box::new(cast_expression),
                typename: type_name,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression star binary_expression
    #[inline]
    fn reduce_binary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Mul, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression slash binary_expression
    #[inline]
    fn reduce_binary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Div, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression percent binary_expression
    #[inline]
    fn reduce_binary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Mod, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression plus binary_expression
    #[inline]
    fn reduce_binary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Add, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression minus binary_expression
    #[inline]
    fn reduce_binary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Sub, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression left_op binary_expression
    #[inline]
    fn reduce_binary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::ShiftLeft, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression right_op binary_expression
    #[inline]
    fn reduce_binary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::ShiftRight, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression less binary_expression
    #[inline]
    fn reduce_binary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::LessThan, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression greater binary_expression
    #[inline]
    fn reduce_binary_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::GreaterThan, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression le binary_expression
    #[inline]
    fn reduce_binary_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::LessThanOrEqual, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression ge binary_expression
    #[inline]
    fn reduce_binary_expression_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::GreaterThanOrEqual, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression eq binary_expression
    #[inline]
    fn reduce_binary_expression_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Equal, __rustylr_data_0, __rustylr_data_2) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression ne binary_expression
    #[inline]
    fn reduce_binary_expression_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::NotEqual, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression ampersand binary_expression
    #[inline]
    fn reduce_binary_expression_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::BitwiseAnd, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression caret binary_expression
    #[inline]
    fn reduce_binary_expression_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::BitwiseXor, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression pipe binary_expression
    #[inline]
    fn reduce_binary_expression_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::BitwiseOr, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression and_op binary_expression
    #[inline]
    fn reduce_binary_expression_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::LogicalAnd, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///binary_expression -> binary_expression or_op binary_expression
    #[inline]
    fn reduce_binary_expression_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOp::LogicalOr, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///conditional_expression -> binary_expression question expression colon conditional_expression
    #[inline]
    fn reduce_conditional_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut else_expr = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut then_expr = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut cond = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::Conditional(expression::ExprConditional {
                cond: Box::new(cond),
                then_expr: Box::new(then_expr),
                else_expr: Box::new(else_expr),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///assignment_expression -> unary_expression assignment_operator assignment_expression
    #[inline]
    fn reduce_assignment_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut assignment_expression = Self::__take__variant1::<false>(__data_stack);
        let mut op = Self::__take__variant2::<false>(__data_stack);
        let mut unary_expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(op, unary_expression, assignment_expression) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///assignment_operator -> assign
    #[inline]
    fn reduce_assignment_operator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::Assign(false) };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> mul_assign
    #[inline]
    fn reduce_assignment_operator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::MulAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> div_assign
    #[inline]
    fn reduce_assignment_operator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::DivAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> mod_assign
    #[inline]
    fn reduce_assignment_operator_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::ModAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> add_assign
    #[inline]
    fn reduce_assignment_operator_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::AddAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> sub_assign
    #[inline]
    fn reduce_assignment_operator_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::SubAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> left_assign
    #[inline]
    fn reduce_assignment_operator_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::ShiftLeftAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> right_assign
    #[inline]
    fn reduce_assignment_operator_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::ShiftRightAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> and_assign
    #[inline]
    fn reduce_assignment_operator_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::BitwiseAndAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> xor_assign
    #[inline]
    fn reduce_assignment_operator_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::BitwiseXorAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///assignment_operator -> or_assign
    #[inline]
    fn reduce_assignment_operator_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { BinaryOp::BitwiseOrAssign };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///expression -> expression comma assignment_expression
    #[inline]
    fn reduce_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut assignment_expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { binary_expr(BinaryOp::Comma, expression, assignment_expression) };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///initializer -> lbrace $sep(initializer, comma, +) comma? rbrace
    #[inline]
    fn reduce_initializer_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut initializers = Self::__take__variant21::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Expression::InitializerList(expression::ExprInitializerList {
                initializers,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///labeled_statement -> ident colon statement
    #[inline]
    fn reduce_labeled_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut label = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = {
            Statement::Labeled(statement::StmtLabeled {
                label,
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///labeled_statement -> case conditional_expression colon statement
    #[inline]
    fn reduce_labeled_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut value = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Statement::Case(statement::StmtCase {
                value,
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///labeled_statement -> default colon statement
    #[inline]
    fn reduce_labeled_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Statement::Default(statement::StmtDefault {
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///scope_enter ->
    #[inline]
    fn reduce_scope_enter_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        {
            data.push_scope();
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///compound_statement -> lbrace scope_enter (statement | declaration)* rbrace
    #[inline]
    fn reduce_compound_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant23(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut statements = Self::__take__variant23::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            data.pop_scope();
            Statement::Compound(statement::StmtCompound {
                statements,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///expression_statement -> semicolon
    #[inline]
    fn reduce_expression_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { Statement::Null(statement::StmtNull {}) };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///expression_statement -> expression semicolon
    #[inline]
    fn reduce_expression_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Statement::Expression(statement::StmtExpression {
                expression,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///selection_statement -> if_ lparen expression rparen statement
    #[inline]
    fn reduce_selection_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Statement::If(statement::StmtIf {
                cond: expression,
                then_statement: Box::new(statement),
                else_statement: None,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///selection_statement -> if_ lparen expression rparen statement else_ statement
    #[inline]
    fn reduce_selection_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut elsestmt = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut thenstmt = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Statement::If(statement::StmtIf {
                cond: expression,
                then_statement: Box::new(thenstmt),
                else_statement: Some(Box::new(elsestmt)),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///selection_statement -> switch lparen expression rparen statement
    #[inline]
    fn reduce_selection_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Statement::Switch(statement::StmtSwitch {
                target: expression,
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///iteration_statement -> while_ lparen expression rparen statement
    #[inline]
    fn reduce_iteration_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            Statement::While(statement::StmtWhile {
                cond: expression,
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///iteration_statement -> do_ statement while_ lparen expression rparen semicolon
    #[inline]
    fn reduce_iteration_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut expression = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let mut statement = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Statement::DoWhile(statement::StmtDoWhile {
                cond: expression,
                statement: Box::new(statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///iteration_statement -> for_ lparen (declaration | expression_statement) expression_statement expression? rparen statement
    #[inline]
    fn reduce_iteration_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant22(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut next = Self::__take__variant24::<false>(__data_stack);
        let mut cond = Self::__take__variant3::<false>(__data_stack);
        let mut init = Self::__take__variant22::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            let Statement::Expression(cond) = cond else { unreachable!() };
            Statement::For(statement::StmtFor {
                init: Box::new(init),
                cond: cond.expression,
                next,
                statement: Box::new(body),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///jump_statement -> goto_ ident semicolon
    #[inline]
    fn reduce_jump_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut label = __rustylr_data_1;
        debug_assert!(__push_data);
        let __res = { Statement::Goto(statement::StmtGoto { label }) };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///jump_statement -> continue_ semicolon
    #[inline]
    fn reduce_jump_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { Statement::Continue(statement::StmtContinue {}) };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///jump_statement -> break_ semicolon
    #[inline]
    fn reduce_jump_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { Statement::Break(statement::StmtBreak {}) };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///jump_statement -> return_ expression? semicolon
    #[inline]
    fn reduce_jump_statement_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expr = Self::__take__variant24::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { Statement::Return(statement::StmtReturn { expr }) };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///declaration -> declaration_specifier+? $sep(init_declarator, comma, +)? semicolon
    #[inline]
    fn reduce_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant27(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut inits = Self::__take__variant27::<false>(__data_stack);
        let mut specs = Self::__take__variant25::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let is_typedef = specs
                .iter()
                .any(|s| {
                    matches!(
                        s,
                        declarator::DeclarationSpecifier::StorageClassSpecifier(declarator::StorageClassSpecifier::Typedef)
                    )
                });
            if let Some(inits) = &inits {
                for init in inits {
                    if let Some(name) = declarator_name(&init.declarator) {
                        if is_typedef {
                            data.define_typename(name);
                        } else {
                            data.define_value(name);
                        }
                    }
                }
            }
            Statement::Declaration(statement::StmtDeclaration {
                specs,
                inits,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///function_head -> declaration_specifier+? declarator
    #[inline]
    fn reduce_function_head_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut declarator = Self::__take__variant7::<false>(__data_stack);
        let mut specs = Self::__take__variant25::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { (Some(specs), declarator) };
        *__data_stack.last_mut().unwrap() = Self::__variant4(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///function_head -> declarator
    #[inline]
    fn reduce_function_head_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut declarator = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { (None, declarator) };
        *__data_stack.last_mut().unwrap() = Self::__variant4(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///function_definition -> function_head compound_statement
    #[inline]
    fn reduce_function_definition_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut compound_statement = Self::__take__variant3::<false>(__data_stack);
        let mut function_head = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let (specs, declarator) = function_head;
            if let Some(name) = declarator_name(&declarator) {
                data.define_value(name);
            }
            Statement::FunctionDefinition(statement::StmtFunctionDefinition {
                specs,
                decl: declarator,
                body: Box::new(compound_statement),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///translation_unit -> (function_definition | declaration)*
    #[inline]
    fn reduce_translation_unit_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant23(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut statements = Self::__take__variant23::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            statement::TranslationUnit {
                statements,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///type_qualifier -> const_
    #[inline]
    fn reduce_type_qualifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeQualifier::Const };
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///type_qualifier -> volatile
    #[inline]
    fn reduce_type_qualifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeQualifier::Volatile };
        *__data_stack.last_mut().unwrap() = Self::__variant6(__res);
        Ok(())
    }
    ///declarator -> star type_qualifier* declarator
    #[inline]
    fn reduce_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant28(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut declarator = Self::__take__variant7::<false>(__data_stack);
        let mut type_qualifier = Self::__take__variant28::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { wrap_pointer_qualifiers(type_qualifier, Some(declarator)) };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_declarator -> ident
    #[inline]
    fn reduce_direct_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = { Declarator::Identifier(declarator::DeclIdentifier { name }) };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_declarator -> lparen declarator rparen
    #[inline]
    fn reduce_direct_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut declarator = Self::__take__variant7::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = declarator;
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_declarator -> direct_declarator lbracket conditional_expression? rbracket
    #[inline]
    fn reduce_direct_declarator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut size = Self::__take__variant24::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut direct_declarator = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { array_declarator(Some(direct_declarator), size) };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_declarator -> direct_declarator parameters
    #[inline]
    fn reduce_direct_declarator_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut params = Self::__take__variant14::<false>(__data_stack);
        let mut direct_declarator = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_declarator)),
                params,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///abstract_declarator -> star type_qualifier* abstract_declarator?
    #[inline]
    fn reduce_abstract_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant29(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant28(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut abstract_declarator = Self::__take__variant29::<false>(__data_stack);
        let mut type_qualifier = Self::__take__variant28::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = { wrap_pointer_qualifiers(type_qualifier, abstract_declarator) };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_abstract_declarator -> lparen abstract_declarator rparen
    #[inline]
    fn reduce_direct_abstract_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut abstract_declarator = Self::__take__variant7::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = abstract_declarator;
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator? lbracket conditional_expression? rbracket
    #[inline]
    fn reduce_direct_abstract_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant29(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut size = Self::__take__variant24::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut direct_abstract_declarator = Self::__take__variant29::<
            true,
        >(__data_stack);
        debug_assert!(__push_data);
        let __res = { array_declarator(direct_abstract_declarator, size) };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_abstract_declarator -> parameters
    #[inline]
    fn reduce_direct_abstract_declarator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant14(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut params = Self::__take__variant14::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: None,
                params,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator parameters
    #[inline]
    fn reduce_direct_abstract_declarator_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant14(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut params = Self::__take__variant14::<false>(__data_stack);
        let mut direct_abstract_declarator = Self::__take__variant7::<
            true,
        >(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_abstract_declarator)),
                params,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///specifier_qualifier -> type_qualifier
    #[inline]
    fn reduce_specifier_qualifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_qualifier = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { declarator::SpecifierQualifier::TypeQualifier(type_qualifier) };
        *__data_stack.last_mut().unwrap() = Self::__variant8(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///specifier_qualifier -> type_specifier
    #[inline]
    fn reduce_specifier_qualifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant10(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_specifier = Self::__take__variant10::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { declarator::SpecifierQualifier::TypeSpecifier(type_specifier) };
        *__data_stack.last_mut().unwrap() = Self::__variant8(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_name -> specifier_qualifier+? abstract_declarator?
    #[inline]
    fn reduce_type_name_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant29(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant30(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut abstract_declarator = Self::__take__variant29::<false>(__data_stack);
        let mut specs = Self::__take__variant30::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::Typename {
                specs,
                declarator: abstract_declarator.map(Box::new),
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant9(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> void_
    #[inline]
    fn reduce_type_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Void };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> char_
    #[inline]
    fn reduce_type_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Char };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> short_
    #[inline]
    fn reduce_type_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Short };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> int_
    #[inline]
    fn reduce_type_specifier_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Int };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> long_
    #[inline]
    fn reduce_type_specifier_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Long };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> float_
    #[inline]
    fn reduce_type_specifier_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Float };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> double_
    #[inline]
    fn reduce_type_specifier_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Double };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> signed
    #[inline]
    fn reduce_type_specifier_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Signed };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> unsigned
    #[inline]
    fn reduce_type_specifier_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Unsigned };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> ident
    #[inline]
    fn reduce_type_specifier_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut ident = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = {
            if !data.is_typename(&ident) {
                return Err(ParseSemanticError::NotATypeName(ident));
            }
            declarator::TypeSpecifier::Typename(ident)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> struct_or_union_specifier
    #[inline]
    fn reduce_type_specifier_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant17(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut struct_or_union_specifier = Self::__take__variant17::<
            true,
        >(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::TypeSpecifier::StructOrUnion(struct_or_union_specifier)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///type_specifier -> enum_specifier
    #[inline]
    fn reduce_type_specifier_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant18(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut enum_specifier = Self::__take__variant18::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { declarator::TypeSpecifier::Enum(enum_specifier) };
        *__data_stack.last_mut().unwrap() = Self::__variant10(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///storage_class_specifier -> typedef
    #[inline]
    fn reduce_storage_class_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::StorageClassSpecifier::Typedef };
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///storage_class_specifier -> extern_
    #[inline]
    fn reduce_storage_class_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::StorageClassSpecifier::Extern };
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///storage_class_specifier -> static_
    #[inline]
    fn reduce_storage_class_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::StorageClassSpecifier::Static };
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///storage_class_specifier -> auto
    #[inline]
    fn reduce_storage_class_specifier_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::StorageClassSpecifier::Auto };
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///storage_class_specifier -> register
    #[inline]
    fn reduce_storage_class_specifier_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { declarator::StorageClassSpecifier::Register };
        *__data_stack.last_mut().unwrap() = Self::__variant11(__res);
        Ok(())
    }
    ///declaration_specifier -> storage_class_specifier
    #[inline]
    fn reduce_declaration_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant11(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut storage_class_specifier = Self::__take__variant11::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::DeclarationSpecifier::StorageClassSpecifier(
                storage_class_specifier,
            )
        };
        *__data_stack.last_mut().unwrap() = Self::__variant12(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///declaration_specifier -> type_specifier
    #[inline]
    fn reduce_declaration_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant10(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_specifier = Self::__take__variant10::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { declarator::DeclarationSpecifier::TypeSpecifier(type_specifier) };
        *__data_stack.last_mut().unwrap() = Self::__variant12(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///declaration_specifier -> type_qualifier
    #[inline]
    fn reduce_declaration_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_qualifier = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { declarator::DeclarationSpecifier::TypeQualifier(type_qualifier) };
        *__data_stack.last_mut().unwrap() = Self::__variant12(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///parameter_declaration -> declaration_specifier+? (declarator | abstract_declarator)?
    #[inline]
    fn reduce_parameter_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant29(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut decl = Self::__take__variant29::<false>(__data_stack);
        let mut specs = Self::__take__variant25::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::ParameterDeclaration {
                specs,
                declarator: decl.map(Box::new),
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant13(__res);
        Ok(())
    }
    ///parameters -> lparen rparen
    #[inline]
    fn reduce_parameters_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            declarator::ParameterList {
                params: Vec::new(),
                variadic: false,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///parameters -> lparen $sep(parameter_declaration, comma, +) (comma, ellipsis)? rparen
    #[inline]
    fn reduce_parameters_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant33(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant32(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut variadic = Self::__take__variant33::<false>(__data_stack);
        let mut params = Self::__take__variant32::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::ParameterList {
                params,
                variadic: variadic.is_some(),
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant14(__res);
        Ok(())
    }
    ///struct_or_union -> struct_
    #[inline]
    fn reduce_struct_or_union_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { true };
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///struct_or_union -> union_
    #[inline]
    fn reduce_struct_or_union_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        debug_assert!(__push_data);
        let __res = { false };
        *__data_stack.last_mut().unwrap() = Self::__variant15(__res);
        Ok(())
    }
    ///struct_declarator -> declarator? colon conditional_expression
    #[inline]
    fn reduce_struct_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant29(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut width = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut declarator = Self::__take__variant29::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Declarator::BitField(declarator::DeclBitField {
                declarator: declarator.map(Box::new),
                width,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant7(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///struct_declaration -> specifier_qualifier+? $sep(struct_declarator, comma, +) semicolon
    #[inline]
    fn reduce_struct_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant34(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant30(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut declarators = Self::__take__variant34::<false>(__data_stack);
        let mut specs = Self::__take__variant30::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::StructDeclaration {
                specs,
                declarators,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant16(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///struct_or_union_specifier -> struct_or_union Ident? lbrace struct_declaration* rbrace
    #[inline]
    fn reduce_struct_or_union_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant36(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant35(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant15(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut decls = Self::__take__variant36::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__variant35::<false>(__data_stack);
        let mut is_struct = Self::__take__variant15::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::StructOrUnionSpecifier {
                is_struct,
                name,
                decls: Some(decls),
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant17(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///struct_or_union_specifier -> struct_or_union ident
    #[inline]
    fn reduce_struct_or_union_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant15(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        let mut is_struct = Self::__take__variant15::<true>(__data_stack);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_1;
        debug_assert!(__push_data);
        let __res = {
            declarator::StructOrUnionSpecifier {
                is_struct,
                name: Some(name),
                decls: None,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant17(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///enum_specifier -> enum_ Ident? lbrace $sep(enumerator, comma, +) comma? rbrace
    #[inline]
    fn reduce_enum_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant37(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant35(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut enumerators = Self::__take__variant37::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__variant35::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::EnumSpecifier {
                name,
                enumerators: Some(enumerators),
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant18(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///enum_specifier -> enum_ ident
    #[inline]
    fn reduce_enum_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_1;
        debug_assert!(__push_data);
        let __res = {
            declarator::EnumSpecifier {
                name: Some(name),
                enumerators: None,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant18(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///enumerator -> ident (assign, conditional_expression)?
    #[inline]
    fn reduce_enumerator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut value = Self::__take__variant24::<false>(__data_stack);
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = {
            declarator::Enumerator {
                name,
                value,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant19(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///init_declarator -> declarator (assign, initializer)?
    #[inline]
    fn reduce_init_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant24(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut initializer = Self::__take__variant24::<false>(__data_stack);
        let mut declarator = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            declarator::DeclInit {
                declarator: Box::new(declarator),
                initializer,
            }
        };
        *__data_stack.last_mut().unwrap() = Self::__variant20(
            ::std::boxed::Box::new(__res),
        );
        Ok(())
    }
    ///$sep(assignment_expression, comma, +) -> assignment_expression
    #[inline]
    fn reduce__assignment_expressionSepPlusInner43_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant21(__res);
        Ok(())
    }
    ///$sep(assignment_expression, comma, +) -> $sep(assignment_expression, comma, +) comma assignment_expression
    #[inline]
    fn reduce__assignment_expressionSepPlusInner43_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant21(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant21(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(assignment_expression, comma, *) ->
    #[inline]
    fn reduce__assignment_expressionSepStar44_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant21(__res));
        Ok(())
    }
    ///$sep(initializer, comma, +) -> initializer
    #[inline]
    fn reduce__initializerSepPlusInner45_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant21(__res);
        Ok(())
    }
    ///$sep(initializer, comma, +) -> $sep(initializer, comma, +) comma initializer
    #[inline]
    fn reduce__initializerSepPlusInner45_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant21(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant21(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(statement | declaration) -> statement
    #[inline]
    fn reduce__Group48_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///(statement | declaration) -> declaration
    #[inline]
    fn reduce__Group48_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///(statement | declaration)+ -> (statement | declaration)
    #[inline]
    fn reduce___Group48PlusInner49_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant22::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant23(__res);
        Ok(())
    }
    ///(statement | declaration)+ -> (statement | declaration)+ (statement | declaration)
    #[inline]
    fn reduce___Group48PlusInner49_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant22(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant23(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant22::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant23(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(statement | declaration)* ->
    #[inline]
    fn reduce___Group48Star50_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant23(__res));
        Ok(())
    }
    ///(declaration | expression_statement) -> declaration
    #[inline]
    fn reduce__Group51_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///(declaration | expression_statement) -> expression_statement
    #[inline]
    fn reduce__Group51_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///expression? -> expression
    #[inline]
    fn reduce__expressionQuestion52_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant24(__res);
        Ok(())
    }
    ///expression? ->
    #[inline]
    fn reduce__expressionQuestion52_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant24(__res));
        Ok(())
    }
    ///declaration_specifier+ -> declaration_specifier
    #[inline]
    fn reduce__declaration_specifierPlusInner53_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant12(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant12::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant25(__res);
        Ok(())
    }
    ///declaration_specifier+ -> declaration_specifier+ declaration_specifier
    #[inline]
    fn reduce__declaration_specifierPlusInner53_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant12::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant25(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(init_declarator, comma, +) -> init_declarator
    #[inline]
    fn reduce__init_declaratorSepPlusInner55_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant20(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant20::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant26(__res);
        Ok(())
    }
    ///$sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +) comma init_declarator
    #[inline]
    fn reduce__init_declaratorSepPlusInner55_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant26(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant20::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant26(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(init_declarator, comma, +)? -> $sep(init_declarator, comma, +)
    #[inline]
    fn reduce___init_declaratorSepPlus56Question57_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant26(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant26::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant27(__res);
        Ok(())
    }
    ///$sep(init_declarator, comma, +)? ->
    #[inline]
    fn reduce___init_declaratorSepPlus56Question57_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant27(__res));
        Ok(())
    }
    ///(function_definition | declaration) -> function_definition
    #[inline]
    fn reduce__Group58_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///(function_definition | declaration) -> declaration
    #[inline]
    fn reduce__Group58_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant22(__res);
        Ok(())
    }
    ///(function_definition | declaration)+ -> (function_definition | declaration)
    #[inline]
    fn reduce___Group58PlusInner59_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant22::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant23(__res);
        Ok(())
    }
    ///(function_definition | declaration)+ -> (function_definition | declaration)+ (function_definition | declaration)
    #[inline]
    fn reduce___Group58PlusInner59_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant22(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant23(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant22::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant23(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(function_definition | declaration)* ->
    #[inline]
    fn reduce___Group58Star60_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant23(__res));
        Ok(())
    }
    ///type_qualifier+ -> type_qualifier
    #[inline]
    fn reduce__type_qualifierPlusInner61_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant6::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant28(__res);
        Ok(())
    }
    ///type_qualifier+ -> type_qualifier+ type_qualifier
    #[inline]
    fn reduce__type_qualifierPlusInner61_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant28(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant6::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant28(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///type_qualifier* ->
    #[inline]
    fn reduce__type_qualifierStar62_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant28(__res));
        Ok(())
    }
    ///conditional_expression? -> conditional_expression
    #[inline]
    fn reduce__conditional_expressionQuestion63_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant24(__res);
        Ok(())
    }
    ///conditional_expression? ->
    #[inline]
    fn reduce__conditional_expressionQuestion63_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant24(__res));
        Ok(())
    }
    ///abstract_declarator? -> abstract_declarator
    #[inline]
    fn reduce__abstract_declaratorQuestion64_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant29(__res);
        Ok(())
    }
    ///abstract_declarator? ->
    #[inline]
    fn reduce__abstract_declaratorQuestion64_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant29(__res));
        Ok(())
    }
    ///direct_abstract_declarator? -> direct_abstract_declarator
    #[inline]
    fn reduce__direct_abstract_declaratorQuestion65_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant29(__res);
        Ok(())
    }
    ///direct_abstract_declarator? ->
    #[inline]
    fn reduce__direct_abstract_declaratorQuestion65_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant29(__res));
        Ok(())
    }
    ///specifier_qualifier+ -> specifier_qualifier
    #[inline]
    fn reduce__specifier_qualifierPlusInner66_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant30(__res);
        Ok(())
    }
    ///specifier_qualifier+ -> specifier_qualifier+ specifier_qualifier
    #[inline]
    fn reduce__specifier_qualifierPlusInner66_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant30(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant8::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant30(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(declarator | abstract_declarator) -> declarator
    #[inline]
    fn reduce__Group68_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant31(__res);
        Ok(())
    }
    ///(declarator | abstract_declarator) -> abstract_declarator
    #[inline]
    fn reduce__Group68_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant31(__res);
        Ok(())
    }
    ///(declarator | abstract_declarator)? -> (declarator | abstract_declarator)
    #[inline]
    fn reduce___Group68Question69_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant31(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant31::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant29(__res);
        Ok(())
    }
    ///(declarator | abstract_declarator)? ->
    #[inline]
    fn reduce___Group68Question69_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant29(__res));
        Ok(())
    }
    ///$sep(parameter_declaration, comma, +) -> parameter_declaration
    #[inline]
    fn reduce__parameter_declarationSepPlusInner70_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant13(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant13::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant32(__res);
        Ok(())
    }
    ///$sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +) comma parameter_declaration
    #[inline]
    fn reduce__parameter_declarationSepPlusInner70_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant13(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant32(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant13::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant32(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(comma, ellipsis) -> comma ellipsis
    #[inline]
    fn reduce__Group72_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///(comma, ellipsis)? -> (comma, ellipsis)
    #[inline]
    fn reduce___Group72Question73_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant33(__res);
        Ok(())
    }
    ///(comma, ellipsis)? ->
    #[inline]
    fn reduce___Group72Question73_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant33(__res));
        Ok(())
    }
    ///declarator? -> declarator
    #[inline]
    fn reduce__declaratorQuestion74_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant29(__res);
        Ok(())
    }
    ///declarator? ->
    #[inline]
    fn reduce__declaratorQuestion74_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant29(__res));
        Ok(())
    }
    ///$sep(struct_declarator, comma, +) -> struct_declarator
    #[inline]
    fn reduce__struct_declaratorSepPlusInner75_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant7::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant34(__res);
        Ok(())
    }
    ///$sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +) comma struct_declarator
    #[inline]
    fn reduce__struct_declaratorSepPlusInner75_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant34(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant7::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant34(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Ident? -> ident
    #[inline]
    fn reduce__IdentQuestion77_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut A = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant35(__res);
        Ok(())
    }
    ///Ident? ->
    #[inline]
    fn reduce__IdentQuestion77_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant35(__res));
        Ok(())
    }
    ///struct_declaration+ -> struct_declaration
    #[inline]
    fn reduce__struct_declarationPlusInner78_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant16(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant16::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant36(__res);
        Ok(())
    }
    ///struct_declaration+ -> struct_declaration+ struct_declaration
    #[inline]
    fn reduce__struct_declarationPlusInner78_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant16(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant36(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant16::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant36(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///struct_declaration* ->
    #[inline]
    fn reduce__struct_declarationStar79_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant36(__res));
        Ok(())
    }
    ///$sep(enumerator, comma, +) -> enumerator
    #[inline]
    fn reduce__enumeratorSepPlusInner80_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant19(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant19::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant37(__res);
        Ok(())
    }
    ///$sep(enumerator, comma, +) -> $sep(enumerator, comma, +) comma enumerator
    #[inline]
    fn reduce__enumeratorSepPlusInner80_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant19(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant37(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant19::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant37(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(assign, conditional_expression) -> assign conditional_expression
    #[inline]
    fn reduce__Group82_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant38(__res);
        Ok(())
    }
    ///(assign, conditional_expression)? -> (assign, conditional_expression)
    #[inline]
    fn reduce___Group82Question83_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant38(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant38::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant24(__res);
        Ok(())
    }
    ///(assign, conditional_expression)? ->
    #[inline]
    fn reduce___Group82Question83_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant24(__res));
        Ok(())
    }
    ///(assign, initializer) -> assign initializer
    #[inline]
    fn reduce__Group84_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant38(__res);
        Ok(())
    }
    ///(assign, initializer)? -> (assign, initializer)
    #[inline]
    fn reduce___Group84Question85_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant38(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant38::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant24(__res);
        Ok(())
    }
    ///(assign, initializer)? ->
    #[inline]
    fn reduce___Group84Question85_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant24(__res));
        Ok(())
    }
}
#[rustfmt::skip]
#[allow(
    unused_braces,
    unused_parens,
    non_snake_case,
    non_camel_case_types,
    unused_variables
)]
impl ::rusty_lr::parser::semantic_value::SemanticValue for Data {
    type Term = Token;
    type NonTerm = NonTerminals;
    type ReduceActionError = ParseSemanticError;
    type UserData = ParserState;
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(term: Self::Term) -> Self {
        Self::__terminals(term)
    }
    #[inline]
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        push_data: bool,
        rule_index: usize,
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
        match rule_index {
            0usize => {
                Self::reduce_Constant_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_Constant_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_Constant_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_Constant_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_Constant_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_Constant_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_Constant_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_primary_expression_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_primary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_primary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_postfix_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_postfix_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_postfix_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_postfix_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_postfix_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_postfix_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_unary_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_unary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_unary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_unary_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce_unary_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_unary_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_unary_expression_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_unary_expression_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_unary_expression_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            28usize => {
                Self::reduce_unary_expression_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            30usize => {
                Self::reduce_cast_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_binary_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce_binary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_binary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_binary_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_binary_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_binary_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce_binary_expression_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_binary_expression_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_binary_expression_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_binary_expression_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_binary_expression_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_binary_expression_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce_binary_expression_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce_binary_expression_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_binary_expression_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_binary_expression_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_binary_expression_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_binary_expression_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_conditional_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_assignment_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_assignment_operator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_assignment_operator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_assignment_operator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_assignment_operator_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_assignment_operator_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_assignment_operator_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_assignment_operator_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_assignment_operator_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_assignment_operator_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_assignment_operator_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_assignment_operator_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_initializer_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_labeled_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_labeled_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_labeled_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_scope_enter_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_compound_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_expression_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_expression_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_selection_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_selection_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_selection_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_iteration_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_iteration_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_iteration_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_jump_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_jump_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_jump_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_jump_statement_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            86usize => {
                Self::reduce_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_function_head_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_function_head_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_function_definition_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce_translation_unit_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            97usize => {
                Self::reduce_type_qualifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce_type_qualifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            100usize => {
                Self::reduce_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce_direct_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce_direct_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce_direct_declarator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce_direct_declarator_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce_abstract_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce_direct_abstract_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce_direct_abstract_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce_direct_abstract_declarator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce_direct_abstract_declarator_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce_specifier_qualifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce_specifier_qualifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce_type_name_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce_type_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce_type_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce_type_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce_type_specifier_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce_type_specifier_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce_type_specifier_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce_type_specifier_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce_type_specifier_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            122usize => {
                Self::reduce_type_specifier_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce_type_specifier_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce_type_specifier_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce_type_specifier_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            126usize => {
                Self::reduce_storage_class_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            127usize => {
                Self::reduce_storage_class_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            128usize => {
                Self::reduce_storage_class_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            129usize => {
                Self::reduce_storage_class_specifier_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce_storage_class_specifier_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            131usize => {
                Self::reduce_declaration_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            132usize => {
                Self::reduce_declaration_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            133usize => {
                Self::reduce_declaration_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            134usize => {
                Self::reduce_parameter_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            135usize => {
                Self::reduce_parameters_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            136usize => {
                Self::reduce_parameters_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            137usize => {
                Self::reduce_struct_or_union_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            138usize => {
                Self::reduce_struct_or_union_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            140usize => {
                Self::reduce_struct_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            141usize => {
                Self::reduce_struct_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            142usize => {
                Self::reduce_struct_or_union_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            143usize => {
                Self::reduce_struct_or_union_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            144usize => {
                Self::reduce_enum_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            145usize => {
                Self::reduce_enum_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            146usize => {
                Self::reduce_enumerator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            147usize => {
                Self::reduce_init_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            148usize => {
                Self::reduce__assignment_expressionSepPlusInner43_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            149usize => {
                Self::reduce__assignment_expressionSepPlusInner43_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            151usize => {
                Self::reduce__assignment_expressionSepStar44_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            152usize => {
                Self::reduce__initializerSepPlusInner45_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            153usize => {
                Self::reduce__initializerSepPlusInner45_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            157usize => {
                Self::reduce__Group48_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            158usize => {
                Self::reduce__Group48_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            159usize => {
                Self::reduce___Group48PlusInner49_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            160usize => {
                Self::reduce___Group48PlusInner49_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            162usize => {
                Self::reduce___Group48Star50_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            163usize => {
                Self::reduce__Group51_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            164usize => {
                Self::reduce__Group51_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            165usize => {
                Self::reduce__expressionQuestion52_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            166usize => {
                Self::reduce__expressionQuestion52_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            167usize => {
                Self::reduce__declaration_specifierPlusInner53_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce__declaration_specifierPlusInner53_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__init_declaratorSepPlusInner55_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce__init_declaratorSepPlusInner55_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce___init_declaratorSepPlus56Question57_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            174usize => {
                Self::reduce___init_declaratorSepPlus56Question57_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce__Group58_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            176usize => {
                Self::reduce__Group58_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            177usize => {
                Self::reduce___Group58PlusInner59_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce___Group58PlusInner59_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            180usize => {
                Self::reduce___Group58Star60_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            181usize => {
                Self::reduce__type_qualifierPlusInner61_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            182usize => {
                Self::reduce__type_qualifierPlusInner61_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            184usize => {
                Self::reduce__type_qualifierStar62_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            185usize => {
                Self::reduce__conditional_expressionQuestion63_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            186usize => {
                Self::reduce__conditional_expressionQuestion63_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            187usize => {
                Self::reduce__abstract_declaratorQuestion64_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            188usize => {
                Self::reduce__abstract_declaratorQuestion64_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            189usize => {
                Self::reduce__direct_abstract_declaratorQuestion65_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            190usize => {
                Self::reduce__direct_abstract_declaratorQuestion65_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            191usize => {
                Self::reduce__specifier_qualifierPlusInner66_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            192usize => {
                Self::reduce__specifier_qualifierPlusInner66_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            194usize => {
                Self::reduce__Group68_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            195usize => {
                Self::reduce__Group68_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            196usize => {
                Self::reduce___Group68Question69_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            197usize => {
                Self::reduce___Group68Question69_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            198usize => {
                Self::reduce__parameter_declarationSepPlusInner70_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            199usize => {
                Self::reduce__parameter_declarationSepPlusInner70_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            201usize => {
                Self::reduce__Group72_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            202usize => {
                Self::reduce___Group72Question73_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            203usize => {
                Self::reduce___Group72Question73_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            204usize => {
                Self::reduce__declaratorQuestion74_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            205usize => {
                Self::reduce__declaratorQuestion74_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            206usize => {
                Self::reduce__struct_declaratorSepPlusInner75_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            207usize => {
                Self::reduce__struct_declaratorSepPlusInner75_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            209usize => {
                Self::reduce__IdentQuestion77_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            210usize => {
                Self::reduce__IdentQuestion77_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            211usize => {
                Self::reduce__struct_declarationPlusInner78_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            212usize => {
                Self::reduce__struct_declarationPlusInner78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            214usize => {
                Self::reduce__struct_declarationStar79_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            215usize => {
                Self::reduce__enumeratorSepPlusInner80_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            216usize => {
                Self::reduce__enumeratorSepPlusInner80_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            218usize => {
                Self::reduce__Group82_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            219usize => {
                Self::reduce___Group82Question83_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            220usize => {
                Self::reduce___Group82Question83_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            221usize => {
                Self::reduce__Group84_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            222usize => {
                Self::reduce___Group84Question85_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            223usize => {
                Self::reduce___Group84Question85_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize | 29usize | 50usize | 99usize | 106usize | 139usize | 150usize
            | 154usize | 161usize | 169usize | 172usize | 179usize | 183usize | 193usize
            | 200usize | 208usize | 213usize | 217usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            156usize => {
                data_stack.push(Self::Empty);
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    const HAS_LIST_FOLDS: bool = true;
    #[inline(always)]
    fn planned_list_fold(rule_index: usize) -> ::rusty_lr::parser::table::FoldAction {
        match rule_index {
            148usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777364u32),
            149usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620117u32),
            152usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777368u32),
            153usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620121u32),
            159usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777375u32),
            160usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554592u32),
            167usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777383u32),
            168usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554600u32),
            170usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777386u32),
            171usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620139u32),
            177usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777393u32),
            178usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554610u32),
            181usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777397u32),
            182usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554614u32),
            191usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777407u32),
            192usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554624u32),
            198usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777414u32),
            199usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620167u32),
            206usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777422u32),
            207usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620175u32),
            211usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777427u32),
            212usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554644u32),
            215usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777431u32),
            216usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620184u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
    #[inline]
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            148usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant21(__res);
            }
            152usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant21(__res);
            }
            159usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant22(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant23(__res);
            }
            167usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant12(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant25(__res);
            }
            170usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant20(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant26(__res);
            }
            177usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant22(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant23(__res);
            }
            181usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant6(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant28(__res);
            }
            191usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant8(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant30(__res);
            }
            198usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant13(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant32(__res);
            }
            206usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant7(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant34(__res);
            }
            211usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant16(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant36(__res);
            }
            215usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant19(val) => *val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant37(__res);
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
        match rule_index {
            149usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant21(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            153usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant21(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            160usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant22(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant23(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            168usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant12(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant25(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            171usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant20(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant26(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            178usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant22(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant23(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            182usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant6(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant28(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            192usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant8(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant30(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            199usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant13(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant32(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            207usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant7(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant34(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            212usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant16(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant36(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            216usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant19(val) => *val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant37(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
    }
}
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::std::marker::Send for Parser {}
unsafe impl ::std::marker::Sync for Parser {}
#[rustfmt::skip]
impl Parser {
    const __ROWS: ::rusty_lr::parser::table::SerializedRows = ::rusty_lr::parser::table::SerializedRows {
        rule_names: &[
            0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3, 3, 3, 3,
            3, 3, 3, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 6, 6,
            7, 7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 10, 10, 11, 11, 11, 12, 13, 14,
            14, 15, 15, 15, 16, 16, 16, 17, 17, 17, 17, 18, 19, 19, 20, 21, 21, 21, 21,
            21, 21, 22, 23, 23, 24, 24, 25, 25, 25, 25, 26, 26, 27, 27, 27, 27, 28, 28,
            29, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 30, 31, 31, 31, 31, 31, 32,
            32, 32, 33, 34, 34, 35, 35, 36, 36, 37, 38, 38, 39, 39, 40, 41, 42, 42, 43,
            43, 44, 44, 45, 46, 46, 47, 47, 48, 48, 49, 49, 50, 50, 51, 51, 52, 52, 53,
            54, 54, 55, 56, 56, 57, 57, 58, 58, 59, 59, 60, 60, 61, 61, 62, 62, 63, 63,
            64, 64, 65, 65, 66, 67, 67, 68, 68, 69, 69, 70, 71, 72, 72, 73, 73, 74, 74,
            75, 76, 76, 77, 77, 78, 78, 79, 79, 80, 81, 82, 82, 83, 84, 84, 85,
        ],
        rule_lengths: &[
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 4, 4, 3, 3, 2, 2, 1, 2, 2, 2, 2, 2, 2, 2,
            2, 2, 4, 1, 4, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 1, 5,
            1, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 4, 3, 4, 3, 0, 4, 1, 2, 5, 7,
            5, 5, 7, 7, 3, 2, 2, 3, 3, 2, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 3, 4,
            2, 3, 1, 3, 4, 1, 2, 1, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 2, 2, 4, 1, 1, 1, 3, 3, 5, 2, 6, 2, 2, 2, 1, 3, 1, 0, 1, 3, 1, 1,
            0, 1, 1, 1, 2, 1, 0, 1, 1, 1, 0, 1, 2, 1, 1, 3, 1, 1, 0, 1, 1, 1, 2, 1, 0, 1,
            2, 1, 0, 1, 0, 1, 0, 1, 0, 1, 2, 1, 1, 1, 1, 0, 1, 3, 1, 2, 1, 0, 1, 0, 1, 3,
            1, 1, 0, 1, 2, 1, 0, 1, 3, 1, 2, 1, 0, 2, 1, 0, 3,
        ],
        shift_term_data: &[
            2147516506, 2147549184, 98305, 163870, 557124, 589893, 622662, 655431,
            688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
            917585, 950354, 983123, 1015892, 1048661, 1081430, 2147614720, 98305, 163870,
            196681, 229450, 196681, 229450, 2147614720, 98305, 163870, 458753, 9601035,
            2147975168, 524290, 557124, 589893, 622662, 655431, 688200, 196681, 229450,
            720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
            1015892, 1048661, 1081430, 2148597760, 1179661, 2148696064, 1245229,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148827136, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 196681, 229450, 720971, 753740, 786509, 819278,
            852047, 884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
            2148761600, 1671169, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1671169, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 2148761600, 1769473, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148827136, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 196681, 229450, 720971, 753740, 786509, 819278,
            852047, 884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 2031617, 5013515, 5275668, 5341205, 5406742, 5439511, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2097197, 2129966, 2162735,
            2195504, 2228273, 2261042, 2293811, 2326580, 2359349, 2392118, 2424887,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2523154, 11370521,
            11436060, 11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 11698211,
            11763748, 12091429, 12156966, 11829287, 11894824, 11960361, 12025898,
            12222507, 12288044, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2621455,
            2148696064, 2719759, 2752526, 2818050, 2850831, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 3014658, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 2150596608, 3178509, 2147975168, 196681, 229450, 720971,
            753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
            1048661, 1081430, 2147975168, 196681, 229450, 720971, 753740, 786509, 819278,
            852047, 884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
            2147614720, 98305, 163870, 3440642, 2147975168, 196681, 229450, 720971,
            753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
            1048661, 1081430, 3735566, 2147975168, 557124, 589893, 622662, 655431,
            688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
            917585, 950354, 983123, 1015892, 1048661, 1081430, 2147614720, 3866625,
            9535518, 2151383040, 3866625, 524290, 3932190, 557124, 589893, 622662,
            655431, 688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
            884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 196681, 229450,
            2147614720, 3866625, 3932190, 458753, 4194315, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 4259842, 4325377, 4358174, 2147975168, 4325377,
            524290, 4358174, 557124, 589893, 622662, 655431, 688200, 196681, 229450,
            720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
            1015892, 1048661, 1081430, 196681, 229450, 4325377, 4358174, 4456450,
            4521999, 2147975168, 557124, 589893, 622662, 655431, 688200, 196681, 229450,
            720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
            1015892, 1048661, 1081430, 4620303, 2152136721, 4751362, 4882447, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 4980738, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2097197, 2129966, 2162735, 2195504, 2228273,
            2261042, 2293811, 2326580, 2359349, 2392118, 2424887, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 5144594, 7340057, 7405596, 7471133, 6193182,
            6258719, 6324256, 7536673, 7602210, 7667747, 7733284, 8060965, 8126502,
            7798823, 7864360, 7929897, 7995434, 8192043, 8257580, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 5210124, 5242895, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 2152792064, 2152857600, 2097197, 2129966, 2162735, 2195504,
            2228273, 2261042, 2293811, 2326580, 2359349, 2392118, 2424887, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 5898258, 6062105, 6127644,
            6389789, 6193182, 6258719, 6324256, 6455329, 6520866, 6586403, 6651940,
            6979621, 7045158, 6717479, 6783016, 6848553, 6914090, 7110699, 7176236,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 5963791, 5996563,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 6127644, 6389789, 6193182, 6258719, 6324256, 6455329, 6520866,
            6586403, 6651940, 6717479, 6783016, 6848553, 6914090, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 6127644, 6389789, 6193182, 6258719, 6324256,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6127644, 6389789,
            6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 6127644, 6389789, 6193182, 6258719, 6324256, 6455329, 6520866,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6127644, 6389789,
            6193182, 6258719, 6324256, 6455329, 6520866, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6127644, 6389789, 6193182, 6258719, 6324256, 6455329,
            6520866, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6127644, 6389789,
            6193182, 6258719, 6324256, 6455329, 6520866, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6127644, 6389789, 6193182, 6258719, 6324256, 6455329,
            6520866, 6586403, 6651940, 6717479, 6783016, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6127644, 6389789, 6193182, 6258719, 6324256, 6455329,
            6520866, 6586403, 6651940, 6717479, 6783016, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6062105, 6127644, 6389789, 6193182, 6258719, 6324256,
            6455329, 6520866, 6586403, 6651940, 6717479, 6783016, 6848553, 6914090,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6062105, 6127644,
            6389789, 6193182, 6258719, 6324256, 6455329, 6520866, 6586403, 6651940,
            6979621, 6717479, 6783016, 6848553, 6914090, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6062105, 6127644, 6389789, 6193182, 6258719, 6324256,
            6455329, 6520866, 6586403, 6651940, 6979621, 7045158, 6717479, 6783016,
            6848553, 6914090, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6062105,
            6127644, 6389789, 6193182, 6258719, 6324256, 6455329, 6520866, 6586403,
            6651940, 6979621, 7045158, 6717479, 6783016, 6848553, 6914090, 7110699,
            5963791, 7307283, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 7405596, 7471133, 6193182,
            6258719, 6324256, 7536673, 7602210, 7667747, 7733284, 7798823, 7864360,
            7929897, 7995434, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182,
            6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182,
            6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7405596,
            7471133, 6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 7405596, 7471133, 6193182, 6258719, 6324256, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 7405596, 7471133, 6193182,
            6258719, 6324256, 7536673, 7602210, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 7405596, 7471133, 6193182, 6258719, 6324256, 7536673,
            7602210, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7405596, 7471133,
            6193182, 6258719, 6324256, 7536673, 7602210, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 7405596, 7471133, 6193182, 6258719, 6324256, 7536673,
            7602210, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7405596, 7471133,
            6193182, 6258719, 6324256, 7536673, 7602210, 7667747, 7733284, 7798823,
            7864360, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7405596, 7471133,
            6193182, 6258719, 6324256, 7536673, 7602210, 7667747, 7733284, 7798823,
            7864360, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7340057, 7405596,
            7471133, 6193182, 6258719, 6324256, 7536673, 7602210, 7667747, 7733284,
            7798823, 7864360, 7929897, 7995434, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 7340057, 7405596, 7471133, 6193182, 6258719, 6324256,
            7536673, 7602210, 7667747, 7733284, 8060965, 7798823, 7864360, 7929897,
            7995434, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 7340057, 7405596,
            7471133, 6193182, 6258719, 6324256, 7536673, 7602210, 7667747, 7733284,
            8060965, 8126502, 7798823, 7864360, 7929897, 7995434, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 7340057, 7405596, 7471133, 6193182, 6258719,
            6324256, 7536673, 7602210, 7667747, 7733284, 8060965, 8126502, 7798823,
            7864360, 7929897, 7995434, 8192043, 8355858, 8454169, 8519708, 8585245,
            6193182, 6258719, 6324256, 8650785, 8716322, 8781859, 8847396, 9175077,
            9240614, 8912935, 8978472, 9044009, 9109546, 9306155, 9371692, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 5963791, 8421395, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 8519708, 8585245, 6193182, 6258719, 6324256, 8650785,
            8716322, 8781859, 8847396, 8912935, 8978472, 9044009, 9109546, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719, 6324256,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 8519708, 8585245,
            6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 8519708, 8585245, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 8519708, 8585245, 6193182, 6258719, 6324256,
            8650785, 8716322, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 8519708,
            8585245, 6193182, 6258719, 6324256, 8650785, 8716322, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 8519708, 8585245, 6193182, 6258719, 6324256,
            8650785, 8716322, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 8519708,
            8585245, 6193182, 6258719, 6324256, 8650785, 8716322, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 8519708, 8585245, 6193182, 6258719, 6324256,
            8650785, 8716322, 8781859, 8847396, 8912935, 8978472, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 8519708, 8585245, 6193182, 6258719, 6324256,
            8650785, 8716322, 8781859, 8847396, 8912935, 8978472, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 8454169, 8519708, 8585245, 6193182, 6258719,
            6324256, 8650785, 8716322, 8781859, 8847396, 8912935, 8978472, 9044009,
            9109546, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 8454169, 8519708,
            8585245, 6193182, 6258719, 6324256, 8650785, 8716322, 8781859, 8847396,
            9175077, 8912935, 8978472, 9044009, 9109546, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 8454169, 8519708, 8585245, 6193182, 6258719, 6324256,
            8650785, 8716322, 8781859, 8847396, 9175077, 9240614, 8912935, 8978472,
            9044009, 9109546, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 8454169,
            8519708, 8585245, 6193182, 6258719, 6324256, 8650785, 8716322, 8781859,
            8847396, 9175077, 9240614, 8912935, 8978472, 9044009, 9109546, 9306155,
            9502732, 196681, 229450, 2147614720, 3866625, 9535518, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 9666572, 9961491, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 10027026, 10125337, 10190876, 10256413, 6193182, 6258719,
            6324256, 10321953, 10387490, 10453027, 10518564, 10846245, 10911782,
            10584103, 10649640, 10715177, 10780714, 10977323, 11042860, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 5963791, 10092563, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 10190876, 10256413, 6193182, 6258719, 6324256, 10321953,
            10387490, 10453027, 10518564, 10584103, 10649640, 10715177, 10780714,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10190876, 10256413,
            6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 10190876, 10256413, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 10190876, 10256413, 6193182, 6258719, 6324256,
            10321953, 10387490, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10190876,
            10256413, 6193182, 6258719, 6324256, 10321953, 10387490, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 10190876, 10256413, 6193182, 6258719, 6324256,
            10321953, 10387490, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10190876,
            10256413, 6193182, 6258719, 6324256, 10321953, 10387490, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 10190876, 10256413, 6193182, 6258719, 6324256,
            10321953, 10387490, 10453027, 10518564, 10584103, 10649640, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 10190876, 10256413, 6193182,
            6258719, 6324256, 10321953, 10387490, 10453027, 10518564, 10584103, 10649640,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10125337, 10190876,
            10256413, 6193182, 6258719, 6324256, 10321953, 10387490, 10453027, 10518564,
            10584103, 10649640, 10715177, 10780714, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 10125337, 10190876, 10256413, 6193182, 6258719, 6324256,
            10321953, 10387490, 10453027, 10518564, 10846245, 10584103, 10649640,
            10715177, 10780714, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10125337,
            10190876, 10256413, 6193182, 6258719, 6324256, 10321953, 10387490, 10453027,
            10518564, 10846245, 10911782, 10584103, 10649640, 10715177, 10780714,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 10125337, 10190876,
            10256413, 6193182, 6258719, 6324256, 10321953, 10387490, 10453027, 10518564,
            10846245, 10911782, 10584103, 10649640, 10715177, 10780714, 10977323,
            11173903, 2147614720, 98305, 163870, 11272208, 5963791, 11337747, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 11436060, 11501597, 6193182, 6258719, 6324256, 11567137,
            11632674, 11698211, 11763748, 11829287, 11894824, 11960361, 12025898,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11436060, 11501597,
            6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 11436060, 11501597, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 11436060, 11501597, 6193182, 6258719, 6324256,
            11567137, 11632674, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11436060,
            11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 11436060, 11501597, 6193182, 6258719, 6324256,
            11567137, 11632674, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11436060,
            11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 11436060, 11501597, 6193182, 6258719, 6324256,
            11567137, 11632674, 11698211, 11763748, 11829287, 11894824, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 11436060, 11501597, 6193182,
            6258719, 6324256, 11567137, 11632674, 11698211, 11763748, 11829287, 11894824,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11370521, 11436060,
            11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 11698211, 11763748,
            11829287, 11894824, 11960361, 12025898, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 11370521, 11436060, 11501597, 6193182, 6258719, 6324256,
            11567137, 11632674, 11698211, 11763748, 12091429, 11829287, 11894824,
            11960361, 12025898, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11370521,
            11436060, 11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 11698211,
            11763748, 12091429, 12156966, 11829287, 11894824, 11960361, 12025898,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 11370521, 11436060,
            11501597, 6193182, 6258719, 6324256, 11567137, 11632674, 11698211, 11763748,
            12091429, 12156966, 11829287, 11894824, 11960361, 12025898, 12222507,
            12386322, 12484633, 12550172, 12615709, 6193182, 6258719, 6324256, 12681249,
            12746786, 12812323, 12877860, 13205541, 13271078, 12943399, 13008936,
            13074473, 13140010, 13336619, 13402156, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 5963791, 12451859, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12550172,
            12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 12812323, 12877860,
            12943399, 13008936, 13074473, 13140010, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 12550172, 12615709, 6193182, 6258719, 6324256, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 12550172, 12615709, 6193182,
            6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12550172,
            12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 12550172, 12615709, 6193182, 6258719, 6324256,
            12681249, 12746786, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12550172,
            12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 12550172, 12615709, 6193182, 6258719, 6324256,
            12681249, 12746786, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12550172,
            12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 12812323, 12877860,
            12943399, 13008936, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12550172,
            12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 12812323, 12877860,
            12943399, 13008936, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12484633,
            12550172, 12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 12812323,
            12877860, 12943399, 13008936, 13074473, 13140010, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 12484633, 12550172, 12615709, 6193182, 6258719,
            6324256, 12681249, 12746786, 12812323, 12877860, 13205541, 12943399,
            13008936, 13074473, 13140010, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 12484633, 12550172, 12615709, 6193182, 6258719, 6324256, 12681249,
            12746786, 12812323, 12877860, 13205541, 13271078, 12943399, 13008936,
            13074473, 13140010, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 12484633,
            12550172, 12615709, 6193182, 6258719, 6324256, 12681249, 12746786, 12812323,
            12877860, 13205541, 13271078, 12943399, 13008936, 13074473, 13140010,
            13336619, 13631501, 2161180672, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 13631501,
            13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 13828152, 15040569, 15106106, 15237180, 15368253, 15499326,
            15597631, 16089152, 16154689, 16220226, 16285763, 557124, 589893, 622662,
            655431, 688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
            884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 13729811,
            2161246208, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422,
            1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110,
            13828152, 15040569, 15106106, 15237180, 15368253, 15499326, 15597631,
            16089152, 16154689, 16220226, 16285763, 13729811, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 13893650, 13991961, 14057500, 14123037, 6193182,
            6258719, 6324256, 14188577, 14254114, 14319651, 14385188, 14712869, 14778406,
            14450727, 14516264, 14581801, 14647338, 14843947, 14909484, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 5963791, 13959187, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 14057500, 14123037, 6193182, 6258719, 6324256, 14188577,
            14254114, 14319651, 14385188, 14450727, 14516264, 14581801, 14647338,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 6193182, 6258719,
            6324256, 2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 14057500, 14123037,
            6193182, 6258719, 6324256, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 14057500, 14123037, 6193182, 6258719, 6324256, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 14057500, 14123037, 6193182, 6258719, 6324256,
            14188577, 14254114, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 14057500,
            14123037, 6193182, 6258719, 6324256, 14188577, 14254114, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 14057500, 14123037, 6193182, 6258719, 6324256,
            14188577, 14254114, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 14057500,
            14123037, 6193182, 6258719, 6324256, 14188577, 14254114, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 14057500, 14123037, 6193182, 6258719, 6324256,
            14188577, 14254114, 14319651, 14385188, 14450727, 14516264, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 14057500, 14123037, 6193182,
            6258719, 6324256, 14188577, 14254114, 14319651, 14385188, 14450727, 14516264,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 13991961, 14057500,
            14123037, 6193182, 6258719, 6324256, 14188577, 14254114, 14319651, 14385188,
            14450727, 14516264, 14581801, 14647338, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 13991961, 14057500, 14123037, 6193182, 6258719, 6324256,
            14188577, 14254114, 14319651, 14385188, 14712869, 14450727, 14516264,
            14581801, 14647338, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 13991961,
            14057500, 14123037, 6193182, 6258719, 6324256, 14188577, 14254114, 14319651,
            14385188, 14712869, 14778406, 14450727, 14516264, 14581801, 14647338,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 13991961, 14057500,
            14123037, 6193182, 6258719, 6324256, 14188577, 14254114, 14319651, 14385188,
            14712869, 14778406, 14450727, 14516264, 14581801, 14647338, 14843947,
            15007763, 2161246208, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 13631501,
            13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 13828152, 15040569, 15106106, 15237180, 15368253, 15499326,
            15597631, 16089152, 16154689, 16220226, 16285763, 15073299, 2161246208,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 13828152,
            15040569, 15106106, 15237180, 15368253, 15499326, 15597631, 16089152,
            16154689, 16220226, 16285763, 15138817, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 15204354, 2850831, 2161246208, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 13631501, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034,
            1867803, 1900572, 1933341, 1966110, 13828152, 15040569, 15106106, 15237180,
            15368253, 15499326, 15597631, 16089152, 16154689, 16220226, 16285763,
            15269889, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 15335426,
            2850831, 2161246208, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422,
            1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110,
            13828152, 15040569, 15106106, 15237180, 15368253, 15499326, 15597631,
            16089152, 16154689, 16220226, 16285763, 15400961, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 15466498, 2850831, 2161246208, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 13828152, 15040569,
            15106106, 15237180, 15368253, 15499326, 15597631, 16089152, 16154689,
            16220226, 16285763, 2163015680, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 13631501,
            13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 17432632, 17530937, 17596474, 17727548, 17858621, 15499326,
            17989695, 16089152, 16154689, 16220226, 16285763, 15564819, 2163015680,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17432632,
            17530937, 17596474, 17727548, 17858621, 15499326, 17989695, 16089152,
            16154689, 16220226, 16285763, 15630337, 2163146752, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 557124, 589893, 622662, 655431, 688200, 196681,
            229450, 720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354,
            983123, 1015892, 1048661, 1081430, 2097197, 2129966, 2162735, 2195504,
            2228273, 2261042, 2293811, 2326580, 2359349, 2392118, 2424887, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 15794191, 15826960, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 2850831, 16056322, 2161246208, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            13631501, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 13828152, 15040569, 15106106, 15237180, 15368253,
            15499326, 15597631, 16089152, 16154689, 16220226, 16285763, 16187408,
            16252944, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 15794191,
            16384016, 2147614720, 98305, 163870, 16515117, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 16547853, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 16547853, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 2097197, 2129966, 2162735, 2195504, 2228273,
            2261042, 2293811, 2326580, 2359349, 2392118, 2424887, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 16711695, 2148761600, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 16547853, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 16809999, 16842766, 17039375, 2147614720, 98305,
            163870, 17170448, 2161180672, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 13631501,
            13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572,
            1933341, 1966110, 13828152, 15040569, 15106106, 15237180, 15368253, 15499326,
            15597631, 16089152, 16154689, 16220226, 16285763, 557124, 589893, 622662,
            655431, 688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
            884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 17399822,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17498131, 2163015680,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17432632,
            17530937, 17596474, 17727548, 17858621, 15499326, 17989695, 16089152,
            16154689, 16220226, 16285763, 17563667, 2163015680, 1310721, 2148859907,
            2148892676, 2148925445, 2148958214, 2148990983, 2149023752, 2149056521,
            2149089290, 13631501, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034,
            1867803, 1900572, 1933341, 1966110, 17432632, 17530937, 17596474, 17727548,
            17858621, 15499326, 17989695, 16089152, 16154689, 16220226, 16285763,
            17629185, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17694722,
            2850831, 2163015680, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422,
            1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110,
            17432632, 17530937, 17596474, 17727548, 17858621, 15499326, 17989695,
            16089152, 16154689, 16220226, 16285763, 17760257, 2148761600, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 17825794, 2850831, 2163015680, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17432632, 17530937,
            17596474, 17727548, 17858621, 15499326, 17989695, 16089152, 16154689,
            16220226, 16285763, 17891329, 2148761600, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            1638422, 1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341,
            1966110, 17956866, 2850831, 2163015680, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            13631501, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 17432632, 17530937, 17596474, 17727548, 17858621,
            15499326, 17989695, 16089152, 16154689, 16220226, 16285763, 18022401,
            2163146752, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13795344, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 557124,
            589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740, 786509,
            819278, 852047, 884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
            2148761600, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13795344, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 2148761600,
            1310721, 2148859907, 2148892676, 2148925445, 2148958214, 2148990983,
            2149023752, 2149056521, 2149089290, 1638422, 1703959, 1736728, 1802265,
            1835034, 1867803, 1900572, 1933341, 1966110, 18153474, 2163015680, 1310721,
            2148859907, 2148892676, 2148925445, 2148958214, 2148990983, 2149023752,
            2149056521, 2149089290, 13631501, 13795344, 1638422, 1703959, 1736728,
            1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 17432632, 17530937,
            17596474, 17727548, 17858621, 15499326, 17989695, 16089152, 16154689,
            16220226, 16285763, 2148761600, 1310721, 2148859907, 2148892676, 2148925445,
            2148958214, 2148990983, 2149023752, 2149056521, 2149089290, 1638422, 1703959,
            1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110, 18284546,
            2850831, 18317328, 18448443, 2163015680, 1310721, 2148859907, 2148892676,
            2148925445, 2148958214, 2148990983, 2149023752, 2149056521, 2149089290,
            13631501, 13795344, 1638422, 1703959, 1736728, 1802265, 1835034, 1867803,
            1900572, 1933341, 1966110, 17432632, 17530937, 17596474, 17727548, 17858621,
            15499326, 17989695, 16089152, 16154689, 16220226, 16285763, 18645051,
            2161246208, 1310721, 2148859907, 2148892676, 2148925445, 2148958214,
            2148990983, 2149023752, 2149056521, 2149089290, 13631501, 13795344, 1638422,
            1703959, 1736728, 1802265, 1835034, 1867803, 1900572, 1933341, 1966110,
            13828152, 15040569, 15106106, 15237180, 15368253, 15499326, 15597631,
            16089152, 16154689, 16220226, 16285763, 2166259801, 2147614720, 98305,
            163870, 16515117, 2147549184, 98305, 163870, 557124, 589893, 622662, 655431,
            688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
            917585, 950354, 983123, 1015892, 1048661, 1081430,
        ],
        shift_term_offsets: &[
            0, 1, 23, 23, 26, 26, 28, 28, 28, 28, 30, 30, 33, 33, 35, 56, 56, 56, 56, 56,
            56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 57, 57, 58, 59, 60,
            79, 79, 112, 112, 112, 112, 112, 112, 112, 112, 112, 112, 131, 150, 169, 188,
            221, 240, 259, 278, 297, 316, 335, 341, 360, 371, 371, 371, 371, 371, 371,
            371, 371, 371, 371, 371, 371, 390, 409, 428, 428, 429, 430, 430, 431, 432,
            432, 434, 434, 453, 453, 453, 453, 454, 473, 473, 474, 474, 475, 490, 490,
            490, 490, 505, 505, 508, 509, 509, 509, 509, 509, 509, 509, 524, 524, 525,
            525, 545, 545, 548, 571, 571, 573, 576, 576, 577, 577, 577, 577, 578, 597,
            598, 598, 600, 623, 625, 627, 628, 628, 629, 649, 649, 650, 651, 651, 651,
            652, 652, 652, 652, 653, 672, 672, 673, 673, 692, 703, 722, 741, 760, 762,
            762, 781, 782, 782, 783, 783, 783, 783, 783, 783, 783, 783, 783, 783, 783,
            783, 783, 783, 794, 813, 832, 851, 853, 872, 891, 891, 910, 923, 942, 945,
            964, 964, 983, 983, 1002, 1002, 1021, 1024, 1043, 1048, 1067, 1072, 1091,
            1098, 1117, 1124, 1143, 1150, 1169, 1176, 1195, 1206, 1225, 1236, 1255, 1269,
            1288, 1303, 1322, 1338, 1357, 1374, 1374, 1376, 1395, 1414, 1427, 1446, 1449,
            1468, 1471, 1490, 1495, 1514, 1519, 1538, 1545, 1564, 1571, 1590, 1597, 1616,
            1623, 1642, 1653, 1672, 1683, 1702, 1716, 1735, 1750, 1769, 1785, 1804, 1821,
            1840, 1859, 1861, 1880, 1899, 1912, 1931, 1934, 1953, 1956, 1975, 1980, 1999,
            2004, 2023, 2030, 2049, 2056, 2075, 2082, 2101, 2108, 2127, 2138, 2157, 2168,
            2187, 2201, 2220, 2235, 2254, 2270, 2289, 2306, 2306, 2307, 2307, 2309, 2312,
            2331, 2332, 2332, 2332, 2332, 2332, 2332, 2332, 2332, 2332, 2333, 2352, 2371,
            2390, 2392, 2411, 2430, 2443, 2462, 2465, 2484, 2487, 2506, 2511, 2530, 2535,
            2554, 2561, 2580, 2587, 2606, 2613, 2632, 2639, 2658, 2669, 2688, 2699, 2718,
            2732, 2751, 2766, 2785, 2801, 2820, 2837, 2837, 2838, 2841, 2841, 2842, 2842,
            2844, 2863, 2882, 2895, 2914, 2917, 2936, 2939, 2958, 2963, 2982, 2987, 3006,
            3013, 3032, 3039, 3058, 3065, 3084, 3091, 3110, 3121, 3140, 3151, 3170, 3184,
            3203, 3218, 3237, 3253, 3272, 3289, 3308, 3327, 3329, 3348, 3367, 3380, 3399,
            3402, 3421, 3424, 3443, 3448, 3467, 3472, 3491, 3498, 3517, 3524, 3543, 3550,
            3569, 3576, 3595, 3606, 3625, 3636, 3655, 3669, 3688, 3703, 3722, 3738, 3757,
            3774, 3774, 3774, 3774, 3774, 3775, 3775, 3826, 3827, 3859, 3860, 3860, 3879,
            3898, 3917, 3919, 3938, 3957, 3970, 3989, 3992, 4011, 4014, 4033, 4038, 4057,
            4062, 4081, 4088, 4107, 4114, 4133, 4140, 4159, 4166, 4185, 4196, 4215, 4226,
            4245, 4259, 4278, 4293, 4312, 4328, 4347, 4364, 4365, 4397, 4398, 4430, 4431,
            4450, 4452, 4484, 4485, 4504, 4506, 4538, 4539, 4558, 4560, 4592, 4624, 4625,
            4657, 4658, 4697, 4697, 4708, 4727, 4729, 4748, 4748, 4748, 4748, 4768, 4787,
            4788, 4789, 4821, 4821, 4821, 4822, 4822, 4823, 4823, 4842, 4843, 4844, 4844,
            4844, 4847, 4848, 4868, 4888, 4899, 4918, 4918, 4919, 4939, 4939, 4940, 4941,
            4941, 4941, 4941, 4941, 4941, 4942, 4945, 4945, 4945, 4946, 4946, 4946, 4946,
            4946, 4997, 4997, 4998, 4998, 5017, 5018, 5050, 5051, 5083, 5084, 5103, 5105,
            5137, 5138, 5157, 5159, 5191, 5192, 5211, 5213, 5245, 5246, 5285, 5305, 5324,
            5325, 5357, 5357, 5376, 5378, 5379, 5379, 5379, 5379, 5380, 5412, 5412, 5412,
            5412, 5412, 5413, 5445, 5445, 5445, 5446, 5446, 5446, 5449, 5450, 5450, 5472,
            5472, 5472,
        ],
        shift_term_folds: &[],
        shift_nonterm_data: &[
            2161049618, 2161082387, 2166194196, 2166226966, 2150957079, 2166292504,
            2147909657, 2150989854, 2151022623, 2151055392, 2150563875, 2150727718,
            2150760487, 2151252020, 2166325301, 2166390841, 2166423610, 2166489147,
            2150891544, 2147909657, 2147745815, 2147778620, 2147844157, 2147811351,
            2147876888, 2147909657, 2157183010, 2150957079, 2150989854, 2151022623,
            2151055392, 2151088161, 2150563875, 2150727718, 2150760487, 2151252020,
            2151317557, 2151972933, 2152071238, 2148630604, 2150039592, 2150072399,
            2150170704, 2160984145, 2161016914, 2149482496, 2149482497, 2149482498,
            2159837187, 2159837188, 2159837189, 2160951302, 2149482496, 2149482497,
            2149482498, 2149548035, 2149974020, 2149974021, 2150268934, 2150268935,
            2150268937, 2150400023, 2150432796, 2150465565, 2150531102, 2150563875,
            2150727718, 2150760487, 2150793281, 2151776322, 2149482496, 2149482497,
            2149482498, 2153250819, 2149482496, 2149482497, 2149482498, 2149548035,
            2149974020, 2149974021, 2150268934, 2150268935, 2150268937, 2149482496,
            2149482497, 2149482498, 2153218051, 2149482496, 2149482497, 2149482498,
            2153185283, 2149482496, 2149482497, 2149482498, 2149548035, 2149974020,
            2149974021, 2150268934, 2150268935, 2150268937, 2150400023, 2150432796,
            2151710749, 2150531102, 2150563875, 2150727718, 2150760487, 2150793281,
            2151776322, 2149482496, 2149482497, 2149482498, 2153152515, 2153152516,
            2149482496, 2149482497, 2149482498, 2153086979, 2153086980, 2149482496,
            2149482497, 2149482498, 2153054211, 2153054212, 2149482496, 2149482497,
            2149482498, 2153021443, 2153021444, 2149482496, 2149482497, 2149482498,
            2152988675, 2152988676, 2149482496, 2149482497, 2149482498, 2152955907,
            2152955908, 2149482496, 2149482497, 2149482498, 2149548035, 2149974020,
            2149974021, 2152300550, 2152300551, 2152333354, 2152431659, 2149941256,
            2149482496, 2149482497, 2149482498, 2149548035, 2149974020, 2149974021,
            2154725382, 2154725383, 2149482496, 2149482497, 2149482498, 2153283587,
            2153349124, 2153349125, 2158788614, 2158788615, 2158788617, 2150137896,
            2150203438, 2149482496, 2149482497, 2149482498, 2149548035, 2149974020,
            2149974021, 2150367238, 2150367239, 2149482496, 2149482497, 2149482498,
            2153119747, 2153119748, 2150629452, 2150400023, 2150432796, 2150531102,
            2150563875, 2150694949, 2150727718, 2150760487, 2150793281, 2150858818,
            2151120973, 2151186510, 2150400023, 2150826012, 2150531102, 2150563875,
            2150727718, 2150760487, 2157346840, 2147909657, 2157379620, 2157412425,
            2158624842, 2158723147, 2150400023, 2150432796, 2150531102, 2150563875,
            2151153701, 2150727718, 2150760487, 2150793281, 2150858818, 2150957079,
            2150989854, 2151022623, 2151284768, 2150563875, 2150727718, 2150760487,
            2157215768, 2147909657, 2157248538, 2151514139, 2151579682, 2151645248,
            2157281347, 2157314116, 2150957079, 2150891544, 2147909657, 2151907354,
            2151514139, 2150989854, 2151022623, 2151055392, 2151088161, 2151579682,
            2150563875, 2150727718, 2150760487, 2151252020, 2151317557, 2151645248,
            2151972933, 2152071238, 2147745815, 2147778620, 2151448637, 2147876888,
            2147909657, 2151481370, 2151514139, 2151579682, 2151612479, 2151645248,
            2151546914, 2149482496, 2149482497, 2149482498, 2155806723, 2155806724,
            2155806725, 2156920838, 2156953662, 2151481370, 2151514139, 2151579682,
            2152267839, 2151645248, 2150957079, 2151907354, 2151514139, 2150989854,
            2151022623, 2151055392, 2151088161, 2151579682, 2150563875, 2150727718,
            2150760487, 2151252020, 2151317557, 2151645248, 2151972933, 2152071238,
            2147745815, 2147778620, 2151874621, 2151481370, 2151514139, 2151579682,
            2151612479, 2151645248, 2150957079, 2150989854, 2151022623, 2151055392,
            2152038433, 2150563875, 2150727718, 2150760487, 2151252020, 2151317557,
            2152169543, 2152202312, 2149482496, 2149482497, 2149482498, 2149548035,
            2149974020, 2149974021, 2152398854, 2152398855, 2149482496, 2149482497,
            2149482498, 2152529923, 2152595460, 2152595461, 2152660998, 2152660999,
            2152661001, 2152562696, 2149482496, 2149482497, 2149482498, 2152529923,
            2152595460, 2152595461, 2154725382, 2154725383, 2149482496, 2149482497,
            2149482498, 2153283587, 2153349124, 2153349125, 2154758150, 2154758151,
            2154758153, 2149482496, 2149482497, 2149482498, 2152529923, 2152595460,
            2152595461, 2150367238, 2150367239, 2153316360, 2149482496, 2149482497,
            2149482498, 2153283587, 2153349124, 2153349125, 2154725382, 2154725383,
            2149482496, 2149482497, 2149482498, 2153283587, 2153349124, 2153349125,
            2153414662, 2153414663, 2153414665, 2149482496, 2149482497, 2149482498,
            2153283587, 2153349124, 2153349125, 2150367238, 2150367239, 2149482496,
            2149482497, 2149482498, 2153349123, 2153349124, 2153349125, 2153512966,
            2149482496, 2149482497, 2149482498, 2153578499, 2153578500, 2153578501,
            2149482496, 2149482497, 2149482498, 2153644035, 2153644036, 2153644037,
            2149482496, 2149482497, 2149482498, 2153709571, 2153709572, 2153709573,
            2149482496, 2149482497, 2149482498, 2153775107, 2153775108, 2153775109,
            2149482496, 2149482497, 2149482498, 2153840643, 2153840644, 2153840645,
            2149482496, 2149482497, 2149482498, 2153906179, 2153906180, 2153906181,
            2149482496, 2149482497, 2149482498, 2153971715, 2153971716, 2153971717,
            2149482496, 2149482497, 2149482498, 2154037251, 2154037252, 2154037253,
            2149482496, 2149482497, 2149482498, 2154102787, 2154102788, 2154102789,
            2149482496, 2149482497, 2149482498, 2154168323, 2154168324, 2154168325,
            2149482496, 2149482497, 2149482498, 2154233859, 2154233860, 2154233861,
            2149482496, 2149482497, 2149482498, 2154299395, 2154299396, 2154299397,
            2149482496, 2149482497, 2149482498, 2154364931, 2154364932, 2154364933,
            2149482496, 2149482497, 2149482498, 2154430467, 2154430468, 2154430469,
            2149482496, 2149482497, 2149482498, 2154496003, 2154496004, 2154496005,
            2149482496, 2149482497, 2149482498, 2154561539, 2154561540, 2154561541,
            2149482496, 2149482497, 2149482498, 2154627075, 2154627076, 2154627077,
            2149482496, 2149482497, 2149482498, 2154692611, 2154692612, 2154692613,
            2149482496, 2149482497, 2149482498, 2152595459, 2152595460, 2152595461,
            2153512966, 2149482496, 2149482497, 2149482498, 2154856451, 2154856452,
            2154856453, 2149482496, 2149482497, 2149482498, 2154921987, 2154921988,
            2154921989, 2149482496, 2149482497, 2149482498, 2154987523, 2154987524,
            2154987525, 2149482496, 2149482497, 2149482498, 2155053059, 2155053060,
            2155053061, 2149482496, 2149482497, 2149482498, 2155118595, 2155118596,
            2155118597, 2149482496, 2149482497, 2149482498, 2155184131, 2155184132,
            2155184133, 2149482496, 2149482497, 2149482498, 2155249667, 2155249668,
            2155249669, 2149482496, 2149482497, 2149482498, 2155315203, 2155315204,
            2155315205, 2149482496, 2149482497, 2149482498, 2155380739, 2155380740,
            2155380741, 2149482496, 2149482497, 2149482498, 2155446275, 2155446276,
            2155446277, 2149482496, 2149482497, 2149482498, 2155511811, 2155511812,
            2155511813, 2149482496, 2149482497, 2149482498, 2155577347, 2155577348,
            2155577349, 2149482496, 2149482497, 2149482498, 2155642883, 2155642884,
            2155642885, 2149482496, 2149482497, 2149482498, 2155708419, 2155708420,
            2155708421, 2149482496, 2149482497, 2149482498, 2155773955, 2155773956,
            2155773957, 2149482496, 2149482497, 2149482498, 2153283587, 2153349124,
            2153349125, 2155872262, 2155872263, 2155872265, 2149482496, 2149482497,
            2149482498, 2155806723, 2155806724, 2155806725, 2153512966, 2149482496,
            2149482497, 2149482498, 2155970563, 2155970564, 2155970565, 2149482496,
            2149482497, 2149482498, 2156036099, 2156036100, 2156036101, 2149482496,
            2149482497, 2149482498, 2156101635, 2156101636, 2156101637, 2149482496,
            2149482497, 2149482498, 2156167171, 2156167172, 2156167173, 2149482496,
            2149482497, 2149482498, 2156232707, 2156232708, 2156232709, 2149482496,
            2149482497, 2149482498, 2156298243, 2156298244, 2156298245, 2149482496,
            2149482497, 2149482498, 2156363779, 2156363780, 2156363781, 2149482496,
            2149482497, 2149482498, 2156429315, 2156429316, 2156429317, 2149482496,
            2149482497, 2149482498, 2156494851, 2156494852, 2156494853, 2149482496,
            2149482497, 2149482498, 2156560387, 2156560388, 2156560389, 2149482496,
            2149482497, 2149482498, 2156625923, 2156625924, 2156625925, 2149482496,
            2149482497, 2149482498, 2156691459, 2156691460, 2156691461, 2149482496,
            2149482497, 2149482498, 2156756995, 2156756996, 2156756997, 2149482496,
            2149482497, 2149482498, 2156822531, 2156822532, 2156822533, 2149482496,
            2149482497, 2149482498, 2156888067, 2156888068, 2156888069, 2147745815,
            2147778620, 2157051965, 2147876888, 2147909657, 2151481370, 2151514139,
            2151579682, 2151612479, 2151645248, 2149482496, 2149482497, 2149482498,
            2155806723, 2155806724, 2155806725, 2156920838, 2157117502, 2149482496,
            2149482497, 2149482498, 2157477891, 2157477892, 2157477893, 2158592006,
            2149482496, 2149482497, 2149482498, 2153283587, 2153349124, 2153349125,
            2157543430, 2157543431, 2157543433, 2149482496, 2149482497, 2149482498,
            2157477891, 2157477892, 2157477893, 2153512966, 2149482496, 2149482497,
            2149482498, 2157641731, 2157641732, 2157641733, 2149482496, 2149482497,
            2149482498, 2157707267, 2157707268, 2157707269, 2149482496, 2149482497,
            2149482498, 2157772803, 2157772804, 2157772805, 2149482496, 2149482497,
            2149482498, 2157838339, 2157838340, 2157838341, 2149482496, 2149482497,
            2149482498, 2157903875, 2157903876, 2157903877, 2149482496, 2149482497,
            2149482498, 2157969411, 2157969412, 2157969413, 2149482496, 2149482497,
            2149482498, 2158034947, 2158034948, 2158034949, 2149482496, 2149482497,
            2149482498, 2158100483, 2158100484, 2158100485, 2149482496, 2149482497,
            2149482498, 2158166019, 2158166020, 2158166021, 2149482496, 2149482497,
            2149482498, 2158231555, 2158231556, 2158231557, 2149482496, 2149482497,
            2149482498, 2158297091, 2158297092, 2158297093, 2149482496, 2149482497,
            2149482498, 2158362627, 2158362628, 2158362629, 2149482496, 2149482497,
            2149482498, 2158428163, 2158428164, 2158428165, 2149482496, 2149482497,
            2149482498, 2158493699, 2158493700, 2158493701, 2149482496, 2149482497,
            2149482498, 2158559235, 2158559236, 2158559237, 2157346840, 2147909657,
            2158690340, 2157412425, 2149482496, 2149482497, 2149482498, 2149974019,
            2149974020, 2149974021, 2153512966, 2149482496, 2149482497, 2149482498,
            2158886915, 2158886916, 2158886917, 2149482496, 2149482497, 2149482498,
            2158952451, 2158952452, 2158952453, 2149482496, 2149482497, 2149482498,
            2159017987, 2159017988, 2159017989, 2149482496, 2149482497, 2149482498,
            2159083523, 2159083524, 2159083525, 2149482496, 2149482497, 2149482498,
            2159149059, 2159149060, 2159149061, 2149482496, 2149482497, 2149482498,
            2159214595, 2159214596, 2159214597, 2149482496, 2149482497, 2149482498,
            2159280131, 2159280132, 2159280133, 2149482496, 2149482497, 2149482498,
            2159345667, 2159345668, 2159345669, 2149482496, 2149482497, 2149482498,
            2159411203, 2159411204, 2159411205, 2149482496, 2149482497, 2149482498,
            2159476739, 2159476740, 2159476741, 2149482496, 2149482497, 2149482498,
            2159542275, 2159542276, 2159542277, 2149482496, 2149482497, 2149482498,
            2159607811, 2159607812, 2159607813, 2149482496, 2149482497, 2149482498,
            2159673347, 2159673348, 2159673349, 2149482496, 2149482497, 2149482498,
            2159738883, 2159738884, 2159738885, 2149482496, 2149482497, 2149482498,
            2159804419, 2159804420, 2159804421, 2149482496, 2149482497, 2149482498,
            2153283587, 2153349124, 2153349125, 2159902726, 2159902727, 2159902729,
            2149482496, 2149482497, 2149482498, 2159837187, 2159837188, 2159837189,
            2153512966, 2149482496, 2149482497, 2149482498, 2160001027, 2160001028,
            2160001029, 2149482496, 2149482497, 2149482498, 2160066563, 2160066564,
            2160066565, 2149482496, 2149482497, 2149482498, 2160132099, 2160132100,
            2160132101, 2149482496, 2149482497, 2149482498, 2160197635, 2160197636,
            2160197637, 2149482496, 2149482497, 2149482498, 2160263171, 2160263172,
            2160263173, 2149482496, 2149482497, 2149482498, 2160328707, 2160328708,
            2160328709, 2149482496, 2149482497, 2149482498, 2160394243, 2160394244,
            2160394245, 2149482496, 2149482497, 2149482498, 2160459779, 2160459780,
            2160459781, 2149482496, 2149482497, 2149482498, 2160525315, 2160525316,
            2160525317, 2149482496, 2149482497, 2149482498, 2160590851, 2160590852,
            2160590853, 2149482496, 2149482497, 2149482498, 2160656387, 2160656388,
            2160656389, 2149482496, 2149482497, 2149482498, 2160721923, 2160721924,
            2160721925, 2149482496, 2149482497, 2149482498, 2160787459, 2160787460,
            2160787461, 2149482496, 2149482497, 2149482498, 2160852995, 2160852996,
            2160852997, 2149482496, 2149482497, 2149482498, 2160918531, 2160918532,
            2160918533, 2166161421, 2161147916, 2149482496, 2149482497, 2149482498,
            2163179523, 2157477892, 2157477893, 2163245062, 2163245063, 2163245065,
            2164719627, 2164719629, 2164719630, 2164719631, 2164719632, 2164719633,
            2164686866, 2164719637, 2150957079, 2150989854, 2151022623, 2151055392,
            2150563875, 2150727718, 2150760487, 2164752431, 2164785200, 2164850737,
            2151252020, 2163933237, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163245062, 2163245063, 2163245065, 2166063115,
            2166063117, 2166063118, 2166063119, 2166063120, 2166063121, 2166063125,
            2149482496, 2149482497, 2149482498, 2161344515, 2161344516, 2161344517,
            2162458630, 2149482496, 2149482497, 2149482498, 2153283587, 2153349124,
            2153349125, 2161410054, 2161410055, 2161410057, 2149482496, 2149482497,
            2149482498, 2161344515, 2161344516, 2161344517, 2153512966, 2149482496,
            2149482497, 2149482498, 2161508355, 2161508356, 2161508357, 2149482496,
            2149482497, 2149482498, 2161573891, 2161573892, 2161573893, 2149482496,
            2149482497, 2149482498, 2161639427, 2161639428, 2161639429, 2149482496,
            2149482497, 2149482498, 2161704963, 2161704964, 2161704965, 2149482496,
            2149482497, 2149482498, 2161770499, 2161770500, 2161770501, 2149482496,
            2149482497, 2149482498, 2161836035, 2161836036, 2161836037, 2149482496,
            2149482497, 2149482498, 2161901571, 2161901572, 2161901573, 2149482496,
            2149482497, 2149482498, 2161967107, 2161967108, 2161967109, 2149482496,
            2149482497, 2149482498, 2162032643, 2162032644, 2162032645, 2149482496,
            2149482497, 2149482498, 2162098179, 2162098180, 2162098181, 2149482496,
            2149482497, 2149482498, 2162163715, 2162163716, 2162163717, 2149482496,
            2149482497, 2149482498, 2162229251, 2162229252, 2162229253, 2149482496,
            2149482497, 2149482498, 2162294787, 2162294788, 2162294789, 2149482496,
            2149482497, 2149482498, 2162360323, 2162360324, 2162360325, 2149482496,
            2149482497, 2149482498, 2162425859, 2162425860, 2162425861, 2149482496,
            2149482497, 2149482498, 2163179523, 2157477892, 2157477893, 2163245062,
            2163245063, 2163245065, 2166030347, 2166030349, 2166030350, 2166030351,
            2166030352, 2166030353, 2166030357, 2149482496, 2149482497, 2149482498,
            2163179523, 2157477892, 2157477893, 2163245062, 2163245063, 2163245065,
            2165997579, 2165997581, 2165997582, 2165997583, 2165997584, 2165997585,
            2165997589, 2149482496, 2149482497, 2149482498, 2149548035, 2149974020,
            2149974021, 2162655238, 2162655239, 2162655241, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2163245062, 2163245063,
            2163245065, 2166095883, 2166095885, 2166095886, 2166095887, 2166095888,
            2166095889, 2166095893, 2149482496, 2149482497, 2149482498, 2149548035,
            2149974020, 2149974021, 2162786310, 2162786311, 2162786313, 2149482496,
            2149482497, 2149482498, 2163179523, 2157477892, 2157477893, 2163245062,
            2163245063, 2163245065, 2165866507, 2165866509, 2165866510, 2165866511,
            2165866512, 2165866513, 2165866517, 2149482496, 2149482497, 2149482498,
            2149548035, 2149974020, 2149974021, 2162917382, 2162917383, 2162917385,
            2149482496, 2149482497, 2149482498, 2163179523, 2157477892, 2157477893,
            2163245062, 2163245063, 2163245065, 2165833739, 2165833741, 2165833742,
            2165833743, 2165833744, 2165833745, 2165833749, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2163245062, 2163245063,
            2163245065, 2165669899, 2165669901, 2165669902, 2165669903, 2165669904,
            2165669905, 2165669909, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163245062, 2163245063, 2163245065, 2166063115,
            2166063117, 2166063118, 2166063119, 2166063120, 2166063121, 2166063125,
            2149482496, 2149482497, 2149482498, 2163179523, 2157477892, 2157477893,
            2163245062, 2163245063, 2163245065, 2163343374, 2163376146, 2150957079,
            2150989854, 2151022623, 2151055392, 2150563875, 2150727718, 2150760487,
            2163408946, 2151252020, 2163933237, 2163212296, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2154725382, 2154725383,
            2149482496, 2149482497, 2149482498, 2163179523, 2157477892, 2157477893,
            2150367238, 2150367239, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163245062, 2163245063, 2163245065, 2163441678,
            2149482496, 2149482497, 2149482498, 2149548035, 2149974020, 2149974021,
            2163474438, 2163474439, 2163474441, 2163507251, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2163245062, 2163245063,
            2163245065, 2163900427, 2163900429, 2163900430, 2163900431, 2163900432,
            2163900433, 2163900437, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163802118, 2163802119, 2163802121, 2163834931,
            2163965976, 2147909657, 2164457513, 2164490294, 2164588599, 2164621368,
            2164392019, 2164424788, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2164359174, 2164359175, 2164359178, 2149482496,
            2149482497, 2149482498, 2164064259, 2159837188, 2159837189, 2164129798,
            2164129799, 2164129802, 2164162604, 2164260909, 2164097032, 2149482496,
            2149482497, 2149482498, 2164064259, 2159837188, 2159837189, 2154725382,
            2154725383, 2149482496, 2149482497, 2149482498, 2164064259, 2159837188,
            2159837189, 2164228102, 2164228103, 2164228106, 2164293678, 2163965976,
            2147909657, 2164555817, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163245062, 2163245063, 2163245065, 2164719627,
            2164719629, 2164719630, 2164719631, 2164719632, 2164719633, 2164686866,
            2164719637, 2150957079, 2150989854, 2151022623, 2151055392, 2150563875,
            2150727718, 2150760487, 2164817967, 2151252020, 2163933237, 2149482496,
            2149482497, 2149482498, 2161344515, 2161344516, 2161344517, 2164948998,
            2149482496, 2149482497, 2149482498, 2163179523, 2157477892, 2157477893,
            2163245062, 2163245063, 2163245065, 2166030347, 2166030349, 2166030350,
            2166030351, 2166030352, 2166030353, 2166030357, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2163245062, 2163245063,
            2163245065, 2165997579, 2165997581, 2165997582, 2165997583, 2165997584,
            2165997585, 2165997589, 2149482496, 2149482497, 2149482498, 2149548035,
            2149974020, 2149974021, 2165145606, 2165145607, 2165145609, 2149482496,
            2149482497, 2149482498, 2163179523, 2157477892, 2157477893, 2163245062,
            2163245063, 2163245065, 2165899275, 2165899277, 2165899278, 2165899279,
            2165899280, 2165899281, 2165899285, 2149482496, 2149482497, 2149482498,
            2149548035, 2149974020, 2149974021, 2165276678, 2165276679, 2165276681,
            2149482496, 2149482497, 2149482498, 2163179523, 2157477892, 2157477893,
            2163245062, 2163245063, 2163245065, 2165866507, 2165866509, 2165866510,
            2165866511, 2165866512, 2165866513, 2165866517, 2149482496, 2149482497,
            2149482498, 2149548035, 2149974020, 2149974021, 2165407750, 2165407751,
            2165407753, 2149482496, 2149482497, 2149482498, 2163179523, 2157477892,
            2157477893, 2163245062, 2163245063, 2163245065, 2165833739, 2165833741,
            2165833742, 2165833743, 2165833744, 2165833745, 2165833749, 2149482496,
            2149482497, 2149482498, 2163179523, 2157477892, 2157477893, 2163245062,
            2163245063, 2163245065, 2163343374, 2163376146, 2150957079, 2150989854,
            2151022623, 2151055392, 2150563875, 2150727718, 2150760487, 2165538866,
            2151252020, 2163933237, 2149482496, 2149482497, 2149482498, 2163179523,
            2157477892, 2157477893, 2163245062, 2163245063, 2163245065, 2165571598,
            2149482496, 2149482497, 2149482498, 2149548035, 2149974020, 2149974021,
            2163474438, 2163474439, 2163474441, 2165604403, 2149482496, 2149482497,
            2149482498, 2163179523, 2157477892, 2157477893, 2163245062, 2163245063,
            2163245065, 2163900427, 2163900429, 2163900430, 2163900431, 2163900432,
            2163900433, 2163900437, 2149482496, 2149482497, 2149482498, 2149548035,
            2149974020, 2149974021, 2165735430, 2165735431, 2165735433, 2149482496,
            2149482497, 2149482498, 2163179523, 2157477892, 2157477893, 2163245062,
            2163245063, 2163245065, 2165964811, 2165964813, 2165964814, 2165964815,
            2165964816, 2165964817, 2165964821, 2149482496, 2149482497, 2149482498,
            2163179523, 2157477892, 2157477893, 2163245062, 2163245063, 2163245065,
            2165964811, 2165964813, 2165964814, 2165964815, 2165964816, 2165964817,
            2165964821, 2166358040, 2147909657, 2164457513, 2164490294, 2164588599,
            2164621368, 2164392019, 2164424788, 2161049618, 2161082387, 2166194196,
            2150957079, 2166292504, 2147909657, 2150989854, 2151022623, 2151055392,
            2150563875, 2150727718, 2150760487, 2151252020, 2166325301, 2166456377,
        ],
        shift_nonterm_offsets: &[
            0, 0, 18, 18, 20, 20, 23, 23, 23, 23, 24, 24, 26, 26, 27, 39, 39, 39, 39, 39,
            39, 39, 39, 39, 39, 39, 39, 39, 39, 39, 39, 39, 39, 39, 40, 40, 40, 43, 45,
            52, 52, 70, 70, 70, 70, 70, 70, 70, 70, 70, 70, 74, 83, 87, 91, 109, 114,
            119, 124, 129, 134, 139, 139, 149, 150, 150, 150, 150, 150, 150, 150, 150,
            150, 150, 150, 150, 158, 158, 167, 167, 167, 168, 168, 169, 169, 169, 169,
            169, 177, 177, 177, 177, 177, 182, 182, 183, 183, 183, 194, 194, 194, 194,
            200, 200, 206, 206, 206, 206, 206, 206, 206, 206, 215, 215, 215, 215, 222,
            222, 230, 248, 248, 251, 258, 258, 259, 259, 259, 259, 259, 267, 267, 267,
            272, 288, 291, 296, 296, 296, 296, 306, 306, 308, 308, 308, 308, 308, 308,
            308, 308, 308, 316, 316, 316, 316, 325, 326, 334, 334, 343, 343, 343, 351,
            351, 351, 351, 351, 351, 351, 351, 351, 351, 351, 351, 351, 351, 351, 351,
            351, 352, 360, 360, 369, 369, 377, 384, 384, 390, 390, 396, 396, 402, 402,
            408, 408, 414, 414, 420, 420, 426, 426, 432, 432, 438, 438, 444, 444, 450,
            450, 456, 456, 462, 462, 468, 468, 474, 474, 480, 480, 486, 486, 492, 492,
            492, 492, 499, 505, 505, 511, 511, 517, 517, 523, 523, 529, 529, 535, 535,
            541, 541, 547, 547, 553, 553, 559, 559, 565, 565, 571, 571, 577, 577, 583,
            583, 589, 589, 589, 598, 598, 605, 611, 611, 617, 617, 623, 623, 629, 629,
            635, 635, 641, 641, 647, 647, 653, 653, 659, 659, 665, 665, 671, 671, 677,
            677, 683, 683, 689, 689, 695, 695, 695, 695, 695, 698, 705, 713, 713, 713,
            713, 713, 713, 713, 713, 713, 713, 713, 720, 720, 729, 729, 736, 742, 742,
            748, 748, 754, 754, 760, 760, 766, 766, 772, 772, 778, 778, 784, 784, 790,
            790, 796, 796, 802, 802, 808, 808, 814, 814, 820, 820, 826, 826, 826, 826,
            830, 830, 830, 830, 830, 837, 843, 843, 849, 849, 855, 855, 861, 861, 867,
            867, 873, 873, 879, 879, 885, 885, 891, 891, 897, 897, 903, 903, 909, 909,
            915, 915, 921, 921, 927, 927, 927, 936, 936, 943, 949, 949, 955, 955, 961,
            961, 967, 967, 973, 973, 979, 979, 985, 985, 991, 991, 997, 997, 1003, 1003,
            1009, 1009, 1015, 1015, 1021, 1021, 1027, 1027, 1033, 1033, 1033, 1033, 1033,
            1033, 1034, 1035, 1064, 1064, 1080, 1080, 1080, 1087, 1087, 1096, 1096, 1103,
            1109, 1109, 1115, 1115, 1121, 1121, 1127, 1127, 1133, 1133, 1139, 1139, 1145,
            1145, 1151, 1151, 1157, 1157, 1163, 1163, 1169, 1169, 1175, 1175, 1181, 1181,
            1187, 1187, 1193, 1193, 1193, 1209, 1209, 1225, 1225, 1234, 1234, 1250, 1250,
            1259, 1259, 1275, 1275, 1284, 1284, 1300, 1316, 1316, 1332, 1332, 1353, 1353,
            1354, 1362, 1362, 1370, 1370, 1370, 1370, 1380, 1390, 1390, 1390, 1406, 1406,
            1406, 1406, 1406, 1406, 1406, 1416, 1416, 1416, 1416, 1416, 1422, 1424, 1433,
            1444, 1445, 1453, 1453, 1453, 1462, 1462, 1463, 1463, 1463, 1463, 1463, 1463,
            1463, 1463, 1466, 1466, 1466, 1466, 1466, 1466, 1466, 1466, 1493, 1493, 1493,
            1493, 1500, 1500, 1516, 1516, 1532, 1532, 1541, 1541, 1557, 1557, 1566, 1566,
            1582, 1582, 1591, 1591, 1607, 1607, 1628, 1638, 1648, 1648, 1664, 1664, 1673,
            1673, 1673, 1673, 1673, 1673, 1673, 1689, 1689, 1689, 1689, 1689, 1689, 1705,
            1705, 1705, 1705, 1705, 1705, 1711, 1713, 1713, 1728, 1728, 1728,
        ],
        reduce_data: &[
            89, 1, 180, 0, 1, 123, 1, 2, 101, 123, 11, 1, 101, 13, 1, 101, 16, 1, 123,
            30, 1, 123, 68, 1, 123, 69, 1, 123, 70, 1, 123, 71, 1, 123, 72, 1, 123, 73,
            1, 123, 74, 1, 123, 75, 1, 123, 76, 1, 123, 77, 1, 123, 78, 1, 123, 79, 1,
            123, 80, 1, 123, 81, 1, 123, 82, 1, 123, 83, 1, 123, 84, 1, 123, 85, 1, 123,
            86, 1, 123, 1, 1, 101, 2, 1, 101, 11, 1, 101, 13, 1, 101, 15, 1, 101, 16, 1,
            101, 19, 1, 101, 45, 1, 101, 0, 1, 184, 1, 1, 184, 30, 1, 184, 0, 1, 97, 1,
            1, 97, 2, 1, 97, 11, 1, 97, 15, 1, 97, 16, 1, 97, 19, 1, 97, 30, 1, 97, 68,
            1, 97, 69, 1, 97, 70, 1, 97, 71, 1, 97, 72, 1, 97, 73, 1, 97, 74, 1, 97, 75,
            1, 97, 76, 1, 97, 77, 1, 97, 78, 1, 97, 79, 1, 97, 80, 1, 97, 81, 1, 97, 82,
            1, 97, 83, 1, 97, 84, 1, 97, 85, 1, 97, 86, 1, 97, 0, 1, 98, 1, 1, 98, 2, 1,
            98, 11, 1, 98, 15, 1, 98, 16, 1, 98, 19, 1, 98, 30, 1, 98, 68, 1, 98, 69, 1,
            98, 70, 1, 98, 71, 1, 98, 72, 1, 98, 73, 1, 98, 74, 1, 98, 75, 1, 98, 76, 1,
            98, 77, 1, 98, 78, 1, 98, 79, 1, 98, 80, 1, 98, 81, 1, 98, 82, 1, 98, 83, 1,
            98, 84, 1, 98, 85, 1, 98, 86, 1, 98, 0, 1, 181, 1, 1, 181, 2, 1, 181, 11, 1,
            181, 15, 1, 181, 30, 1, 181, 73, 1, 181, 74, 1, 181, 0, 1, 183, 1, 1, 183, 2,
            1, 183, 11, 1, 183, 15, 1, 183, 30, 1, 183, 0, 1, 182, 1, 1, 182, 2, 1, 182,
            11, 1, 182, 15, 1, 182, 30, 1, 182, 73, 1, 182, 74, 1, 182, 2, 1, 100, 13, 1,
            100, 15, 1, 100, 16, 1, 100, 19, 1, 100, 45, 1, 100, 2, 1, 99, 13, 1, 99, 15,
            1, 99, 16, 1, 99, 19, 1, 99, 45, 1, 99, 0, 1, 123, 1, 1, 123, 2, 1, 123, 11,
            1, 123, 15, 1, 123, 16, 1, 123, 19, 1, 123, 30, 1, 123, 68, 1, 123, 69, 1,
            123, 70, 1, 123, 71, 1, 123, 72, 1, 123, 73, 1, 123, 74, 1, 123, 75, 1, 123,
            76, 1, 123, 77, 1, 123, 78, 1, 123, 79, 1, 123, 80, 1, 123, 81, 1, 123, 82,
            1, 123, 83, 1, 123, 84, 1, 123, 85, 1, 123, 86, 1, 123, 1, 1, 135, 2, 1, 135,
            11, 1, 135, 13, 1, 135, 15, 1, 135, 16, 1, 135, 19, 1, 135, 45, 1, 135, 0, 1,
            126, 1, 1, 126, 2, 1, 126, 11, 1, 126, 15, 1, 126, 16, 1, 126, 30, 1, 126,
            68, 1, 126, 69, 1, 126, 70, 1, 126, 71, 1, 126, 72, 1, 126, 73, 1, 126, 74,
            1, 126, 75, 1, 126, 76, 1, 126, 77, 1, 126, 78, 1, 126, 79, 1, 126, 80, 1,
            126, 81, 1, 126, 82, 1, 126, 83, 1, 126, 84, 1, 126, 85, 1, 126, 86, 1, 126,
            0, 1, 127, 1, 1, 127, 2, 1, 127, 11, 1, 127, 15, 1, 127, 16, 1, 127, 30, 1,
            127, 68, 1, 127, 69, 1, 127, 70, 1, 127, 71, 1, 127, 72, 1, 127, 73, 1, 127,
            74, 1, 127, 75, 1, 127, 76, 1, 127, 77, 1, 127, 78, 1, 127, 79, 1, 127, 80,
            1, 127, 81, 1, 127, 82, 1, 127, 83, 1, 127, 84, 1, 127, 85, 1, 127, 86, 1,
            127, 0, 1, 128, 1, 1, 128, 2, 1, 128, 11, 1, 128, 15, 1, 128, 16, 1, 128, 30,
            1, 128, 68, 1, 128, 69, 1, 128, 70, 1, 128, 71, 1, 128, 72, 1, 128, 73, 1,
            128, 74, 1, 128, 75, 1, 128, 76, 1, 128, 77, 1, 128, 78, 1, 128, 79, 1, 128,
            80, 1, 128, 81, 1, 128, 82, 1, 128, 83, 1, 128, 84, 1, 128, 85, 1, 128, 86,
            1, 128, 0, 1, 129, 1, 1, 129, 2, 1, 129, 11, 1, 129, 15, 1, 129, 16, 1, 129,
            30, 1, 129, 68, 1, 129, 69, 1, 129, 70, 1, 129, 71, 1, 129, 72, 1, 129, 73,
            1, 129, 74, 1, 129, 75, 1, 129, 76, 1, 129, 77, 1, 129, 78, 1, 129, 79, 1,
            129, 80, 1, 129, 81, 1, 129, 82, 1, 129, 83, 1, 129, 84, 1, 129, 85, 1, 129,
            86, 1, 129, 0, 1, 130, 1, 1, 130, 2, 1, 130, 11, 1, 130, 15, 1, 130, 16, 1,
            130, 30, 1, 130, 68, 1, 130, 69, 1, 130, 70, 1, 130, 71, 1, 130, 72, 1, 130,
            73, 1, 130, 74, 1, 130, 75, 1, 130, 76, 1, 130, 77, 1, 130, 78, 1, 130, 79,
            1, 130, 80, 1, 130, 81, 1, 130, 82, 1, 130, 83, 1, 130, 84, 1, 130, 85, 1,
            130, 86, 1, 130, 0, 1, 114, 1, 1, 114, 2, 1, 114, 11, 1, 114, 15, 1, 114, 16,
            1, 114, 19, 1, 114, 30, 1, 114, 68, 1, 114, 69, 1, 114, 70, 1, 114, 71, 1,
            114, 72, 1, 114, 73, 1, 114, 74, 1, 114, 75, 1, 114, 76, 1, 114, 77, 1, 114,
            78, 1, 114, 79, 1, 114, 80, 1, 114, 81, 1, 114, 82, 1, 114, 83, 1, 114, 84,
            1, 114, 85, 1, 114, 86, 1, 114, 0, 1, 115, 1, 1, 115, 2, 1, 115, 11, 1, 115,
            15, 1, 115, 16, 1, 115, 19, 1, 115, 30, 1, 115, 68, 1, 115, 69, 1, 115, 70,
            1, 115, 71, 1, 115, 72, 1, 115, 73, 1, 115, 74, 1, 115, 75, 1, 115, 76, 1,
            115, 77, 1, 115, 78, 1, 115, 79, 1, 115, 80, 1, 115, 81, 1, 115, 82, 1, 115,
            83, 1, 115, 84, 1, 115, 85, 1, 115, 86, 1, 115, 0, 1, 116, 1, 1, 116, 2, 1,
            116, 11, 1, 116, 15, 1, 116, 16, 1, 116, 19, 1, 116, 30, 1, 116, 68, 1, 116,
            69, 1, 116, 70, 1, 116, 71, 1, 116, 72, 1, 116, 73, 1, 116, 74, 1, 116, 75,
            1, 116, 76, 1, 116, 77, 1, 116, 78, 1, 116, 79, 1, 116, 80, 1, 116, 81, 1,
            116, 82, 1, 116, 83, 1, 116, 84, 1, 116, 85, 1, 116, 86, 1, 116, 0, 1, 117,
            1, 1, 117, 2, 1, 117, 11, 1, 117, 15, 1, 117, 16, 1, 117, 19, 1, 117, 30, 1,
            117, 68, 1, 117, 69, 1, 117, 70, 1, 117, 71, 1, 117, 72, 1, 117, 73, 1, 117,
            74, 1, 117, 75, 1, 117, 76, 1, 117, 77, 1, 117, 78, 1, 117, 79, 1, 117, 80,
            1, 117, 81, 1, 117, 82, 1, 117, 83, 1, 117, 84, 1, 117, 85, 1, 117, 86, 1,
            117, 0, 1, 118, 1, 1, 118, 2, 1, 118, 11, 1, 118, 15, 1, 118, 16, 1, 118, 19,
            1, 118, 30, 1, 118, 68, 1, 118, 69, 1, 118, 70, 1, 118, 71, 1, 118, 72, 1,
            118, 73, 1, 118, 74, 1, 118, 75, 1, 118, 76, 1, 118, 77, 1, 118, 78, 1, 118,
            79, 1, 118, 80, 1, 118, 81, 1, 118, 82, 1, 118, 83, 1, 118, 84, 1, 118, 85,
            1, 118, 86, 1, 118, 0, 1, 119, 1, 1, 119, 2, 1, 119, 11, 1, 119, 15, 1, 119,
            16, 1, 119, 19, 1, 119, 30, 1, 119, 68, 1, 119, 69, 1, 119, 70, 1, 119, 71,
            1, 119, 72, 1, 119, 73, 1, 119, 74, 1, 119, 75, 1, 119, 76, 1, 119, 77, 1,
            119, 78, 1, 119, 79, 1, 119, 80, 1, 119, 81, 1, 119, 82, 1, 119, 83, 1, 119,
            84, 1, 119, 85, 1, 119, 86, 1, 119, 0, 1, 120, 1, 1, 120, 2, 1, 120, 11, 1,
            120, 15, 1, 120, 16, 1, 120, 19, 1, 120, 30, 1, 120, 68, 1, 120, 69, 1, 120,
            70, 1, 120, 71, 1, 120, 72, 1, 120, 73, 1, 120, 74, 1, 120, 75, 1, 120, 76,
            1, 120, 77, 1, 120, 78, 1, 120, 79, 1, 120, 80, 1, 120, 81, 1, 120, 82, 1,
            120, 83, 1, 120, 84, 1, 120, 85, 1, 120, 86, 1, 120, 0, 1, 121, 1, 1, 121, 2,
            1, 121, 11, 1, 121, 15, 1, 121, 16, 1, 121, 19, 1, 121, 30, 1, 121, 68, 1,
            121, 69, 1, 121, 70, 1, 121, 71, 1, 121, 72, 1, 121, 73, 1, 121, 74, 1, 121,
            75, 1, 121, 76, 1, 121, 77, 1, 121, 78, 1, 121, 79, 1, 121, 80, 1, 121, 81,
            1, 121, 82, 1, 121, 83, 1, 121, 84, 1, 121, 85, 1, 121, 86, 1, 121, 0, 1,
            122, 1, 1, 122, 2, 1, 122, 11, 1, 122, 15, 1, 122, 16, 1, 122, 19, 1, 122,
            30, 1, 122, 68, 1, 122, 69, 1, 122, 70, 1, 122, 71, 1, 122, 72, 1, 122, 73,
            1, 122, 74, 1, 122, 75, 1, 122, 76, 1, 122, 77, 1, 122, 78, 1, 122, 79, 1,
            122, 80, 1, 122, 81, 1, 122, 82, 1, 122, 83, 1, 122, 84, 1, 122, 85, 1, 122,
            86, 1, 122, 0, 1, 137, 13, 1, 137, 0, 1, 138, 13, 1, 138, 13, 1, 210, 0, 1,
            145, 1, 1, 145, 2, 1, 145, 11, 1, 145, 13, 1, 209, 15, 1, 145, 16, 1, 145,
            19, 1, 145, 30, 1, 145, 68, 1, 145, 69, 1, 145, 70, 1, 145, 71, 1, 145, 72,
            1, 145, 73, 1, 145, 74, 1, 145, 75, 1, 145, 76, 1, 145, 77, 1, 145, 78, 1,
            145, 79, 1, 145, 80, 1, 145, 81, 1, 145, 82, 1, 145, 83, 1, 145, 84, 1, 145,
            85, 1, 145, 86, 1, 145, 14, 1, 220, 15, 1, 220, 1, 1, 7, 2, 1, 7, 11, 1, 7,
            12, 1, 7, 14, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1, 7, 19, 1, 7, 20, 1, 7, 21, 1,
            7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30, 1, 7, 31, 1, 7, 32,
            1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7,
            40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1,
            7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55,
            1, 7, 0, 1, 123, 1, 2, 7, 123, 2, 2, 7, 123, 11, 2, 7, 123, 15, 1, 7, 18, 1,
            7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30,
            2, 7, 123, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1,
            7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45,
            1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7,
            53, 1, 7, 54, 1, 7, 55, 1, 7, 73, 1, 123, 74, 1, 123, 75, 1, 123, 76, 1, 123,
            77, 1, 123, 78, 1, 123, 79, 1, 123, 80, 1, 123, 81, 1, 123, 82, 1, 123, 83,
            1, 123, 84, 1, 123, 85, 1, 123, 86, 1, 123, 1, 1, 9, 2, 1, 9, 11, 1, 9, 12,
            1, 9, 14, 1, 9, 15, 1, 9, 16, 1, 9, 18, 1, 9, 19, 1, 9, 20, 1, 9, 21, 1, 9,
            22, 1, 9, 23, 1, 9, 25, 1, 9, 28, 1, 9, 29, 1, 9, 30, 1, 9, 31, 1, 9, 32, 1,
            9, 33, 1, 9, 34, 1, 9, 35, 1, 9, 36, 1, 9, 37, 1, 9, 38, 1, 9, 39, 1, 9, 40,
            1, 9, 41, 1, 9, 42, 1, 9, 43, 1, 9, 44, 1, 9, 45, 1, 9, 46, 1, 9, 47, 1, 9,
            48, 1, 9, 49, 1, 9, 50, 1, 9, 51, 1, 9, 52, 1, 9, 53, 1, 9, 54, 1, 9, 55, 1,
            9, 1, 1, 0, 2, 1, 0, 11, 1, 0, 12, 1, 0, 14, 1, 0, 15, 1, 0, 16, 1, 0, 18, 1,
            0, 19, 1, 0, 20, 1, 0, 21, 1, 0, 22, 1, 0, 23, 1, 0, 25, 1, 0, 28, 1, 0, 29,
            1, 0, 30, 1, 0, 31, 1, 0, 32, 1, 0, 33, 1, 0, 34, 1, 0, 35, 1, 0, 36, 1, 0,
            37, 1, 0, 38, 1, 0, 39, 1, 0, 40, 1, 0, 41, 1, 0, 42, 1, 0, 43, 1, 0, 44, 1,
            0, 45, 1, 0, 46, 1, 0, 47, 1, 0, 48, 1, 0, 49, 1, 0, 50, 1, 0, 51, 1, 0, 52,
            1, 0, 53, 1, 0, 54, 1, 0, 55, 1, 0, 1, 1, 1, 2, 1, 1, 11, 1, 1, 12, 1, 1, 14,
            1, 1, 15, 1, 1, 16, 1, 1, 18, 1, 1, 19, 1, 1, 20, 1, 1, 21, 1, 1, 22, 1, 1,
            23, 1, 1, 25, 1, 1, 28, 1, 1, 29, 1, 1, 30, 1, 1, 31, 1, 1, 32, 1, 1, 33, 1,
            1, 34, 1, 1, 35, 1, 1, 36, 1, 1, 37, 1, 1, 38, 1, 1, 39, 1, 1, 40, 1, 1, 41,
            1, 1, 42, 1, 1, 43, 1, 1, 44, 1, 1, 45, 1, 1, 46, 1, 1, 47, 1, 1, 48, 1, 1,
            49, 1, 1, 50, 1, 1, 51, 1, 1, 52, 1, 1, 53, 1, 1, 54, 1, 1, 55, 1, 1, 1, 1,
            2, 2, 1, 2, 11, 1, 2, 12, 1, 2, 14, 1, 2, 15, 1, 2, 16, 1, 2, 18, 1, 2, 19,
            1, 2, 20, 1, 2, 21, 1, 2, 22, 1, 2, 23, 1, 2, 25, 1, 2, 28, 1, 2, 29, 1, 2,
            30, 1, 2, 31, 1, 2, 32, 1, 2, 33, 1, 2, 34, 1, 2, 35, 1, 2, 36, 1, 2, 37, 1,
            2, 38, 1, 2, 39, 1, 2, 40, 1, 2, 41, 1, 2, 42, 1, 2, 43, 1, 2, 44, 1, 2, 45,
            1, 2, 46, 1, 2, 47, 1, 2, 48, 1, 2, 49, 1, 2, 50, 1, 2, 51, 1, 2, 52, 1, 2,
            53, 1, 2, 54, 1, 2, 55, 1, 2, 1, 1, 3, 2, 1, 3, 11, 1, 3, 12, 1, 3, 14, 1, 3,
            15, 1, 3, 16, 1, 3, 18, 1, 3, 19, 1, 3, 20, 1, 3, 21, 1, 3, 22, 1, 3, 23, 1,
            3, 25, 1, 3, 28, 1, 3, 29, 1, 3, 30, 1, 3, 31, 1, 3, 32, 1, 3, 33, 1, 3, 34,
            1, 3, 35, 1, 3, 36, 1, 3, 37, 1, 3, 38, 1, 3, 39, 1, 3, 40, 1, 3, 41, 1, 3,
            42, 1, 3, 43, 1, 3, 44, 1, 3, 45, 1, 3, 46, 1, 3, 47, 1, 3, 48, 1, 3, 49, 1,
            3, 50, 1, 3, 51, 1, 3, 52, 1, 3, 53, 1, 3, 54, 1, 3, 55, 1, 3, 1, 1, 4, 2, 1,
            4, 11, 1, 4, 12, 1, 4, 14, 1, 4, 15, 1, 4, 16, 1, 4, 18, 1, 4, 19, 1, 4, 20,
            1, 4, 21, 1, 4, 22, 1, 4, 23, 1, 4, 25, 1, 4, 28, 1, 4, 29, 1, 4, 30, 1, 4,
            31, 1, 4, 32, 1, 4, 33, 1, 4, 34, 1, 4, 35, 1, 4, 36, 1, 4, 37, 1, 4, 38, 1,
            4, 39, 1, 4, 40, 1, 4, 41, 1, 4, 42, 1, 4, 43, 1, 4, 44, 1, 4, 45, 1, 4, 46,
            1, 4, 47, 1, 4, 48, 1, 4, 49, 1, 4, 50, 1, 4, 51, 1, 4, 52, 1, 4, 53, 1, 4,
            54, 1, 4, 55, 1, 4, 1, 1, 5, 2, 1, 5, 11, 1, 5, 12, 1, 5, 14, 1, 5, 15, 1, 5,
            16, 1, 5, 18, 1, 5, 19, 1, 5, 20, 1, 5, 21, 1, 5, 22, 1, 5, 23, 1, 5, 25, 1,
            5, 28, 1, 5, 29, 1, 5, 30, 1, 5, 31, 1, 5, 32, 1, 5, 33, 1, 5, 34, 1, 5, 35,
            1, 5, 36, 1, 5, 37, 1, 5, 38, 1, 5, 39, 1, 5, 40, 1, 5, 41, 1, 5, 42, 1, 5,
            43, 1, 5, 44, 1, 5, 45, 1, 5, 46, 1, 5, 47, 1, 5, 48, 1, 5, 49, 1, 5, 50, 1,
            5, 51, 1, 5, 52, 1, 5, 53, 1, 5, 54, 1, 5, 55, 1, 5, 1, 1, 6, 2, 1, 6, 11, 1,
            6, 12, 1, 6, 14, 1, 6, 15, 1, 6, 16, 1, 6, 18, 1, 6, 19, 1, 6, 20, 1, 6, 21,
            1, 6, 22, 1, 6, 23, 1, 6, 25, 1, 6, 28, 1, 6, 29, 1, 6, 30, 1, 6, 31, 1, 6,
            32, 1, 6, 33, 1, 6, 34, 1, 6, 35, 1, 6, 36, 1, 6, 37, 1, 6, 38, 1, 6, 39, 1,
            6, 40, 1, 6, 41, 1, 6, 42, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 46, 1, 6, 47,
            1, 6, 48, 1, 6, 49, 1, 6, 50, 1, 6, 51, 1, 6, 52, 1, 6, 53, 1, 6, 54, 1, 6,
            55, 1, 6, 2, 1, 18, 12, 1, 18, 14, 1, 18, 15, 1, 18, 16, 1, 18, 18, 1, 18,
            19, 1, 18, 25, 1, 18, 28, 1, 18, 29, 1, 18, 30, 1, 18, 31, 1, 18, 32, 1, 18,
            33, 1, 18, 34, 1, 18, 35, 1, 18, 36, 1, 18, 37, 1, 18, 38, 1, 18, 39, 1, 18,
            40, 1, 18, 41, 1, 18, 42, 1, 18, 43, 1, 18, 44, 1, 18, 45, 1, 18, 46, 1, 18,
            47, 1, 18, 48, 1, 18, 49, 1, 18, 50, 1, 18, 51, 1, 18, 52, 1, 18, 53, 1, 18,
            54, 1, 18, 55, 1, 18, 2, 1, 151, 2, 1, 29, 15, 1, 29, 18, 1, 29, 25, 1, 29,
            28, 1, 29, 29, 1, 29, 30, 1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29,
            35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29,
            42, 1, 29, 43, 1, 29, 44, 1, 29, 0, 1, 54, 1, 1, 54, 3, 1, 54, 4, 1, 54, 5,
            1, 54, 6, 1, 54, 7, 1, 54, 8, 1, 54, 9, 1, 54, 10, 1, 54, 22, 1, 54, 23, 1,
            54, 24, 1, 54, 25, 1, 54, 26, 1, 54, 27, 1, 54, 28, 1, 54, 29, 1, 54, 30, 1,
            54, 0, 1, 55, 1, 1, 55, 3, 1, 55, 4, 1, 55, 5, 1, 55, 6, 1, 55, 7, 1, 55, 8,
            1, 55, 9, 1, 55, 10, 1, 55, 22, 1, 55, 23, 1, 55, 24, 1, 55, 25, 1, 55, 26,
            1, 55, 27, 1, 55, 28, 1, 55, 29, 1, 55, 30, 1, 55, 0, 1, 56, 1, 1, 56, 3, 1,
            56, 4, 1, 56, 5, 1, 56, 6, 1, 56, 7, 1, 56, 8, 1, 56, 9, 1, 56, 10, 1, 56,
            22, 1, 56, 23, 1, 56, 24, 1, 56, 25, 1, 56, 26, 1, 56, 27, 1, 56, 28, 1, 56,
            29, 1, 56, 30, 1, 56, 0, 1, 57, 1, 1, 57, 3, 1, 57, 4, 1, 57, 5, 1, 57, 6, 1,
            57, 7, 1, 57, 8, 1, 57, 9, 1, 57, 10, 1, 57, 22, 1, 57, 23, 1, 57, 24, 1, 57,
            25, 1, 57, 26, 1, 57, 27, 1, 57, 28, 1, 57, 29, 1, 57, 30, 1, 57, 0, 1, 58,
            1, 1, 58, 3, 1, 58, 4, 1, 58, 5, 1, 58, 6, 1, 58, 7, 1, 58, 8, 1, 58, 9, 1,
            58, 10, 1, 58, 22, 1, 58, 23, 1, 58, 24, 1, 58, 25, 1, 58, 26, 1, 58, 27, 1,
            58, 28, 1, 58, 29, 1, 58, 30, 1, 58, 0, 1, 59, 1, 1, 59, 3, 1, 59, 4, 1, 59,
            5, 1, 59, 6, 1, 59, 7, 1, 59, 8, 1, 59, 9, 1, 59, 10, 1, 59, 22, 1, 59, 23,
            1, 59, 24, 1, 59, 25, 1, 59, 26, 1, 59, 27, 1, 59, 28, 1, 59, 29, 1, 59, 30,
            1, 59, 0, 1, 60, 1, 1, 60, 3, 1, 60, 4, 1, 60, 5, 1, 60, 6, 1, 60, 7, 1, 60,
            8, 1, 60, 9, 1, 60, 10, 1, 60, 22, 1, 60, 23, 1, 60, 24, 1, 60, 25, 1, 60,
            26, 1, 60, 27, 1, 60, 28, 1, 60, 29, 1, 60, 30, 1, 60, 0, 1, 61, 1, 1, 61, 3,
            1, 61, 4, 1, 61, 5, 1, 61, 6, 1, 61, 7, 1, 61, 8, 1, 61, 9, 1, 61, 10, 1, 61,
            22, 1, 61, 23, 1, 61, 24, 1, 61, 25, 1, 61, 26, 1, 61, 27, 1, 61, 28, 1, 61,
            29, 1, 61, 30, 1, 61, 0, 1, 62, 1, 1, 62, 3, 1, 62, 4, 1, 62, 5, 1, 62, 6, 1,
            62, 7, 1, 62, 8, 1, 62, 9, 1, 62, 10, 1, 62, 22, 1, 62, 23, 1, 62, 24, 1, 62,
            25, 1, 62, 26, 1, 62, 27, 1, 62, 28, 1, 62, 29, 1, 62, 30, 1, 62, 0, 1, 63,
            1, 1, 63, 3, 1, 63, 4, 1, 63, 5, 1, 63, 6, 1, 63, 7, 1, 63, 8, 1, 63, 9, 1,
            63, 10, 1, 63, 22, 1, 63, 23, 1, 63, 24, 1, 63, 25, 1, 63, 26, 1, 63, 27, 1,
            63, 28, 1, 63, 29, 1, 63, 30, 1, 63, 0, 1, 64, 1, 1, 64, 3, 1, 64, 4, 1, 64,
            5, 1, 64, 6, 1, 64, 7, 1, 64, 8, 1, 64, 9, 1, 64, 10, 1, 64, 22, 1, 64, 23,
            1, 64, 24, 1, 64, 25, 1, 64, 26, 1, 64, 27, 1, 64, 28, 1, 64, 29, 1, 64, 30,
            1, 64, 2, 1, 50, 15, 1, 50, 14, 1, 215, 15, 1, 215, 14, 1, 217, 2147483663,
            1, 217, 14, 1, 216, 15, 1, 216, 14, 1, 156, 0, 1, 144, 1, 1, 144, 2, 1, 144,
            11, 1, 144, 15, 1, 144, 16, 1, 144, 19, 1, 144, 30, 1, 144, 68, 1, 144, 69,
            1, 144, 70, 1, 144, 71, 1, 144, 72, 1, 144, 73, 1, 144, 74, 1, 144, 75, 1,
            144, 76, 1, 144, 77, 1, 144, 78, 1, 144, 79, 1, 144, 80, 1, 144, 81, 1, 144,
            82, 1, 144, 83, 1, 144, 84, 1, 144, 85, 1, 144, 86, 1, 144, 1, 1, 10, 2, 1,
            10, 11, 1, 10, 12, 1, 10, 14, 1, 10, 15, 1, 10, 16, 1, 10, 18, 1, 10, 19, 1,
            10, 20, 1, 10, 21, 1, 10, 22, 1, 10, 23, 1, 10, 25, 1, 10, 28, 1, 10, 29, 1,
            10, 30, 1, 10, 31, 1, 10, 32, 1, 10, 33, 1, 10, 34, 1, 10, 35, 1, 10, 36, 1,
            10, 37, 1, 10, 38, 1, 10, 39, 1, 10, 40, 1, 10, 41, 1, 10, 42, 1, 10, 43, 1,
            10, 44, 1, 10, 45, 1, 10, 46, 1, 10, 47, 1, 10, 48, 1, 10, 49, 1, 10, 50, 1,
            10, 51, 1, 10, 52, 1, 10, 53, 1, 10, 54, 1, 10, 55, 1, 10, 2, 1, 66, 12, 1,
            66, 15, 1, 66, 16, 1, 66, 19, 1, 66, 0, 1, 111, 1, 1, 111, 2, 1, 111, 11, 1,
            111, 19, 1, 111, 30, 1, 111, 73, 1, 111, 74, 1, 111, 75, 1, 111, 76, 1, 111,
            77, 1, 111, 78, 1, 111, 79, 1, 111, 80, 1, 111, 81, 1, 111, 82, 1, 111, 83,
            1, 111, 84, 1, 111, 85, 1, 111, 86, 1, 111, 0, 1, 191, 1, 1, 191, 2, 1, 191,
            11, 1, 191, 19, 1, 191, 30, 1, 191, 73, 1, 191, 74, 1, 191, 75, 1, 191, 76,
            1, 191, 77, 1, 191, 78, 1, 191, 79, 1, 191, 80, 1, 191, 81, 1, 191, 82, 1,
            191, 83, 1, 191, 84, 1, 191, 85, 1, 191, 86, 1, 191, 0, 1, 112, 1, 1, 112, 2,
            1, 112, 11, 1, 112, 19, 1, 112, 30, 1, 112, 73, 1, 112, 74, 1, 112, 75, 1,
            112, 76, 1, 112, 77, 1, 112, 78, 1, 112, 79, 1, 112, 80, 1, 112, 81, 1, 112,
            82, 1, 112, 83, 1, 112, 84, 1, 112, 85, 1, 112, 86, 1, 112, 13, 1, 210, 0, 1,
            143, 1, 1, 143, 2, 1, 143, 11, 1, 143, 13, 1, 209, 15, 1, 143, 16, 1, 143,
            19, 1, 143, 30, 1, 143, 68, 1, 143, 69, 1, 143, 70, 1, 143, 71, 1, 143, 72,
            1, 143, 73, 1, 143, 74, 1, 143, 75, 1, 143, 76, 1, 143, 77, 1, 143, 78, 1,
            143, 79, 1, 143, 80, 1, 143, 81, 1, 143, 82, 1, 143, 83, 1, 143, 84, 1, 143,
            85, 1, 143, 86, 1, 143, 14, 1, 214, 0, 1, 211, 14, 1, 211, 73, 1, 211, 74, 1,
            211, 75, 1, 211, 76, 1, 211, 77, 1, 211, 78, 1, 211, 79, 1, 211, 80, 1, 211,
            81, 1, 211, 82, 1, 211, 83, 1, 211, 84, 1, 211, 85, 1, 211, 86, 1, 211, 0, 1,
            124, 1, 1, 124, 2, 1, 124, 11, 1, 124, 15, 1, 124, 16, 1, 124, 19, 1, 124,
            30, 1, 124, 68, 1, 124, 69, 1, 124, 70, 1, 124, 71, 1, 124, 72, 1, 124, 73,
            1, 124, 74, 1, 124, 75, 1, 124, 76, 1, 124, 77, 1, 124, 78, 1, 124, 79, 1,
            124, 80, 1, 124, 81, 1, 124, 82, 1, 124, 83, 1, 124, 84, 1, 124, 85, 1, 124,
            86, 1, 124, 0, 1, 125, 1, 1, 125, 2, 1, 125, 11, 1, 125, 15, 1, 125, 16, 1,
            125, 19, 1, 125, 30, 1, 125, 68, 1, 125, 69, 1, 125, 70, 1, 125, 71, 1, 125,
            72, 1, 125, 73, 1, 125, 74, 1, 125, 75, 1, 125, 76, 1, 125, 77, 1, 125, 78,
            1, 125, 79, 1, 125, 80, 1, 125, 81, 1, 125, 82, 1, 125, 83, 1, 125, 84, 1,
            125, 85, 1, 125, 86, 1, 125, 0, 1, 193, 1, 1, 193, 2, 1, 193, 11, 1, 193, 19,
            1, 193, 30, 1, 193, 0, 1, 192, 1, 1, 192, 2, 1, 192, 11, 1, 192, 19, 1, 192,
            30, 1, 192, 73, 1, 192, 74, 1, 192, 75, 1, 192, 76, 1, 192, 77, 1, 192, 78,
            1, 192, 79, 1, 192, 80, 1, 192, 81, 1, 192, 82, 1, 192, 83, 1, 192, 84, 1,
            192, 85, 1, 192, 86, 1, 192, 19, 1, 205, 1, 1, 102, 2, 1, 102, 11, 1, 102,
            13, 1, 102, 15, 1, 102, 16, 1, 102, 19, 1, 102, 45, 1, 102, 0, 1, 133, 1, 1,
            133, 2, 1, 133, 11, 1, 133, 15, 1, 133, 16, 1, 133, 30, 1, 133, 68, 1, 133,
            69, 1, 133, 70, 1, 133, 71, 1, 133, 72, 1, 133, 73, 1, 133, 74, 1, 133, 75,
            1, 133, 76, 1, 133, 77, 1, 133, 78, 1, 133, 79, 1, 133, 80, 1, 133, 81, 1,
            133, 82, 1, 133, 83, 1, 133, 84, 1, 133, 85, 1, 133, 86, 1, 133, 0, 1, 132,
            1, 1, 132, 2, 1, 132, 11, 1, 132, 15, 1, 132, 16, 1, 132, 30, 1, 132, 68, 1,
            132, 69, 1, 132, 70, 1, 132, 71, 1, 132, 72, 1, 132, 73, 1, 132, 74, 1, 132,
            75, 1, 132, 76, 1, 132, 77, 1, 132, 78, 1, 132, 79, 1, 132, 80, 1, 132, 81,
            1, 132, 82, 1, 132, 83, 1, 132, 84, 1, 132, 85, 1, 132, 86, 1, 132, 0, 1,
            131, 1, 1, 131, 2, 1, 131, 11, 1, 131, 15, 1, 131, 16, 1, 131, 30, 1, 131,
            68, 1, 131, 69, 1, 131, 70, 1, 131, 71, 1, 131, 72, 1, 131, 73, 1, 131, 74,
            1, 131, 75, 1, 131, 76, 1, 131, 77, 1, 131, 78, 1, 131, 79, 1, 131, 80, 1,
            131, 81, 1, 131, 82, 1, 131, 83, 1, 131, 84, 1, 131, 85, 1, 131, 86, 1, 131,
            0, 1, 167, 1, 1, 167, 2, 1, 167, 11, 1, 167, 15, 1, 167, 16, 1, 167, 30, 1,
            167, 68, 1, 167, 69, 1, 167, 70, 1, 167, 71, 1, 167, 72, 1, 167, 73, 1, 167,
            74, 1, 167, 75, 1, 167, 76, 1, 167, 77, 1, 167, 78, 1, 167, 79, 1, 167, 80,
            1, 167, 81, 1, 167, 82, 1, 167, 83, 1, 167, 84, 1, 167, 85, 1, 167, 86, 1,
            167, 2, 1, 198, 15, 1, 198, 14, 1, 213, 0, 1, 212, 14, 1, 212, 73, 1, 212,
            74, 1, 212, 75, 1, 212, 76, 1, 212, 77, 1, 212, 78, 1, 212, 79, 1, 212, 80,
            1, 212, 81, 1, 212, 82, 1, 212, 83, 1, 212, 84, 1, 212, 85, 1, 212, 86, 1,
            212, 0, 1, 142, 1, 1, 142, 2, 1, 142, 11, 1, 142, 15, 1, 142, 16, 1, 142, 19,
            1, 142, 30, 1, 142, 68, 1, 142, 69, 1, 142, 70, 1, 142, 71, 1, 142, 72, 1,
            142, 73, 1, 142, 74, 1, 142, 75, 1, 142, 76, 1, 142, 77, 1, 142, 78, 1, 142,
            79, 1, 142, 80, 1, 142, 81, 1, 142, 82, 1, 142, 83, 1, 142, 84, 1, 142, 85,
            1, 142, 86, 1, 142, 0, 1, 169, 1, 1, 169, 2, 1, 169, 11, 1, 169, 15, 1, 169,
            16, 1, 169, 30, 1, 169, 0, 1, 168, 1, 1, 168, 2, 1, 168, 11, 1, 168, 15, 1,
            168, 16, 1, 168, 30, 1, 168, 68, 1, 168, 69, 1, 168, 70, 1, 168, 71, 1, 168,
            72, 1, 168, 73, 1, 168, 74, 1, 168, 75, 1, 168, 76, 1, 168, 77, 1, 168, 78,
            1, 168, 79, 1, 168, 80, 1, 168, 81, 1, 168, 82, 1, 168, 83, 1, 168, 84, 1,
            168, 85, 1, 168, 86, 1, 168, 2, 1, 197, 11, 1, 190, 15, 1, 197, 11, 1, 190,
            0, 1, 123, 1, 2, 101, 123, 2, 2, 101, 123, 11, 2, 101, 123, 15, 1, 123, 30,
            1, 123, 68, 1, 123, 69, 1, 123, 70, 1, 123, 71, 1, 123, 72, 1, 123, 73, 1,
            123, 74, 1, 123, 75, 1, 123, 76, 1, 123, 77, 1, 123, 78, 1, 123, 79, 1, 123,
            80, 1, 123, 81, 1, 123, 82, 1, 123, 83, 1, 123, 84, 1, 123, 85, 1, 123, 86,
            1, 123, 0, 1, 184, 1, 1, 184, 2, 1, 184, 11, 1, 184, 30, 1, 184, 2, 1, 188,
            11, 1, 190, 2, 1, 187, 15, 1, 187, 2, 1, 106, 11, 1, 189, 15, 1, 106, 1, 1,
            110, 2, 1, 110, 11, 1, 110, 15, 1, 110, 1, 1, 109, 2, 1, 109, 11, 1, 109, 15,
            1, 109, 2, 1, 105, 15, 1, 105, 12, 1, 186, 2, 1, 28, 12, 1, 28, 14, 1, 28,
            15, 1, 28, 16, 1, 28, 18, 1, 28, 19, 1, 28, 25, 1, 28, 28, 1, 28, 29, 1, 28,
            30, 1, 28, 31, 1, 28, 32, 1, 28, 33, 1, 28, 34, 1, 28, 35, 1, 28, 36, 1, 28,
            37, 1, 28, 38, 1, 28, 39, 1, 28, 40, 1, 28, 41, 1, 28, 42, 1, 28, 43, 1, 28,
            44, 1, 28, 45, 1, 28, 46, 1, 28, 47, 1, 28, 48, 1, 28, 49, 1, 28, 50, 1, 28,
            51, 1, 28, 52, 1, 28, 53, 1, 28, 54, 1, 28, 55, 1, 28, 2, 1, 188, 11, 1, 190,
            11, 1, 190, 1, 1, 184, 2, 1, 184, 11, 1, 184, 30, 1, 184, 2, 1, 188, 11, 1,
            190, 1, 1, 107, 2, 1, 107, 11, 1, 107, 15, 1, 107, 2, 1, 200, 2147483663, 1,
            200, 2, 1, 199, 15, 1, 199, 2, 1, 203, 2, 1, 201, 2, 1, 202, 1, 1, 136, 2, 1,
            136, 11, 1, 136, 13, 1, 136, 15, 1, 136, 16, 1, 136, 19, 1, 136, 45, 1, 136,
            2, 1, 113, 2, 1, 148, 15, 1, 148, 2, 1, 150, 2, 1, 149, 15, 1, 149, 1, 1, 13,
            2, 1, 13, 11, 1, 13, 12, 1, 13, 14, 1, 13, 15, 1, 13, 16, 1, 13, 18, 1, 13,
            19, 1, 13, 20, 1, 13, 21, 1, 13, 22, 1, 13, 23, 1, 13, 25, 1, 13, 28, 1, 13,
            29, 1, 13, 30, 1, 13, 31, 1, 13, 32, 1, 13, 33, 1, 13, 34, 1, 13, 35, 1, 13,
            36, 1, 13, 37, 1, 13, 38, 1, 13, 39, 1, 13, 40, 1, 13, 41, 1, 13, 42, 1, 13,
            43, 1, 13, 44, 1, 13, 45, 1, 13, 46, 1, 13, 47, 1, 13, 48, 1, 13, 49, 1, 13,
            50, 1, 13, 51, 1, 13, 52, 1, 13, 53, 1, 13, 54, 1, 13, 55, 1, 13, 12, 1, 29,
            15, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29, 31, 1, 29,
            32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29,
            39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44, 1, 29, 12, 1, 50,
            15, 1, 50, 1, 1, 12, 2, 1, 12, 11, 1, 12, 12, 1, 12, 14, 1, 12, 15, 1, 12,
            16, 1, 12, 18, 1, 12, 19, 1, 12, 20, 1, 12, 21, 1, 12, 22, 1, 12, 23, 1, 12,
            25, 1, 12, 28, 1, 12, 29, 1, 12, 30, 1, 12, 31, 1, 12, 32, 1, 12, 33, 1, 12,
            34, 1, 12, 35, 1, 12, 36, 1, 12, 37, 1, 12, 38, 1, 12, 39, 1, 12, 40, 1, 12,
            41, 1, 12, 42, 1, 12, 43, 1, 12, 44, 1, 12, 45, 1, 12, 46, 1, 12, 47, 1, 12,
            48, 1, 12, 49, 1, 12, 50, 1, 12, 51, 1, 12, 52, 1, 12, 53, 1, 12, 54, 1, 12,
            55, 1, 12, 1, 1, 14, 2, 1, 14, 11, 1, 14, 12, 1, 14, 14, 1, 14, 15, 1, 14,
            16, 1, 14, 18, 1, 14, 19, 1, 14, 20, 1, 14, 21, 1, 14, 22, 1, 14, 23, 1, 14,
            25, 1, 14, 28, 1, 14, 29, 1, 14, 30, 1, 14, 31, 1, 14, 32, 1, 14, 33, 1, 14,
            34, 1, 14, 35, 1, 14, 36, 1, 14, 37, 1, 14, 38, 1, 14, 39, 1, 14, 40, 1, 14,
            41, 1, 14, 42, 1, 14, 43, 1, 14, 44, 1, 14, 45, 1, 14, 46, 1, 14, 47, 1, 14,
            48, 1, 14, 49, 1, 14, 50, 1, 14, 51, 1, 14, 52, 1, 14, 53, 1, 14, 54, 1, 14,
            55, 1, 14, 1, 1, 15, 2, 1, 15, 11, 1, 15, 12, 1, 15, 14, 1, 15, 15, 1, 15,
            16, 1, 15, 18, 1, 15, 19, 1, 15, 20, 1, 15, 21, 1, 15, 22, 1, 15, 23, 1, 15,
            25, 1, 15, 28, 1, 15, 29, 1, 15, 30, 1, 15, 31, 1, 15, 32, 1, 15, 33, 1, 15,
            34, 1, 15, 35, 1, 15, 36, 1, 15, 37, 1, 15, 38, 1, 15, 39, 1, 15, 40, 1, 15,
            41, 1, 15, 42, 1, 15, 43, 1, 15, 44, 1, 15, 45, 1, 15, 46, 1, 15, 47, 1, 15,
            48, 1, 15, 49, 1, 15, 50, 1, 15, 51, 1, 15, 52, 1, 15, 53, 1, 15, 54, 1, 15,
            55, 1, 15, 1, 1, 16, 2, 1, 16, 11, 1, 16, 12, 1, 16, 14, 1, 16, 15, 1, 16,
            16, 1, 16, 18, 1, 16, 19, 1, 16, 20, 1, 16, 21, 1, 16, 22, 1, 16, 23, 1, 16,
            25, 1, 16, 28, 1, 16, 29, 1, 16, 30, 1, 16, 31, 1, 16, 32, 1, 16, 33, 1, 16,
            34, 1, 16, 35, 1, 16, 36, 1, 16, 37, 1, 16, 38, 1, 16, 39, 1, 16, 40, 1, 16,
            41, 1, 16, 42, 1, 16, 43, 1, 16, 44, 1, 16, 45, 1, 16, 46, 1, 16, 47, 1, 16,
            48, 1, 16, 49, 1, 16, 50, 1, 16, 51, 1, 16, 52, 1, 16, 53, 1, 16, 54, 1, 16,
            55, 1, 16, 1, 1, 17, 2, 1, 17, 11, 1, 17, 12, 1, 17, 14, 1, 17, 15, 1, 17,
            16, 1, 17, 18, 1, 17, 19, 1, 17, 20, 1, 17, 21, 1, 17, 22, 1, 17, 23, 1, 17,
            25, 1, 17, 28, 1, 17, 29, 1, 17, 30, 1, 17, 31, 1, 17, 32, 1, 17, 33, 1, 17,
            34, 1, 17, 35, 1, 17, 36, 1, 17, 37, 1, 17, 38, 1, 17, 39, 1, 17, 40, 1, 17,
            41, 1, 17, 42, 1, 17, 43, 1, 17, 44, 1, 17, 45, 1, 17, 46, 1, 17, 47, 1, 17,
            48, 1, 17, 49, 1, 17, 50, 1, 17, 51, 1, 17, 52, 1, 17, 53, 1, 17, 54, 1, 17,
            55, 1, 17, 2, 1, 22, 12, 1, 22, 14, 1, 22, 15, 1, 22, 16, 1, 22, 18, 1, 22,
            19, 1, 22, 25, 1, 22, 28, 1, 22, 29, 1, 22, 30, 1, 22, 31, 1, 22, 32, 1, 22,
            33, 1, 22, 34, 1, 22, 35, 1, 22, 36, 1, 22, 37, 1, 22, 38, 1, 22, 39, 1, 22,
            40, 1, 22, 41, 1, 22, 42, 1, 22, 43, 1, 22, 44, 1, 22, 45, 1, 22, 46, 1, 22,
            47, 1, 22, 48, 1, 22, 49, 1, 22, 50, 1, 22, 51, 1, 22, 52, 1, 22, 53, 1, 22,
            54, 1, 22, 55, 1, 22, 2, 1, 23, 12, 1, 23, 14, 1, 23, 15, 1, 23, 16, 1, 23,
            18, 1, 23, 19, 1, 23, 25, 1, 23, 28, 1, 23, 29, 1, 23, 30, 1, 23, 31, 1, 23,
            32, 1, 23, 33, 1, 23, 34, 1, 23, 35, 1, 23, 36, 1, 23, 37, 1, 23, 38, 1, 23,
            39, 1, 23, 40, 1, 23, 41, 1, 23, 42, 1, 23, 43, 1, 23, 44, 1, 23, 45, 1, 23,
            46, 1, 23, 47, 1, 23, 48, 1, 23, 49, 1, 23, 50, 1, 23, 51, 1, 23, 52, 1, 23,
            53, 1, 23, 54, 1, 23, 55, 1, 23, 2, 1, 24, 12, 1, 24, 14, 1, 24, 15, 1, 24,
            16, 1, 24, 18, 1, 24, 19, 1, 24, 25, 1, 24, 28, 1, 24, 29, 1, 24, 30, 1, 24,
            31, 1, 24, 32, 1, 24, 33, 1, 24, 34, 1, 24, 35, 1, 24, 36, 1, 24, 37, 1, 24,
            38, 1, 24, 39, 1, 24, 40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24, 44, 1, 24,
            45, 1, 24, 46, 1, 24, 47, 1, 24, 48, 1, 24, 49, 1, 24, 50, 1, 24, 51, 1, 24,
            52, 1, 24, 53, 1, 24, 54, 1, 24, 55, 1, 24, 2, 1, 25, 12, 1, 25, 14, 1, 25,
            15, 1, 25, 16, 1, 25, 18, 1, 25, 19, 1, 25, 25, 1, 25, 28, 1, 25, 29, 1, 25,
            30, 1, 25, 31, 1, 25, 32, 1, 25, 33, 1, 25, 34, 1, 25, 35, 1, 25, 36, 1, 25,
            37, 1, 25, 38, 1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42, 1, 25, 43, 1, 25,
            44, 1, 25, 45, 1, 25, 46, 1, 25, 47, 1, 25, 48, 1, 25, 49, 1, 25, 50, 1, 25,
            51, 1, 25, 52, 1, 25, 53, 1, 25, 54, 1, 25, 55, 1, 25, 2, 1, 26, 12, 1, 26,
            14, 1, 26, 15, 1, 26, 16, 1, 26, 18, 1, 26, 19, 1, 26, 25, 1, 26, 28, 1, 26,
            29, 1, 26, 30, 1, 26, 31, 1, 26, 32, 1, 26, 33, 1, 26, 34, 1, 26, 35, 1, 26,
            36, 1, 26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1, 26, 41, 1, 26, 42, 1, 26,
            43, 1, 26, 44, 1, 26, 45, 1, 26, 46, 1, 26, 47, 1, 26, 48, 1, 26, 49, 1, 26,
            50, 1, 26, 51, 1, 26, 52, 1, 26, 53, 1, 26, 54, 1, 26, 55, 1, 26, 2, 1, 30,
            12, 1, 30, 14, 1, 30, 15, 1, 30, 16, 1, 30, 18, 1, 30, 19, 1, 30, 25, 1, 30,
            28, 1, 30, 29, 1, 30, 30, 1, 30, 31, 1, 30, 32, 1, 30, 33, 1, 30, 34, 1, 30,
            35, 1, 30, 36, 1, 30, 37, 1, 30, 38, 1, 30, 39, 1, 30, 40, 1, 30, 41, 1, 30,
            42, 1, 30, 43, 1, 30, 44, 1, 30, 45, 1, 30, 46, 1, 30, 47, 1, 30, 48, 1, 30,
            49, 1, 30, 50, 1, 30, 51, 1, 30, 52, 1, 30, 53, 1, 30, 54, 1, 30, 55, 1, 30,
            2, 1, 21, 12, 1, 21, 14, 1, 21, 15, 1, 21, 16, 1, 21, 18, 1, 21, 19, 1, 21,
            25, 1, 21, 28, 1, 21, 29, 1, 21, 30, 1, 21, 31, 1, 21, 32, 1, 21, 33, 1, 21,
            34, 1, 21, 35, 1, 21, 36, 1, 21, 37, 1, 21, 38, 1, 21, 39, 1, 21, 40, 1, 21,
            41, 1, 21, 42, 1, 21, 43, 1, 21, 44, 1, 21, 45, 1, 21, 46, 1, 21, 47, 1, 21,
            48, 1, 21, 49, 1, 21, 50, 1, 21, 51, 1, 21, 52, 1, 21, 53, 1, 21, 54, 1, 21,
            55, 1, 21, 2, 1, 27, 12, 1, 27, 14, 1, 27, 15, 1, 27, 16, 1, 27, 18, 1, 27,
            19, 1, 27, 25, 1, 27, 28, 1, 27, 29, 1, 27, 30, 1, 27, 31, 1, 27, 32, 1, 27,
            33, 1, 27, 34, 1, 27, 35, 1, 27, 36, 1, 27, 37, 1, 27, 38, 1, 27, 39, 1, 27,
            40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 45, 1, 27, 46, 1, 27,
            47, 1, 27, 48, 1, 27, 49, 1, 27, 50, 1, 27, 51, 1, 27, 52, 1, 27, 53, 1, 27,
            54, 1, 27, 55, 1, 27, 2, 1, 20, 12, 1, 20, 14, 1, 20, 15, 1, 20, 16, 1, 20,
            18, 1, 20, 19, 1, 20, 25, 1, 20, 28, 1, 20, 29, 1, 20, 30, 1, 20, 31, 1, 20,
            32, 1, 20, 33, 1, 20, 34, 1, 20, 35, 1, 20, 36, 1, 20, 37, 1, 20, 38, 1, 20,
            39, 1, 20, 40, 1, 20, 41, 1, 20, 42, 1, 20, 43, 1, 20, 44, 1, 20, 45, 1, 20,
            46, 1, 20, 47, 1, 20, 48, 1, 20, 49, 1, 20, 50, 1, 20, 51, 1, 20, 52, 1, 20,
            53, 1, 20, 54, 1, 20, 55, 1, 20, 2, 1, 19, 12, 1, 19, 14, 1, 19, 15, 1, 19,
            16, 1, 19, 18, 1, 19, 19, 1, 19, 25, 1, 19, 28, 1, 19, 29, 1, 19, 30, 1, 19,
            31, 1, 19, 32, 1, 19, 33, 1, 19, 34, 1, 19, 35, 1, 19, 36, 1, 19, 37, 1, 19,
            38, 1, 19, 39, 1, 19, 40, 1, 19, 41, 1, 19, 42, 1, 19, 43, 1, 19, 44, 1, 19,
            45, 1, 19, 46, 1, 19, 47, 1, 19, 48, 1, 19, 49, 1, 19, 50, 1, 19, 51, 1, 19,
            52, 1, 19, 53, 1, 19, 54, 1, 19, 55, 1, 19, 15, 1, 29, 18, 1, 29, 19, 1, 29,
            25, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29,
            34, 1, 29, 35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29,
            41, 1, 29, 42, 1, 29, 43, 1, 29, 44, 1, 29, 15, 1, 50, 19, 1, 50, 2, 1, 51,
            12, 1, 51, 14, 1, 51, 15, 1, 51, 16, 1, 51, 19, 1, 51, 15, 1, 45, 18, 1, 45,
            19, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1, 45, 15, 1, 36,
            18, 1, 36, 19, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36, 34, 1, 36,
            35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36,
            42, 1, 36, 43, 1, 36, 44, 1, 36, 2, 1, 32, 12, 1, 32, 14, 1, 32, 15, 1, 32,
            16, 1, 32, 18, 1, 32, 19, 1, 32, 25, 1, 32, 28, 1, 32, 29, 1, 32, 30, 1, 32,
            31, 1, 32, 32, 1, 32, 33, 1, 32, 34, 1, 32, 35, 1, 32, 36, 1, 32, 37, 1, 32,
            38, 1, 32, 39, 1, 32, 40, 1, 32, 41, 1, 32, 42, 1, 32, 43, 1, 32, 44, 1, 32,
            2, 1, 33, 12, 1, 33, 14, 1, 33, 15, 1, 33, 16, 1, 33, 18, 1, 33, 19, 1, 33,
            25, 1, 33, 28, 1, 33, 29, 1, 33, 30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33,
            34, 1, 33, 35, 1, 33, 36, 1, 33, 37, 1, 33, 38, 1, 33, 39, 1, 33, 40, 1, 33,
            41, 1, 33, 42, 1, 33, 43, 1, 33, 44, 1, 33, 2, 1, 34, 12, 1, 34, 14, 1, 34,
            15, 1, 34, 16, 1, 34, 18, 1, 34, 19, 1, 34, 25, 1, 34, 28, 1, 34, 29, 1, 34,
            30, 1, 34, 31, 1, 34, 32, 1, 34, 33, 1, 34, 34, 1, 34, 35, 1, 34, 36, 1, 34,
            37, 1, 34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 41, 1, 34, 42, 1, 34, 43, 1, 34,
            44, 1, 34, 15, 1, 35, 18, 1, 35, 19, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35,
            33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35,
            40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 15, 1, 37, 18, 1, 37,
            19, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37,
            38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37,
            15, 1, 38, 18, 1, 38, 19, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38,
            36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38,
            43, 1, 38, 44, 1, 38, 15, 1, 39, 18, 1, 39, 19, 1, 39, 25, 1, 39, 35, 1, 39,
            36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39,
            43, 1, 39, 44, 1, 39, 15, 1, 40, 18, 1, 40, 19, 1, 40, 25, 1, 40, 35, 1, 40,
            36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40,
            43, 1, 40, 44, 1, 40, 15, 1, 41, 18, 1, 41, 19, 1, 41, 25, 1, 41, 35, 1, 41,
            36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41,
            43, 1, 41, 44, 1, 41, 15, 1, 42, 18, 1, 42, 19, 1, 42, 25, 1, 42, 35, 1, 42,
            36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42,
            43, 1, 42, 44, 1, 42, 15, 1, 43, 18, 1, 43, 19, 1, 43, 25, 1, 43, 37, 1, 43,
            38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 15, 1, 44, 18, 1, 44,
            19, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44,
            44, 1, 44, 15, 1, 46, 18, 1, 46, 19, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46,
            44, 1, 46, 15, 1, 47, 18, 1, 47, 19, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47,
            15, 1, 48, 18, 1, 48, 19, 1, 48, 43, 1, 48, 44, 1, 48, 15, 1, 49, 18, 1, 49,
            19, 1, 49, 44, 1, 49, 2, 1, 53, 12, 1, 53, 14, 1, 53, 15, 1, 53, 16, 1, 53,
            19, 1, 53, 12, 1, 45, 15, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45,
            43, 1, 45, 44, 1, 45, 12, 1, 36, 15, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36,
            29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36,
            39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 12, 1, 35,
            15, 1, 35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35,
            35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35,
            42, 1, 35, 43, 1, 35, 44, 1, 35, 12, 1, 37, 15, 1, 37, 18, 1, 37, 25, 1, 37,
            33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37,
            40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 12, 1, 38, 15, 1, 38,
            18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1, 38,
            38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38,
            12, 1, 39, 15, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39,
            38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39,
            12, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1, 40,
            38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40,
            12, 1, 41, 15, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41,
            38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41,
            12, 1, 42, 15, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42,
            38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42,
            12, 1, 43, 15, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43,
            42, 1, 43, 43, 1, 43, 44, 1, 43, 12, 1, 44, 15, 1, 44, 18, 1, 44, 25, 1, 44,
            37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 12, 1, 46,
            15, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 12, 1, 47,
            15, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 12, 1, 48, 15, 1, 48,
            18, 1, 48, 43, 1, 48, 44, 1, 48, 12, 1, 49, 15, 1, 49, 18, 1, 49, 44, 1, 49,
            12, 1, 50, 12, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45,
            44, 1, 45, 12, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36,
            34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36,
            41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 12, 1, 35, 18, 1, 35, 25, 1, 35,
            28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35,
            38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35,
            12, 1, 37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37,
            37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37,
            44, 1, 37, 12, 1, 38, 18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38,
            36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38,
            43, 1, 38, 44, 1, 38, 12, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39,
            37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39,
            44, 1, 39, 12, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1, 40,
            38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40,
            12, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41,
            39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 12, 1, 42,
            18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42,
            40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 12, 1, 43, 18, 1, 43,
            25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43,
            12, 1, 44, 18, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44,
            43, 1, 44, 44, 1, 44, 12, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46,
            44, 1, 46, 12, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 12, 1, 48,
            18, 1, 48, 43, 1, 48, 44, 1, 48, 12, 1, 49, 18, 1, 49, 44, 1, 49, 12, 1, 185,
            1, 1, 108, 2, 1, 108, 11, 1, 108, 15, 1, 108, 0, 1, 184, 1, 1, 184, 2, 1,
            184, 11, 1, 184, 15, 1, 184, 30, 1, 184, 2, 1, 188, 11, 1, 190, 15, 1, 188,
            12, 1, 186, 1, 1, 103, 2, 1, 103, 11, 1, 103, 13, 1, 103, 15, 1, 103, 16, 1,
            103, 19, 1, 103, 45, 1, 103, 1, 1, 104, 2, 1, 104, 11, 1, 104, 13, 1, 104,
            15, 1, 104, 16, 1, 104, 19, 1, 104, 45, 1, 104, 2, 1, 194, 15, 1, 194, 2, 1,
            195, 15, 1, 195, 2, 1, 196, 15, 1, 196, 2, 1, 134, 15, 1, 134, 15, 1, 139,
            16, 1, 139, 19, 1, 204, 15, 1, 206, 16, 1, 206, 15, 1, 50, 16, 1, 50, 15, 1,
            45, 16, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1,
            45, 15, 1, 36, 16, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1,
            36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1,
            36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 15, 1, 35, 16, 1, 35, 18, 1,
            35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1,
            35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1,
            35, 44, 1, 35, 15, 1, 37, 16, 1, 37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1,
            37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1,
            37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 15, 1, 38, 16, 1, 38, 18, 1, 38, 25, 1,
            38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1,
            38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 15, 1, 39, 16, 1,
            39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1,
            39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39, 15, 1, 40, 16, 1,
            40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1,
            40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40, 15, 1, 41, 16, 1,
            41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1,
            41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 15, 1, 42, 16, 1,
            42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1,
            42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 15, 1, 43, 16, 1,
            43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1,
            43, 44, 1, 43, 15, 1, 44, 16, 1, 44, 18, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1,
            44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 15, 1, 46, 16, 1, 46, 18, 1,
            46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 15, 1, 47, 16, 1, 47, 18, 1,
            47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 15, 1, 48, 16, 1, 48, 18, 1, 48, 43, 1,
            48, 44, 1, 48, 15, 1, 49, 16, 1, 49, 18, 1, 49, 44, 1, 49, 15, 1, 140, 16, 1,
            140, 16, 1, 208, 19, 1, 205, 15, 1, 207, 16, 1, 207, 0, 1, 141, 14, 1, 141,
            73, 1, 141, 74, 1, 141, 75, 1, 141, 76, 1, 141, 77, 1, 141, 78, 1, 141, 79,
            1, 141, 80, 1, 141, 81, 1, 141, 82, 1, 141, 83, 1, 141, 84, 1, 141, 85, 1,
            141, 86, 1, 141, 2, 1, 45, 15, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1,
            45, 43, 1, 45, 44, 1, 45, 2, 1, 36, 15, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1,
            36, 29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1,
            36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 2, 1,
            35, 15, 1, 35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1,
            35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1,
            35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 2, 1, 37, 15, 1, 37, 18, 1, 37, 25, 1,
            37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1,
            37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 2, 1, 38, 15, 1,
            38, 18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1,
            38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1,
            38, 2, 1, 39, 15, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1,
            39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1,
            39, 2, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1,
            40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1,
            40, 2, 1, 41, 15, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1,
            41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1,
            41, 2, 1, 42, 15, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1,
            42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1,
            42, 2, 1, 43, 15, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1,
            43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 2, 1, 44, 15, 1, 44, 18, 1, 44, 25, 1,
            44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 2, 1,
            46, 15, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 2, 1,
            47, 15, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 2, 1, 48, 15, 1,
            48, 18, 1, 48, 43, 1, 48, 44, 1, 48, 2, 1, 49, 15, 1, 49, 18, 1, 49, 44, 1,
            49, 14, 1, 50, 15, 1, 50, 14, 1, 45, 15, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1,
            45, 38, 1, 45, 43, 1, 45, 44, 1, 45, 14, 1, 36, 15, 1, 36, 18, 1, 36, 25, 1,
            36, 28, 1, 36, 29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1,
            36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1,
            36, 14, 1, 35, 15, 1, 35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1,
            35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1,
            35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 14, 1, 37, 15, 1, 37, 18, 1,
            37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1,
            37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 14, 1,
            38, 15, 1, 38, 18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1,
            38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1,
            38, 44, 1, 38, 14, 1, 39, 15, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1,
            39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1,
            39, 44, 1, 39, 14, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1,
            40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1,
            40, 44, 1, 40, 14, 1, 41, 15, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1,
            41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1,
            41, 44, 1, 41, 14, 1, 42, 15, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1,
            42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1,
            42, 44, 1, 42, 14, 1, 43, 15, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1,
            43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 14, 1, 44, 15, 1, 44, 18, 1,
            44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1,
            44, 14, 1, 46, 15, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1,
            46, 14, 1, 47, 15, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 14, 1,
            48, 15, 1, 48, 18, 1, 48, 43, 1, 48, 44, 1, 48, 14, 1, 49, 15, 1, 49, 18, 1,
            49, 44, 1, 49, 14, 1, 218, 15, 1, 218, 14, 1, 219, 15, 1, 219, 14, 1, 146,
            15, 1, 146, 0, 1, 176, 1, 1, 176, 30, 1, 176, 68, 1, 176, 69, 1, 176, 70, 1,
            176, 71, 1, 176, 72, 1, 176, 73, 1, 176, 74, 1, 176, 75, 1, 176, 76, 1, 176,
            77, 1, 176, 78, 1, 176, 79, 1, 176, 80, 1, 176, 81, 1, 176, 82, 1, 176, 83,
            1, 176, 84, 1, 176, 85, 1, 176, 86, 1, 176, 89, 1, 176, 0, 1, 72, 1, 1, 72,
            3, 1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 8, 1, 72, 9, 1, 72, 10, 1,
            72, 13, 1, 72, 14, 1, 72, 16, 1, 72, 22, 1, 72, 23, 1, 72, 24, 1, 72, 25, 1,
            72, 26, 1, 72, 27, 1, 72, 28, 1, 72, 29, 1, 72, 30, 1, 72, 56, 1, 72, 57, 1,
            72, 58, 1, 72, 60, 1, 72, 61, 1, 72, 62, 1, 72, 63, 1, 72, 64, 1, 72, 65, 1,
            72, 66, 1, 72, 67, 1, 72, 68, 1, 72, 69, 1, 72, 70, 1, 72, 71, 1, 72, 72, 1,
            72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 79, 1,
            72, 80, 1, 72, 81, 1, 72, 82, 1, 72, 83, 1, 72, 84, 1, 72, 85, 1, 72, 86, 1,
            72, 14, 1, 162, 0, 1, 123, 1, 2, 7, 123, 11, 1, 7, 15, 1, 7, 16, 2, 7, 123,
            18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1,
            7, 30, 2, 7, 123, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7,
            37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1,
            7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52,
            1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 68, 1, 123, 69, 1, 123, 70, 1, 123, 71,
            1, 123, 72, 1, 123, 73, 1, 123, 74, 1, 123, 75, 1, 123, 76, 1, 123, 77, 1,
            123, 78, 1, 123, 79, 1, 123, 80, 1, 123, 81, 1, 123, 82, 1, 123, 83, 1, 123,
            84, 1, 123, 85, 1, 123, 86, 1, 123, 1, 1, 7, 11, 1, 7, 15, 1, 7, 16, 1, 7,
            18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1,
            7, 30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37,
            1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7,
            45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1,
            7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 0, 1, 74, 1, 1, 74, 2, 1, 74, 3, 1, 74, 4,
            1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 8, 1, 74, 9, 1, 74, 10, 1, 74, 13, 1,
            74, 14, 1, 74, 16, 1, 74, 22, 1, 74, 23, 1, 74, 24, 1, 74, 25, 1, 74, 26, 1,
            74, 27, 1, 74, 28, 1, 74, 29, 1, 74, 30, 1, 74, 56, 1, 74, 57, 1, 74, 58, 1,
            74, 59, 1, 74, 60, 1, 74, 61, 1, 74, 62, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1,
            74, 66, 1, 74, 67, 1, 74, 68, 1, 74, 69, 1, 74, 70, 1, 74, 71, 1, 74, 72, 1,
            74, 73, 1, 74, 74, 1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74, 78, 1, 74, 79, 1,
            74, 80, 1, 74, 81, 1, 74, 82, 1, 74, 83, 1, 74, 84, 1, 74, 85, 1, 74, 86, 1,
            74, 19, 1, 50, 18, 1, 45, 19, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1,
            45, 44, 1, 45, 18, 1, 36, 19, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1,
            36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1,
            36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 18, 1, 35, 19, 1, 35, 25, 1,
            35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1,
            35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1,
            35, 18, 1, 37, 19, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1,
            37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1,
            37, 44, 1, 37, 18, 1, 38, 19, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1,
            38, 36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1,
            38, 43, 1, 38, 44, 1, 38, 18, 1, 39, 19, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1,
            39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1,
            39, 44, 1, 39, 18, 1, 40, 19, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1,
            40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1,
            40, 18, 1, 41, 19, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1,
            41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 18, 1,
            42, 19, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1,
            42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 18, 1, 43, 19, 1,
            43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1,
            43, 18, 1, 44, 19, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1,
            44, 43, 1, 44, 44, 1, 44, 18, 1, 46, 19, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1,
            46, 44, 1, 46, 18, 1, 47, 19, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 18, 1,
            48, 19, 1, 48, 43, 1, 48, 44, 1, 48, 18, 1, 49, 19, 1, 49, 44, 1, 49, 1, 1,
            7, 11, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23,
            1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7,
            34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1,
            7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49,
            1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 0, 1, 123,
            1, 2, 7, 123, 11, 1, 7, 15, 1, 7, 16, 2, 7, 123, 18, 1, 7, 20, 1, 7, 21, 1,
            7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30, 2, 7, 123, 31, 1, 7,
            32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1,
            7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47,
            1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7,
            55, 1, 7, 68, 1, 123, 69, 1, 123, 70, 1, 123, 71, 1, 123, 72, 1, 123, 73, 1,
            123, 74, 1, 123, 75, 1, 123, 76, 1, 123, 77, 1, 123, 78, 1, 123, 79, 1, 123,
            80, 1, 123, 81, 1, 123, 82, 1, 123, 83, 1, 123, 84, 1, 123, 85, 1, 123, 86,
            1, 123, 15, 1, 29, 16, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30,
            1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37,
            1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44,
            1, 29, 0, 1, 75, 1, 1, 75, 2, 1, 75, 3, 1, 75, 4, 1, 75, 5, 1, 75, 6, 1, 75,
            7, 1, 75, 8, 1, 75, 9, 1, 75, 10, 1, 75, 13, 1, 75, 14, 1, 75, 16, 1, 75, 22,
            1, 75, 23, 1, 75, 24, 1, 75, 25, 1, 75, 26, 1, 75, 27, 1, 75, 28, 1, 75, 29,
            1, 75, 30, 1, 75, 56, 1, 75, 57, 1, 75, 58, 1, 75, 59, 1, 75, 60, 1, 75, 61,
            1, 75, 62, 1, 75, 63, 1, 75, 64, 1, 75, 65, 1, 75, 66, 1, 75, 67, 1, 75, 68,
            1, 75, 69, 1, 75, 70, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75,
            1, 75, 76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1, 75, 82,
            1, 75, 83, 1, 75, 84, 1, 75, 85, 1, 75, 86, 1, 75, 0, 1, 164, 1, 1, 164, 3,
            1, 164, 4, 1, 164, 5, 1, 164, 6, 1, 164, 7, 1, 164, 8, 1, 164, 9, 1, 164, 10,
            1, 164, 16, 1, 164, 22, 1, 164, 23, 1, 164, 24, 1, 164, 25, 1, 164, 26, 1,
            164, 27, 1, 164, 28, 1, 164, 29, 1, 164, 30, 1, 164, 0, 1, 163, 1, 1, 163, 3,
            1, 163, 4, 1, 163, 5, 1, 163, 6, 1, 163, 7, 1, 163, 8, 1, 163, 9, 1, 163, 10,
            1, 163, 16, 1, 163, 22, 1, 163, 23, 1, 163, 24, 1, 163, 25, 1, 163, 26, 1,
            163, 27, 1, 163, 28, 1, 163, 29, 1, 163, 30, 1, 163, 2, 1, 166, 2, 1, 165, 0,
            1, 82, 1, 1, 82, 3, 1, 82, 4, 1, 82, 5, 1, 82, 6, 1, 82, 7, 1, 82, 8, 1, 82,
            9, 1, 82, 10, 1, 82, 13, 1, 82, 14, 1, 82, 16, 1, 82, 22, 1, 82, 23, 1, 82,
            24, 1, 82, 25, 1, 82, 26, 1, 82, 27, 1, 82, 28, 1, 82, 29, 1, 82, 30, 1, 82,
            56, 1, 82, 57, 1, 82, 58, 1, 82, 59, 1, 82, 60, 1, 82, 61, 1, 82, 62, 1, 82,
            63, 1, 82, 64, 1, 82, 65, 1, 82, 66, 1, 82, 67, 1, 82, 68, 1, 82, 69, 1, 82,
            70, 1, 82, 71, 1, 82, 72, 1, 82, 73, 1, 82, 74, 1, 82, 75, 1, 82, 76, 1, 82,
            77, 1, 82, 78, 1, 82, 79, 1, 82, 80, 1, 82, 81, 1, 82, 82, 1, 82, 83, 1, 82,
            84, 1, 82, 85, 1, 82, 86, 1, 82, 0, 1, 83, 1, 1, 83, 3, 1, 83, 4, 1, 83, 5,
            1, 83, 6, 1, 83, 7, 1, 83, 8, 1, 83, 9, 1, 83, 10, 1, 83, 13, 1, 83, 14, 1,
            83, 16, 1, 83, 22, 1, 83, 23, 1, 83, 24, 1, 83, 25, 1, 83, 26, 1, 83, 27, 1,
            83, 28, 1, 83, 29, 1, 83, 30, 1, 83, 56, 1, 83, 57, 1, 83, 58, 1, 83, 59, 1,
            83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64, 1, 83, 65, 1, 83, 66, 1,
            83, 67, 1, 83, 68, 1, 83, 69, 1, 83, 70, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1,
            83, 74, 1, 83, 75, 1, 83, 76, 1, 83, 77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1,
            83, 81, 1, 83, 82, 1, 83, 83, 1, 83, 84, 1, 83, 85, 1, 83, 86, 1, 83, 0, 1,
            84, 1, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84, 8, 1, 84, 9,
            1, 84, 10, 1, 84, 13, 1, 84, 14, 1, 84, 16, 1, 84, 22, 1, 84, 23, 1, 84, 24,
            1, 84, 25, 1, 84, 26, 1, 84, 27, 1, 84, 28, 1, 84, 29, 1, 84, 30, 1, 84, 56,
            1, 84, 57, 1, 84, 58, 1, 84, 59, 1, 84, 60, 1, 84, 61, 1, 84, 62, 1, 84, 63,
            1, 84, 64, 1, 84, 65, 1, 84, 66, 1, 84, 67, 1, 84, 68, 1, 84, 69, 1, 84, 70,
            1, 84, 71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1, 84, 75, 1, 84, 76, 1, 84, 77,
            1, 84, 78, 1, 84, 79, 1, 84, 80, 1, 84, 81, 1, 84, 82, 1, 84, 83, 1, 84, 84,
            1, 84, 85, 1, 84, 86, 1, 84, 16, 1, 166, 16, 1, 165, 0, 1, 85, 1, 1, 85, 3,
            1, 85, 4, 1, 85, 5, 1, 85, 6, 1, 85, 7, 1, 85, 8, 1, 85, 9, 1, 85, 10, 1, 85,
            13, 1, 85, 14, 1, 85, 16, 1, 85, 22, 1, 85, 23, 1, 85, 24, 1, 85, 25, 1, 85,
            26, 1, 85, 27, 1, 85, 28, 1, 85, 29, 1, 85, 30, 1, 85, 56, 1, 85, 57, 1, 85,
            58, 1, 85, 59, 1, 85, 60, 1, 85, 61, 1, 85, 62, 1, 85, 63, 1, 85, 64, 1, 85,
            65, 1, 85, 66, 1, 85, 67, 1, 85, 68, 1, 85, 69, 1, 85, 70, 1, 85, 71, 1, 85,
            72, 1, 85, 73, 1, 85, 74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85,
            79, 1, 85, 80, 1, 85, 81, 1, 85, 82, 1, 85, 83, 1, 85, 84, 1, 85, 85, 1, 85,
            86, 1, 85, 0, 1, 81, 1, 1, 81, 3, 1, 81, 4, 1, 81, 5, 1, 81, 6, 1, 81, 7, 1,
            81, 8, 1, 81, 9, 1, 81, 10, 1, 81, 13, 1, 81, 14, 1, 81, 16, 1, 81, 22, 1,
            81, 23, 1, 81, 24, 1, 81, 25, 1, 81, 26, 1, 81, 27, 1, 81, 28, 1, 81, 29, 1,
            81, 30, 1, 81, 56, 1, 81, 57, 1, 81, 58, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1,
            81, 62, 1, 81, 63, 1, 81, 64, 1, 81, 65, 1, 81, 66, 1, 81, 67, 1, 81, 68, 1,
            81, 69, 1, 81, 70, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74, 1, 81, 75, 1,
            81, 76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1, 81, 81, 1, 81, 82, 1,
            81, 83, 1, 81, 84, 1, 81, 85, 1, 81, 86, 1, 81, 16, 1, 174, 15, 1, 223, 16,
            1, 223, 14, 1, 29, 15, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30,
            1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37,
            1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1, 29, 44,
            1, 29, 14, 1, 152, 15, 1, 152, 14, 1, 154, 2147483663, 1, 154, 14, 1, 153,
            15, 1, 153, 14, 1, 156, 14, 1, 68, 15, 1, 68, 16, 1, 68, 15, 1, 221, 16, 1,
            221, 15, 1, 222, 16, 1, 222, 15, 1, 147, 16, 1, 147, 15, 1, 170, 16, 1, 170,
            16, 1, 172, 15, 1, 171, 16, 1, 171, 16, 1, 173, 0, 1, 86, 1, 1, 86, 3, 1, 86,
            4, 1, 86, 5, 1, 86, 6, 1, 86, 7, 1, 86, 8, 1, 86, 9, 1, 86, 10, 1, 86, 13, 1,
            86, 14, 1, 86, 16, 1, 86, 22, 1, 86, 23, 1, 86, 24, 1, 86, 25, 1, 86, 26, 1,
            86, 27, 1, 86, 28, 1, 86, 29, 1, 86, 30, 1, 86, 56, 1, 86, 57, 1, 86, 58, 1,
            86, 60, 1, 86, 61, 1, 86, 62, 1, 86, 63, 1, 86, 64, 1, 86, 65, 1, 86, 66, 1,
            86, 67, 1, 86, 68, 1, 86, 69, 1, 86, 70, 1, 86, 71, 1, 86, 72, 1, 86, 73, 1,
            86, 74, 1, 86, 75, 1, 86, 76, 1, 86, 77, 1, 86, 78, 1, 86, 79, 1, 86, 80, 1,
            86, 81, 1, 86, 82, 1, 86, 83, 1, 86, 84, 1, 86, 85, 1, 86, 86, 1, 86, 89, 1,
            86, 0, 1, 158, 1, 1, 158, 3, 1, 158, 4, 1, 158, 5, 1, 158, 6, 1, 158, 7, 1,
            158, 8, 1, 158, 9, 1, 158, 10, 1, 158, 13, 1, 158, 14, 1, 158, 16, 1, 158,
            22, 1, 158, 23, 1, 158, 24, 1, 158, 25, 1, 158, 26, 1, 158, 27, 1, 158, 28,
            1, 158, 29, 1, 158, 30, 1, 158, 56, 1, 158, 57, 1, 158, 58, 1, 158, 60, 1,
            158, 61, 1, 158, 62, 1, 158, 63, 1, 158, 64, 1, 158, 65, 1, 158, 66, 1, 158,
            67, 1, 158, 68, 1, 158, 69, 1, 158, 70, 1, 158, 71, 1, 158, 72, 1, 158, 73,
            1, 158, 74, 1, 158, 75, 1, 158, 76, 1, 158, 77, 1, 158, 78, 1, 158, 79, 1,
            158, 80, 1, 158, 81, 1, 158, 82, 1, 158, 83, 1, 158, 84, 1, 158, 85, 1, 158,
            86, 1, 158, 0, 1, 157, 1, 1, 157, 3, 1, 157, 4, 1, 157, 5, 1, 157, 6, 1, 157,
            7, 1, 157, 8, 1, 157, 9, 1, 157, 10, 1, 157, 13, 1, 157, 14, 1, 157, 16, 1,
            157, 22, 1, 157, 23, 1, 157, 24, 1, 157, 25, 1, 157, 26, 1, 157, 27, 1, 157,
            28, 1, 157, 29, 1, 157, 30, 1, 157, 56, 1, 157, 57, 1, 157, 58, 1, 157, 60,
            1, 157, 61, 1, 157, 62, 1, 157, 63, 1, 157, 64, 1, 157, 65, 1, 157, 66, 1,
            157, 67, 1, 157, 68, 1, 157, 69, 1, 157, 70, 1, 157, 71, 1, 157, 72, 1, 157,
            73, 1, 157, 74, 1, 157, 75, 1, 157, 76, 1, 157, 77, 1, 157, 78, 1, 157, 79,
            1, 157, 80, 1, 157, 81, 1, 157, 82, 1, 157, 83, 1, 157, 84, 1, 157, 85, 1,
            157, 86, 1, 157, 0, 1, 159, 1, 1, 159, 3, 1, 159, 4, 1, 159, 5, 1, 159, 6, 1,
            159, 7, 1, 159, 8, 1, 159, 9, 1, 159, 10, 1, 159, 13, 1, 159, 14, 1, 159, 16,
            1, 159, 22, 1, 159, 23, 1, 159, 24, 1, 159, 25, 1, 159, 26, 1, 159, 27, 1,
            159, 28, 1, 159, 29, 1, 159, 30, 1, 159, 56, 1, 159, 57, 1, 159, 58, 1, 159,
            60, 1, 159, 61, 1, 159, 62, 1, 159, 63, 1, 159, 64, 1, 159, 65, 1, 159, 66,
            1, 159, 67, 1, 159, 68, 1, 159, 69, 1, 159, 70, 1, 159, 71, 1, 159, 72, 1,
            159, 73, 1, 159, 74, 1, 159, 75, 1, 159, 76, 1, 159, 77, 1, 159, 78, 1, 159,
            79, 1, 159, 80, 1, 159, 81, 1, 159, 82, 1, 159, 83, 1, 159, 84, 1, 159, 85,
            1, 159, 86, 1, 159, 14, 1, 161, 0, 1, 160, 1, 1, 160, 3, 1, 160, 4, 1, 160,
            5, 1, 160, 6, 1, 160, 7, 1, 160, 8, 1, 160, 9, 1, 160, 10, 1, 160, 13, 1,
            160, 14, 1, 160, 16, 1, 160, 22, 1, 160, 23, 1, 160, 24, 1, 160, 25, 1, 160,
            26, 1, 160, 27, 1, 160, 28, 1, 160, 29, 1, 160, 30, 1, 160, 56, 1, 160, 57,
            1, 160, 58, 1, 160, 60, 1, 160, 61, 1, 160, 62, 1, 160, 63, 1, 160, 64, 1,
            160, 65, 1, 160, 66, 1, 160, 67, 1, 160, 68, 1, 160, 69, 1, 160, 70, 1, 160,
            71, 1, 160, 72, 1, 160, 73, 1, 160, 74, 1, 160, 75, 1, 160, 76, 1, 160, 77,
            1, 160, 78, 1, 160, 79, 1, 160, 80, 1, 160, 81, 1, 160, 82, 1, 160, 83, 1,
            160, 84, 1, 160, 85, 1, 160, 86, 1, 160, 0, 1, 73, 1, 1, 73, 3, 1, 73, 4, 1,
            73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 8, 1, 73, 9, 1, 73, 10, 1, 73, 13, 1, 73,
            14, 1, 73, 16, 1, 73, 22, 1, 73, 23, 1, 73, 24, 1, 73, 25, 1, 73, 26, 1, 73,
            27, 1, 73, 28, 1, 73, 29, 1, 73, 30, 1, 73, 56, 1, 73, 57, 1, 73, 58, 1, 73,
            59, 1, 73, 60, 1, 73, 61, 1, 73, 62, 1, 73, 63, 1, 73, 64, 1, 73, 65, 1, 73,
            66, 1, 73, 67, 1, 73, 68, 1, 73, 69, 1, 73, 70, 1, 73, 71, 1, 73, 72, 1, 73,
            73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 79, 1, 73,
            80, 1, 73, 81, 1, 73, 82, 1, 73, 83, 1, 73, 84, 1, 73, 85, 1, 73, 86, 1, 73,
            89, 1, 73, 2, 1, 166, 0, 1, 80, 1, 1, 80, 3, 1, 80, 4, 1, 80, 5, 1, 80, 6, 1,
            80, 7, 1, 80, 8, 1, 80, 9, 1, 80, 10, 1, 80, 13, 1, 80, 14, 1, 80, 16, 1, 80,
            22, 1, 80, 23, 1, 80, 24, 1, 80, 25, 1, 80, 26, 1, 80, 27, 1, 80, 28, 1, 80,
            29, 1, 80, 30, 1, 80, 56, 1, 80, 57, 1, 80, 58, 1, 80, 59, 1, 80, 60, 1, 80,
            61, 1, 80, 62, 1, 80, 63, 1, 80, 64, 1, 80, 65, 1, 80, 66, 1, 80, 67, 1, 80,
            68, 1, 80, 69, 1, 80, 70, 1, 80, 71, 1, 80, 72, 1, 80, 73, 1, 80, 74, 1, 80,
            75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1, 80, 79, 1, 80, 80, 1, 80, 81, 1, 80,
            82, 1, 80, 83, 1, 80, 84, 1, 80, 85, 1, 80, 86, 1, 80, 0, 1, 79, 1, 1, 79, 3,
            1, 79, 4, 1, 79, 5, 1, 79, 6, 1, 79, 7, 1, 79, 8, 1, 79, 9, 1, 79, 10, 1, 79,
            13, 1, 79, 14, 1, 79, 16, 1, 79, 22, 1, 79, 23, 1, 79, 24, 1, 79, 25, 1, 79,
            26, 1, 79, 27, 1, 79, 28, 1, 79, 29, 1, 79, 30, 1, 79, 56, 1, 79, 57, 1, 79,
            58, 1, 79, 59, 1, 79, 60, 1, 79, 61, 1, 79, 62, 1, 79, 63, 1, 79, 64, 1, 79,
            65, 1, 79, 66, 1, 79, 67, 1, 79, 68, 1, 79, 69, 1, 79, 70, 1, 79, 71, 1, 79,
            72, 1, 79, 73, 1, 79, 74, 1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1, 79,
            79, 1, 79, 80, 1, 79, 81, 1, 79, 82, 1, 79, 83, 1, 79, 84, 1, 79, 85, 1, 79,
            86, 1, 79, 0, 1, 78, 1, 1, 78, 3, 1, 78, 4, 1, 78, 5, 1, 78, 6, 1, 78, 7, 1,
            78, 8, 1, 78, 9, 1, 78, 10, 1, 78, 13, 1, 78, 14, 1, 78, 16, 1, 78, 22, 1,
            78, 23, 1, 78, 24, 1, 78, 25, 1, 78, 26, 1, 78, 27, 1, 78, 28, 1, 78, 29, 1,
            78, 30, 1, 78, 56, 1, 78, 57, 1, 78, 58, 1, 78, 59, 1, 78, 60, 1, 78, 61, 1,
            78, 62, 1, 78, 63, 1, 78, 64, 1, 78, 65, 1, 78, 66, 1, 78, 67, 1, 78, 68, 1,
            78, 69, 1, 78, 70, 1, 78, 71, 1, 78, 72, 1, 78, 73, 1, 78, 74, 1, 78, 75, 1,
            78, 76, 1, 78, 77, 1, 78, 78, 1, 78, 79, 1, 78, 80, 1, 78, 81, 1, 78, 82, 1,
            78, 83, 1, 78, 84, 1, 78, 85, 1, 78, 86, 1, 78, 61, 1, 76, 0, 1, 77, 1, 1,
            77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 8, 1, 77, 9, 1, 77, 10,
            1, 77, 13, 1, 77, 14, 1, 77, 16, 1, 77, 22, 1, 77, 23, 1, 77, 24, 1, 77, 25,
            1, 77, 26, 1, 77, 27, 1, 77, 28, 1, 77, 29, 1, 77, 30, 1, 77, 56, 1, 77, 57,
            1, 77, 58, 1, 77, 59, 1, 77, 60, 1, 77, 61, 1, 77, 62, 1, 77, 63, 1, 77, 64,
            1, 77, 65, 1, 77, 66, 1, 77, 67, 1, 77, 68, 1, 77, 69, 1, 77, 70, 1, 77, 71,
            1, 77, 72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77, 77, 1, 77, 78,
            1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 82, 1, 77, 83, 1, 77, 84, 1, 77, 85,
            1, 77, 86, 1, 77, 0, 1, 71, 1, 1, 71, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71,
            7, 1, 71, 8, 1, 71, 9, 1, 71, 10, 1, 71, 13, 1, 71, 14, 1, 71, 16, 1, 71, 22,
            1, 71, 23, 1, 71, 24, 1, 71, 25, 1, 71, 26, 1, 71, 27, 1, 71, 28, 1, 71, 29,
            1, 71, 30, 1, 71, 56, 1, 71, 57, 1, 71, 58, 1, 71, 59, 1, 71, 60, 1, 71, 61,
            1, 71, 62, 1, 71, 63, 1, 71, 64, 1, 71, 65, 1, 71, 66, 1, 71, 67, 1, 71, 68,
            1, 71, 69, 1, 71, 70, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75,
            1, 71, 76, 1, 71, 77, 1, 71, 78, 1, 71, 79, 1, 71, 80, 1, 71, 81, 1, 71, 82,
            1, 71, 83, 1, 71, 84, 1, 71, 85, 1, 71, 86, 1, 71, 0, 1, 70, 1, 1, 70, 3, 1,
            70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 8, 1, 70, 9, 1, 70, 10, 1, 70,
            13, 1, 70, 14, 1, 70, 16, 1, 70, 22, 1, 70, 23, 1, 70, 24, 1, 70, 25, 1, 70,
            26, 1, 70, 27, 1, 70, 28, 1, 70, 29, 1, 70, 30, 1, 70, 56, 1, 70, 57, 1, 70,
            58, 1, 70, 59, 1, 70, 60, 1, 70, 61, 1, 70, 62, 1, 70, 63, 1, 70, 64, 1, 70,
            65, 1, 70, 66, 1, 70, 67, 1, 70, 68, 1, 70, 69, 1, 70, 70, 1, 70, 71, 1, 70,
            72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 77, 1, 70, 78, 1, 70,
            79, 1, 70, 80, 1, 70, 81, 1, 70, 82, 1, 70, 83, 1, 70, 84, 1, 70, 85, 1, 70,
            86, 1, 70, 0, 1, 69, 1, 1, 69, 3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1,
            69, 8, 1, 69, 9, 1, 69, 10, 1, 69, 13, 1, 69, 14, 1, 69, 16, 1, 69, 22, 1,
            69, 23, 1, 69, 24, 1, 69, 25, 1, 69, 26, 1, 69, 27, 1, 69, 28, 1, 69, 29, 1,
            69, 30, 1, 69, 56, 1, 69, 57, 1, 69, 58, 1, 69, 59, 1, 69, 60, 1, 69, 61, 1,
            69, 62, 1, 69, 63, 1, 69, 64, 1, 69, 65, 1, 69, 66, 1, 69, 67, 1, 69, 68, 1,
            69, 69, 1, 69, 70, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1,
            69, 76, 1, 69, 77, 1, 69, 78, 1, 69, 79, 1, 69, 80, 1, 69, 81, 1, 69, 82, 1,
            69, 83, 1, 69, 84, 1, 69, 85, 1, 69, 86, 1, 69, 0, 1, 76, 1, 1, 76, 3, 1, 76,
            4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 8, 1, 76, 9, 1, 76, 10, 1, 76, 13, 1,
            76, 14, 1, 76, 16, 1, 76, 22, 1, 76, 23, 1, 76, 24, 1, 76, 25, 1, 76, 26, 1,
            76, 27, 1, 76, 28, 1, 76, 29, 1, 76, 30, 1, 76, 56, 1, 76, 57, 1, 76, 58, 1,
            76, 60, 1, 76, 61, 1, 76, 62, 1, 76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 66, 1,
            76, 67, 1, 76, 68, 1, 76, 69, 1, 76, 70, 1, 76, 71, 1, 76, 72, 1, 76, 73, 1,
            76, 74, 1, 76, 75, 1, 76, 76, 1, 76, 77, 1, 76, 78, 1, 76, 79, 1, 76, 80, 1,
            76, 81, 1, 76, 82, 1, 76, 83, 1, 76, 84, 1, 76, 85, 1, 76, 86, 1, 76, 0, 1,
            89, 1, 1, 89, 30, 1, 89, 68, 1, 89, 69, 1, 89, 70, 1, 89, 71, 1, 89, 72, 1,
            89, 73, 1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78, 1, 89, 79, 1,
            89, 80, 1, 89, 81, 1, 89, 82, 1, 89, 83, 1, 89, 84, 1, 89, 85, 1, 89, 86, 1,
            89, 89, 1, 89, 0, 1, 175, 1, 1, 175, 30, 1, 175, 68, 1, 175, 69, 1, 175, 70,
            1, 175, 71, 1, 175, 72, 1, 175, 73, 1, 175, 74, 1, 175, 75, 1, 175, 76, 1,
            175, 77, 1, 175, 78, 1, 175, 79, 1, 175, 80, 1, 175, 81, 1, 175, 82, 1, 175,
            83, 1, 175, 84, 1, 175, 85, 1, 175, 86, 1, 175, 89, 1, 175, 13, 1, 88, 16, 1,
            174, 13, 1, 87, 15, 1, 223, 16, 1, 223, 0, 1, 177, 1, 1, 177, 30, 1, 177, 68,
            1, 177, 69, 1, 177, 70, 1, 177, 71, 1, 177, 72, 1, 177, 73, 1, 177, 74, 1,
            177, 75, 1, 177, 76, 1, 177, 77, 1, 177, 78, 1, 177, 79, 1, 177, 80, 1, 177,
            81, 1, 177, 82, 1, 177, 83, 1, 177, 84, 1, 177, 85, 1, 177, 86, 1, 177, 89,
            1, 177, 89, 1, 179, 0, 1, 178, 1, 1, 178, 30, 1, 178, 68, 1, 178, 69, 1, 178,
            70, 1, 178, 71, 1, 178, 72, 1, 178, 73, 1, 178, 74, 1, 178, 75, 1, 178, 76,
            1, 178, 77, 1, 178, 78, 1, 178, 79, 1, 178, 80, 1, 178, 81, 1, 178, 82, 1,
            178, 83, 1, 178, 84, 1, 178, 85, 1, 178, 86, 1, 178, 89, 1, 178, 89, 1, 96,
        ],
        reduce_offsets: &[
            0, 0, 3, 79, 79, 103, 112, 193, 274, 298, 316, 340, 340, 358, 376, 376, 457,
            481, 559, 637, 715, 793, 871, 952, 1033, 1114, 1195, 1276, 1357, 1438, 1519,
            1600, 1606, 1612, 1615, 1699, 1699, 1699, 1705, 1705, 1831, 1831, 1994, 2120,
            2246, 2372, 2498, 2624, 2750, 2876, 3002, 3002, 3002, 3002, 3002, 3002, 3002,
            3002, 3002, 3002, 3002, 3002, 3110, 3113, 3176, 3233, 3290, 3347, 3404, 3461,
            3518, 3575, 3632, 3689, 3746, 3803, 3803, 3809, 3809, 3815, 3821, 3821, 3827,
            3830, 3830, 3911, 3911, 4037, 4037, 4052, 4112, 4172, 4172, 4172, 4232, 4235,
            4319, 4319, 4322, 4370, 4451, 4532, 4550, 4610, 4613, 4613, 4637, 4715, 4793,
            4871, 4949, 4955, 4958, 5006, 5006, 5087, 5108, 5186, 5195, 5198, 5276, 5291,
            5297, 5303, 5312, 5324, 5336, 5342, 5342, 5345, 5345, 5453, 5459, 5462, 5474,
            5480, 5480, 5492, 5498, 5498, 5504, 5507, 5507, 5510, 5513, 5513, 5537, 5540,
            5546, 5549, 5549, 5555, 5555, 5681, 5681, 5744, 5744, 5750, 5750, 5750, 5876,
            5876, 5876, 6002, 6002, 6128, 6254, 6380, 6488, 6596, 6704, 6812, 6920, 7028,
            7136, 7244, 7352, 7460, 7523, 7523, 7529, 7529, 7529, 7529, 7529, 7547, 7547,
            7571, 7571, 7625, 7625, 7700, 7700, 7775, 7775, 7850, 7850, 7904, 7904, 7952,
            7952, 8000, 8000, 8042, 8042, 8084, 8084, 8126, 8126, 8168, 8168, 8198, 8198,
            8228, 8228, 8249, 8249, 8267, 8267, 8282, 8282, 8294, 8312, 8312, 8312, 8312,
            8336, 8336, 8390, 8390, 8444, 8444, 8492, 8492, 8540, 8540, 8582, 8582, 8624,
            8624, 8666, 8666, 8708, 8708, 8738, 8738, 8768, 8768, 8789, 8789, 8807, 8807,
            8822, 8822, 8834, 8837, 8837, 8837, 8837, 8837, 8858, 8858, 8909, 8909, 8960,
            8960, 9005, 9005, 9050, 9050, 9089, 9089, 9128, 9128, 9167, 9167, 9206, 9206,
            9233, 9233, 9260, 9260, 9278, 9278, 9293, 9293, 9305, 9305, 9314, 9317, 9317,
            9329, 9347, 9356, 9359, 9359, 9383, 9407, 9413, 9419, 9425, 9431, 9440, 9446,
            9446, 9446, 9452, 9452, 9452, 9452, 9452, 9476, 9476, 9530, 9530, 9584, 9584,
            9632, 9632, 9680, 9680, 9722, 9722, 9764, 9764, 9806, 9806, 9848, 9848, 9878,
            9878, 9908, 9908, 9929, 9929, 9947, 9947, 9962, 9962, 9974, 9980, 9983, 9986,
            9992, 9992, 10040, 10040, 10040, 10040, 10064, 10064, 10118, 10118, 10172,
            10172, 10220, 10220, 10268, 10268, 10310, 10310, 10352, 10352, 10394, 10394,
            10436, 10436, 10466, 10466, 10496, 10496, 10517, 10517, 10535, 10535, 10550,
            10550, 10562, 10568, 10568, 10568, 10568, 10568, 10592, 10592, 10646, 10646,
            10700, 10700, 10748, 10748, 10796, 10796, 10838, 10838, 10880, 10880, 10922,
            10922, 10964, 10964, 10994, 10994, 11024, 11024, 11045, 11045, 11063, 11063,
            11078, 11078, 11090, 11096, 11102, 11108, 11177, 11177, 11333, 11336, 11513,
            11513, 11627, 11789, 11789, 11792, 11792, 11792, 11792, 11792, 11813, 11813,
            11864, 11864, 11915, 11915, 11960, 11960, 12005, 12005, 12044, 12044, 12083,
            12083, 12122, 12122, 12161, 12161, 12188, 12188, 12215, 12215, 12233, 12233,
            12248, 12248, 12260, 12260, 12269, 12269, 12269, 12269, 12269, 12269, 12269,
            12269, 12269, 12269, 12269, 12269, 12269, 12269, 12269, 12269, 12269, 12269,
            12383, 12383, 12383, 12383, 12560, 12623, 12623, 12623, 12623, 12785, 12845,
            12905, 12905, 12908, 12911, 12911, 12911, 12911, 13070, 13070, 13229, 13229,
            13388, 13391, 13394, 13394, 13553, 13712, 13715, 13721, 13721, 13721, 13784,
            13784, 13790, 13796, 13796, 13802, 13805, 13805, 13814, 13820, 13826, 13832,
            13838, 13841, 13841, 13847, 13850, 13850, 14009, 14165, 14321, 14477, 14480,
            14636, 14636, 14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798,
            14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798, 14798,
            14798, 14801, 14801, 14801, 14801, 14801, 14801, 14801, 14960, 15119, 15278,
            15281, 15281, 15440, 15599, 15758, 15917, 16073, 16073, 16142, 16211, 16211,
            16211, 16214, 16217, 16226, 16295, 16298, 16367, 16370,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = Token;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u16;
    type ReduceRules = ::rusty_lr::parser::table::ArrayVec<u8, 2usize>;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = true;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = false;
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                let rows = &Self::__ROWS;
                let num_rules = 225usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(rows.rule_names[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: rows.rule_lengths[i] as usize,
                        });
                }
                let num_states = 581usize;
                let mut state_rows = Vec::with_capacity(num_states);
                for i in 0..num_states {
                    let term_start = rows.shift_term_offsets[i] as usize;
                    let term_end = rows.shift_term_offsets[i + 1] as usize;
                    let mut shift_goto_map_term = Vec::with_capacity(
                        term_end - term_start,
                    );
                    for idx in term_start..term_end {
                        let val = rows.shift_term_data[idx];
                        let term_class = TerminalClasses::from_usize(
                            (val & 0x7fff) as usize,
                        );
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr::parser::table::IntermediateShift::new(
                                    state,
                                    push,
                                ),
                            ));
                    }
                    let nonterm_start = rows.shift_nonterm_offsets[i] as usize;
                    let nonterm_end = rows.shift_nonterm_offsets[i + 1] as usize;
                    let mut shift_goto_map_nonterm = Vec::with_capacity(
                        nonterm_end - nonterm_start,
                    );
                    for idx in nonterm_start..nonterm_end {
                        let val = rows.shift_nonterm_data[idx];
                        let nonterm = NonTerminals::from_usize((val & 0x7fff) as usize);
                        let state = ((val >> 15) & 0xffff) as usize;
                        let push = (val >> 31) != 0;
                        shift_goto_map_nonterm
                            .push((
                                nonterm,
                                ::rusty_lr::parser::table::IntermediateShift::new(
                                    state,
                                    push,
                                ),
                            ));
                    }
                    let reduce_start = rows.reduce_offsets[i] as usize;
                    let reduce_end = rows.reduce_offsets[i + 1] as usize;
                    let mut reduce_map = Vec::new();
                    let mut shift_first_terms = Vec::new();
                    let mut idx = reduce_start;
                    while idx < reduce_end {
                        let term_val = rows.reduce_data[idx];
                        let term_class = TerminalClasses::from_usize(
                            (term_val & 0x7fff) as usize,
                        );
                        if (term_val >> 31) != 0 {
                            shift_first_terms.push(term_class);
                        }
                        let len = rows.reduce_data[idx + 1] as usize;
                        let mut rules = Vec::with_capacity(len);
                        for r_idx in 0..len {
                            rules.push(rows.reduce_data[idx + 2 + r_idx] as usize);
                        }
                        reduce_map.push((term_class, rules));
                        idx += 2 + len;
                    }
                    let intermediate = ::rusty_lr::parser::state::IntermediateState {
                        shift_goto_map_term,
                        shift_goto_map_nonterm,
                        reduce_map,
                        shift_first_terms,
                        chain: None,
                        ruleset: Vec::new(),
                    };
                    state_rows.push(intermediate);
                }
                static CHAIN_STATE_META: &[u16] = &[491, 492, 2, 555, 556, 2];
                static CHAIN_STEPS: &[u16] = &[32768, 16, 61, 1];
                let mut chain_step_cursor = 0usize;
                for meta in CHAIN_STATE_META.chunks_exact(3) {
                    let state_idx = meta[0] as usize;
                    let target = meta[1] as usize;
                    let len = meta[2] as usize;
                    let mut steps = Vec::with_capacity(len);
                    for &raw in &CHAIN_STEPS[chain_step_cursor..chain_step_cursor + len]
                    {
                        let term_class = TerminalClasses::from_usize(
                            (raw & 0x7fff) as usize,
                        );
                        let push = (raw >> 15) != 0;
                        steps.push((term_class, push));
                    }
                    chain_step_cursor += len;
                    state_rows[state_idx].chain = Some(::rusty_lr::parser::state::IntermediateChain {
                        steps,
                        target,
                    });
                }
                ::rusty_lr::parser::table::IntermediateTables {
                    state_rows,
                    rules,
                }
                    .into()
            })
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (5, 0, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 0, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 0, 0)
    }
}

// ==============================Generated Codes End===============================
        