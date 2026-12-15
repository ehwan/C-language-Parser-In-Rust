
// ================================User Codes Begin================================
#![allow(non_camel_case_types)]
use std::collections::HashMap;
use super::declarator;
use super::declarator::Declarator;
use super::expression;
use super::expression::Expression;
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
fn unary_expr(op: expression::ExprUnaryOperator, src: Expression) -> Expression {
    Expression::Unary(expression::ExprUnary {
        op,
        src: Box::new(src),
    })
}
fn binary_expr(
    op: expression::ExprBinaryOperator,
    lhs: Expression,
    rhs: Expression,
) -> Expression {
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
# of states: 842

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
53: assignment_expression -> unary_expression assign assignment_expression
54: assignment_expression -> unary_expression mul_assign assignment_expression
55: assignment_expression -> unary_expression div_assign assignment_expression
56: assignment_expression -> unary_expression mod_assign assignment_expression
57: assignment_expression -> unary_expression add_assign assignment_expression
58: assignment_expression -> unary_expression sub_assign assignment_expression
59: assignment_expression -> unary_expression left_assign assignment_expression
60: assignment_expression -> unary_expression right_assign assignment_expression
61: assignment_expression -> unary_expression and_assign assignment_expression
62: assignment_expression -> unary_expression xor_assign assignment_expression
63: assignment_expression -> unary_expression or_assign assignment_expression
64: expression -> assignment_expression
65: expression -> expression comma assignment_expression
66: initializer -> assignment_expression
67: initializer -> lbrace $sep(initializer, comma, +) comma? rbrace
68: labeled_statement -> ident colon statement
69: labeled_statement -> case conditional_expression colon statement
70: labeled_statement -> default colon statement
71: statement_or_declaration -> statement
72: statement_or_declaration -> declaration
73: scope_empty -> 
74: scope_enter -> lbrace scope_empty
75: compound_statement -> scope_enter statement_or_declaration* rbrace
76: expression_statement -> semicolon
77: expression_statement -> expression semicolon
78: selection_statement -> if_ lparen expression rparen statement
79: selection_statement -> if_ lparen expression rparen statement else_ statement
80: selection_statement -> switch lparen expression rparen statement
81: declaration_or_expression -> declaration
82: declaration_or_expression -> expression_statement
83: iteration_statement -> while_ lparen expression rparen statement
84: iteration_statement -> do_ statement while_ lparen expression rparen semicolon
85: iteration_statement -> for_ lparen declaration_or_expression expression_statement expression? rparen statement
86: jump_statement -> goto_ ident semicolon
87: jump_statement -> continue_ semicolon
88: jump_statement -> break_ semicolon
89: jump_statement -> return_ expression? semicolon
90: declaration -> declaration_specifier+? ($sep(init_declarator, comma, +))? semicolon
91: function_definition -> declaration_specifier+? declarator compound_statement
92: function_definition -> declarator compound_statement
93: statement -> labeled_statement
94: statement -> compound_statement
95: statement -> expression_statement
96: statement -> selection_statement
97: statement -> iteration_statement
98: statement -> jump_statement
99: external_declaration -> function_definition
100: external_declaration -> declaration
101: translation_unit -> external_declaration*
102: type_qualifier -> const_
103: type_qualifier -> volatile
104: declarator -> direct_declarator
105: declarator -> star type_qualifier* declarator
106: direct_declarator -> ident
107: direct_declarator -> lparen declarator rparen
108: direct_declarator -> direct_declarator lbracket conditional_expression rbracket
109: direct_declarator -> direct_declarator lbracket rbracket
110: direct_declarator -> direct_declarator lparen parameter_type_list rparen
111: direct_declarator -> direct_declarator lparen rparen
112: abstract_declarator -> star type_qualifier* abstract_declarator
113: abstract_declarator -> star type_qualifier*
114: abstract_declarator -> direct_abstract_declarator
115: direct_abstract_declarator -> lparen abstract_declarator rparen
116: direct_abstract_declarator -> lbracket rbracket
117: direct_abstract_declarator -> lbracket conditional_expression rbracket
118: direct_abstract_declarator -> direct_abstract_declarator lbracket rbracket
119: direct_abstract_declarator -> direct_abstract_declarator lbracket conditional_expression rbracket
120: direct_abstract_declarator -> lparen rparen
121: direct_abstract_declarator -> lparen parameter_type_list rparen
122: direct_abstract_declarator -> direct_abstract_declarator lparen rparen
123: direct_abstract_declarator -> direct_abstract_declarator lparen parameter_type_list rparen
124: specifier_qualifier -> type_qualifier
125: specifier_qualifier -> type_specifier
126: type_name -> specifier_qualifier+? abstract_declarator?
127: type_specifier -> void_
128: type_specifier -> char_
129: type_specifier -> short_
130: type_specifier -> int_
131: type_specifier -> long_
132: type_specifier -> float_
133: type_specifier -> double_
134: type_specifier -> signed
135: type_specifier -> unsigned
136: type_specifier -> ident
137: type_specifier -> struct_or_union_specifier
138: type_specifier -> enum_specifier
139: storage_class_specifier -> typedef
140: storage_class_specifier -> extern_
141: storage_class_specifier -> static_
142: storage_class_specifier -> auto
143: storage_class_specifier -> register
144: declaration_specifier -> storage_class_specifier
145: declaration_specifier -> type_specifier
146: declaration_specifier -> type_qualifier
147: parameter_declaration -> declaration_specifier+? declarator
148: parameter_declaration -> declaration_specifier+? abstract_declarator
149: parameter_declaration -> declaration_specifier+?
150: parameter_type_list -> $sep(parameter_declaration, comma, +)
151: parameter_type_list -> $sep(parameter_declaration, comma, +) comma ellipsis
152: struct_or_union -> struct_
153: struct_or_union -> union_
154: struct_declarator -> declarator
155: struct_declarator -> declarator? colon conditional_expression
156: struct_declaration -> specifier_qualifier+? $sep(struct_declarator, comma, +) semicolon
157: struct_or_union_specifier -> struct_or_union Ident? lbrace struct_declaration* rbrace
158: struct_or_union_specifier -> struct_or_union ident
159: enum_specifier -> enum_ Ident? lbrace $sep(enumerator, comma, +) comma? rbrace
160: enum_specifier -> enum_ ident
161: enumerator -> ident (assign, conditional_expression)?
162: init_declarator -> declarator (assign, initializer)?
163: $sep(assignment_expression, comma, +) -> assignment_expression
164: $sep(assignment_expression, comma, +) -> $sep(assignment_expression, comma, +) comma assignment_expression
165: $sep(assignment_expression, comma, *) -> $sep(assignment_expression, comma, +)
166: $sep(assignment_expression, comma, *) -> 
167: $sep(initializer, comma, +) -> initializer
168: $sep(initializer, comma, +) -> $sep(initializer, comma, +) comma initializer
169: $sep(initializer, comma, +) -> $sep(initializer, comma, +)
170: comma? -> comma
171: comma? -> 
172: statement_or_declaration+ -> statement_or_declaration
173: statement_or_declaration+ -> statement_or_declaration+ statement_or_declaration
174: statement_or_declaration* -> statement_or_declaration+
175: statement_or_declaration* -> 
176: expression? -> expression
177: expression? -> 
178: declaration_specifier+ -> declaration_specifier
179: declaration_specifier+ -> declaration_specifier+ declaration_specifier
180: declaration_specifier+? -> declaration_specifier+
181: $sep(init_declarator, comma, +) -> init_declarator
182: $sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +) comma init_declarator
183: $sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +)
184: ($sep(init_declarator, comma, +))? -> $sep(init_declarator, comma, +)
185: ($sep(init_declarator, comma, +))? -> 
186: external_declaration+ -> external_declaration
187: external_declaration+ -> external_declaration+ external_declaration
188: external_declaration* -> external_declaration+
189: external_declaration* -> 
190: type_qualifier+ -> type_qualifier
191: type_qualifier+ -> type_qualifier+ type_qualifier
192: type_qualifier* -> type_qualifier+
193: type_qualifier* -> 
194: specifier_qualifier+ -> specifier_qualifier
195: specifier_qualifier+ -> specifier_qualifier+ specifier_qualifier
196: specifier_qualifier+? -> specifier_qualifier+
197: abstract_declarator? -> abstract_declarator
198: abstract_declarator? -> 
199: $sep(parameter_declaration, comma, +) -> parameter_declaration
200: $sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +) comma parameter_declaration
201: $sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +)
202: declarator? -> declarator
203: declarator? -> 
204: $sep(struct_declarator, comma, +) -> struct_declarator
205: $sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +) comma struct_declarator
206: $sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +)
207: Ident? -> ident
208: Ident? -> 
209: struct_declaration+ -> struct_declaration
210: struct_declaration+ -> struct_declaration+ struct_declaration
211: struct_declaration* -> struct_declaration+
212: struct_declaration* -> 
213: $sep(enumerator, comma, +) -> enumerator
214: $sep(enumerator, comma, +) -> $sep(enumerator, comma, +) comma enumerator
215: $sep(enumerator, comma, +) -> $sep(enumerator, comma, +)
216: (assign, conditional_expression) -> assign conditional_expression
217: (assign, conditional_expression)? -> (assign, conditional_expression)
218: (assign, conditional_expression)? -> 
219: (assign, initializer) -> assign initializer
220: (assign, initializer)? -> (assign, initializer)
221: (assign, initializer)? -> 
222: Augmented -> VirtualStart(0) translation_unit eof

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
>;
#[allow(non_camel_case_types, dead_code)]
pub type translation_unitBfsContext = ::rusty_lr::parser::nondeterministic::BfsContext<
    Parser,
    Data,
    translation_unitExtracter,
    u16,
    2usize,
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
    expression,
    initializer,
    labeled_statement,
    statement_or_declaration,
    scope_empty,
    scope_enter,
    compound_statement,
    expression_statement,
    selection_statement,
    declaration_or_expression,
    iteration_statement,
    jump_statement,
    declaration,
    function_definition,
    statement,
    external_declaration,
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
    parameter_type_list,
    struct_or_union,
    struct_declarator,
    struct_declaration,
    struct_or_union_specifier,
    enum_specifier,
    enumerator,
    init_declarator,
    _assignment_expressionSepPlusInner45,
    _assignment_expressionSepStar46,
    _initializerSepPlusInner47,
    _initializerSepPlus48,
    _commaQuestion49,
    _statement_or_declarationPlusInner50,
    _statement_or_declarationStar51,
    _expressionQuestion52,
    _declaration_specifierPlusInner53,
    _declaration_specifierPlusLazy54,
    _init_declaratorSepPlusInner55,
    _init_declaratorSepPlus56,
    __init_declaratorSepPlus56Question57,
    _external_declarationPlusInner58,
    _external_declarationStar59,
    _type_qualifierPlusInner60,
    _type_qualifierStar61,
    _specifier_qualifierPlusInner62,
    _specifier_qualifierPlusLazy63,
    _abstract_declaratorQuestion64,
    _parameter_declarationSepPlusInner65,
    _parameter_declarationSepPlus66,
    _declaratorQuestion67,
    _struct_declaratorSepPlusInner68,
    _struct_declaratorSepPlus69,
    _IdentQuestion70,
    _struct_declarationPlusInner71,
    _struct_declarationStar72,
    _enumeratorSepPlusInner73,
    _enumeratorSepPlus74,
    _Group75,
    __Group75Question76,
    _Group77,
    __Group77Question78,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 79usize, "Non-terminal index {} is out of bounds (max {})", value,
            79usize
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
            NonTerminals::expression => "expression",
            NonTerminals::initializer => "initializer",
            NonTerminals::labeled_statement => "labeled_statement",
            NonTerminals::statement_or_declaration => "statement_or_declaration",
            NonTerminals::scope_empty => "scope_empty",
            NonTerminals::scope_enter => "scope_enter",
            NonTerminals::compound_statement => "compound_statement",
            NonTerminals::expression_statement => "expression_statement",
            NonTerminals::selection_statement => "selection_statement",
            NonTerminals::declaration_or_expression => "declaration_or_expression",
            NonTerminals::iteration_statement => "iteration_statement",
            NonTerminals::jump_statement => "jump_statement",
            NonTerminals::declaration => "declaration",
            NonTerminals::function_definition => "function_definition",
            NonTerminals::statement => "statement",
            NonTerminals::external_declaration => "external_declaration",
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
            NonTerminals::parameter_type_list => "parameter_type_list",
            NonTerminals::struct_or_union => "struct_or_union",
            NonTerminals::struct_declarator => "struct_declarator",
            NonTerminals::struct_declaration => "struct_declaration",
            NonTerminals::struct_or_union_specifier => "struct_or_union_specifier",
            NonTerminals::enum_specifier => "enum_specifier",
            NonTerminals::enumerator => "enumerator",
            NonTerminals::init_declarator => "init_declarator",
            NonTerminals::_assignment_expressionSepPlusInner45 => {
                "$sep(assignment_expression, comma, +)"
            }
            NonTerminals::_assignment_expressionSepStar46 => {
                "$sep(assignment_expression, comma, *)"
            }
            NonTerminals::_initializerSepPlusInner47 => "$sep(initializer, comma, +)",
            NonTerminals::_initializerSepPlus48 => "$sep(initializer, comma, +)",
            NonTerminals::_commaQuestion49 => "comma?",
            NonTerminals::_statement_or_declarationPlusInner50 => {
                "statement_or_declaration+"
            }
            NonTerminals::_statement_or_declarationStar51 => "statement_or_declaration*",
            NonTerminals::_expressionQuestion52 => "expression?",
            NonTerminals::_declaration_specifierPlusInner53 => "declaration_specifier+",
            NonTerminals::_declaration_specifierPlusLazy54 => "declaration_specifier+?",
            NonTerminals::_init_declaratorSepPlusInner55 => {
                "$sep(init_declarator, comma, +)"
            }
            NonTerminals::_init_declaratorSepPlus56 => "$sep(init_declarator, comma, +)",
            NonTerminals::__init_declaratorSepPlus56Question57 => {
                "($sep(init_declarator, comma, +))?"
            }
            NonTerminals::_external_declarationPlusInner58 => "external_declaration+",
            NonTerminals::_external_declarationStar59 => "external_declaration*",
            NonTerminals::_type_qualifierPlusInner60 => "type_qualifier+",
            NonTerminals::_type_qualifierStar61 => "type_qualifier*",
            NonTerminals::_specifier_qualifierPlusInner62 => "specifier_qualifier+",
            NonTerminals::_specifier_qualifierPlusLazy63 => "specifier_qualifier+?",
            NonTerminals::_abstract_declaratorQuestion64 => "abstract_declarator?",
            NonTerminals::_parameter_declarationSepPlusInner65 => {
                "$sep(parameter_declaration, comma, +)"
            }
            NonTerminals::_parameter_declarationSepPlus66 => {
                "$sep(parameter_declaration, comma, +)"
            }
            NonTerminals::_declaratorQuestion67 => "declarator?",
            NonTerminals::_struct_declaratorSepPlusInner68 => {
                "$sep(struct_declarator, comma, +)"
            }
            NonTerminals::_struct_declaratorSepPlus69 => {
                "$sep(struct_declarator, comma, +)"
            }
            NonTerminals::_IdentQuestion70 => "Ident?",
            NonTerminals::_struct_declarationPlusInner71 => "struct_declaration+",
            NonTerminals::_struct_declarationStar72 => "struct_declaration*",
            NonTerminals::_enumeratorSepPlusInner73 => "$sep(enumerator, comma, +)",
            NonTerminals::_enumeratorSepPlus74 => "$sep(enumerator, comma, +)",
            NonTerminals::_Group75 => "(assign, conditional_expression)",
            NonTerminals::__Group75Question76 => "(assign, conditional_expression)?",
            NonTerminals::_Group77 => "(assign, initializer)",
            NonTerminals::__Group77Question78 => "(assign, initializer)?",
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
            NonTerminals::expression => None,
            NonTerminals::initializer => None,
            NonTerminals::labeled_statement => None,
            NonTerminals::statement_or_declaration => None,
            NonTerminals::scope_empty => None,
            NonTerminals::scope_enter => None,
            NonTerminals::compound_statement => None,
            NonTerminals::expression_statement => None,
            NonTerminals::selection_statement => None,
            NonTerminals::declaration_or_expression => None,
            NonTerminals::iteration_statement => None,
            NonTerminals::jump_statement => None,
            NonTerminals::declaration => None,
            NonTerminals::function_definition => None,
            NonTerminals::statement => None,
            NonTerminals::external_declaration => None,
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
            NonTerminals::parameter_type_list => None,
            NonTerminals::struct_or_union => None,
            NonTerminals::struct_declarator => None,
            NonTerminals::struct_declaration => None,
            NonTerminals::struct_or_union_specifier => None,
            NonTerminals::enum_specifier => None,
            NonTerminals::enumerator => None,
            NonTerminals::init_declarator => None,
            NonTerminals::_assignment_expressionSepPlusInner45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_assignment_expressionSepStar46 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_initializerSepPlusInner47 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_initializerSepPlus48 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_commaQuestion49 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_statement_or_declarationPlusInner50 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_statement_or_declarationStar51 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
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
            NonTerminals::_external_declarationPlusInner58 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_external_declarationStar59 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_type_qualifierPlusInner60 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_type_qualifierStar61 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_specifier_qualifierPlusInner62 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_specifier_qualifierPlusLazy63 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_abstract_declaratorQuestion64 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_parameter_declarationSepPlusInner65 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_parameter_declarationSepPlus66 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_declaratorQuestion67 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_struct_declaratorSepPlusInner68 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_struct_declaratorSepPlus69 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_IdentQuestion70 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_struct_declarationPlusInner71 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_struct_declarationStar72 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_enumeratorSepPlusInner73 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_enumeratorSepPlus74 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group75 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group75Question76 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group77 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group77Question78 => {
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
    Empty,
}
pub type Data = __RustyLRData<
    Token,
    ::std::boxed::Box<Expression>,
    ::std::boxed::Box<Statement>,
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
    Vec<Statement>,
    Option<Expression>,
    Vec<declarator::DeclarationSpecifier>,
    Vec<declarator::DeclInit>,
    Option<Vec<declarator::DeclInit>>,
    Vec<declarator::TypeQualifier>,
    Vec<declarator::SpecifierQualifier>,
    Option<Declarator>,
    Vec<declarator::ParameterDeclaration>,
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
            Data::__variant3(val) => Some(val),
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
    ///Constant -> constant_character
    #[inline]
    fn reduce_Constant_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_character = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantCharacter(constant_character) = constant_character else {
                unreachable!()
            };
            Expression::ConstantCharacter(expression::ExprConstantCharacter {
                value: constant_character,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_integer
    #[inline]
    fn reduce_Constant_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_integer = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantInteger(constant_integer) = constant_integer else {
                unreachable!()
            };
            Expression::ConstantInteger(expression::ExprConstantInteger {
                value: constant_integer,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_long
    #[inline]
    fn reduce_Constant_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_long = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantLong(constant_long) = constant_long else {
                unreachable!()
            };
            Expression::ConstantLong(expression::ExprConstantLong {
                value: constant_long,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_unsigned_integer
    #[inline]
    fn reduce_Constant_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_unsigned_integer = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantUnsignedInteger(constant_unsigned_integer) = constant_unsigned_integer
            else { unreachable!() };
            Expression::ConstantUnsignedInteger(expression::ExprConstantUnsignedInteger {
                value: constant_unsigned_integer,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_unsigned_long
    #[inline]
    fn reduce_Constant_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_unsigned_long = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantUnsignedLong(constant_unsigned_long) = constant_unsigned_long
            else { unreachable!() };
            Expression::ConstantUnsignedLong(expression::ExprConstantUnsignedLong {
                value: constant_unsigned_long,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_float
    #[inline]
    fn reduce_Constant_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_float = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantFloat(constant_float) = constant_float else {
                unreachable!()
            };
            Expression::ConstantFloat(expression::ExprConstantFloat {
                value: constant_float,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Constant -> constant_double
    #[inline]
    fn reduce_Constant_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut constant_double = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::ConstantDouble(constant_double) = constant_double else {
                unreachable!()
            };
            Expression::ConstantDouble(expression::ExprConstantDouble {
                value: constant_double,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> ident
    #[inline]
    fn reduce_primary_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::Identifier(ident) = ident else { unreachable!() };
            if data.is_typename(&ident) {
                return Err(ParseSemanticError::TypeNameAsExpression(ident));
            }
            Expression::Identifier(expression::ExprIdentifier {
                name: ident,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> string_literal
    #[inline]
    fn reduce_primary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut string_literal = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::StringLiteral(string_literal) = string_literal else {
                unreachable!()
            };
            Expression::String(expression::ExprString {
                value: string_literal,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> lparen expression rparen
    #[inline]
    fn reduce_primary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = expression;
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression lbracket expression rbracket
    #[inline]
    fn reduce_postfix_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Expression::Bracket(expression::ExprBracket {
                src: Box::new(postfix_expression),
                index: Box::new(expression),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression lparen $sep(assignment_expression, comma, *) rparen
    #[inline]
    fn reduce_postfix_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant19(_)))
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
        __data_stack.pop();
        let mut args = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Expression::Paren(expression::ExprParen {
                src: Box::new(postfix_expression),
                args,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression dot ident
    #[inline]
    fn reduce_postfix_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut member = __rustylr_data_2;
        let __res = {
            Expression::Member(expression::ExprMember {
                src: Box::new(postfix_expression),
                member,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression ptr_op ident
    #[inline]
    fn reduce_postfix_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut member = __rustylr_data_2;
        let __res = {
            Expression::Arrow(expression::ExprArrow {
                src: Box::new(postfix_expression),
                member,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression inc_op
    #[inline]
    fn reduce_postfix_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            unary_expr(expression::ExprUnaryOperator::IncrementPost, postfix_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///postfix_expression -> postfix_expression dec_op
    #[inline]
    fn reduce_postfix_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            unary_expr(expression::ExprUnaryOperator::DecrementPost, postfix_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> postfix_expression
    #[inline]
    fn reduce_unary_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut postfix_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = postfix_expression;
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> inc_op unary_expression
    #[inline]
    fn reduce_unary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut unary_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::IncrementPre, unary_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> dec_op unary_expression
    #[inline]
    fn reduce_unary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut unary_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::DecrementPre, unary_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> ampersand cast_expression
    #[inline]
    fn reduce_unary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::AddressOf, cast_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> star cast_expression
    #[inline]
    fn reduce_unary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::Dereference, cast_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> plus cast_expression
    #[inline]
    fn reduce_unary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { unary_expr(expression::ExprUnaryOperator::Plus, cast_expression) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> minus cast_expression
    #[inline]
    fn reduce_unary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::Minus, cast_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> tilde cast_expression
    #[inline]
    fn reduce_unary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::BitwiseNot, cast_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> exclamation cast_expression
    #[inline]
    fn reduce_unary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            unary_expr(expression::ExprUnaryOperator::LogicalNot, cast_expression)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> sizeof unary_expression
    #[inline]
    fn reduce_unary_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut unary_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Expression::SizeofExpr(expression::ExprSizeOfExpr {
                expr: Box::new(unary_expression),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> sizeof lparen type_name rparen
    #[inline]
    fn reduce_unary_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut type_name = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Expression::SizeofType(expression::ExprSizeOfType {
                typename: type_name,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///cast_expression -> unary_expression
    #[inline]
    fn reduce_cast_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut unary_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = unary_expression;
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///cast_expression -> lparen type_name rparen cast_expression
    #[inline]
    fn reduce_cast_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut cast_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut type_name = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Expression::Cast(expression::ExprCast {
                src: Box::new(cast_expression),
                typename: type_name,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression star binary_expression
    #[inline]
    fn reduce_binary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Mul, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression slash binary_expression
    #[inline]
    fn reduce_binary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Div, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression percent binary_expression
    #[inline]
    fn reduce_binary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Mod, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression plus binary_expression
    #[inline]
    fn reduce_binary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Add, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression minus binary_expression
    #[inline]
    fn reduce_binary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Sub, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression left_op binary_expression
    #[inline]
    fn reduce_binary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::ShiftLeft, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression right_op binary_expression
    #[inline]
    fn reduce_binary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::ShiftRight, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression less binary_expression
    #[inline]
    fn reduce_binary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::LessThan, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression greater binary_expression
    #[inline]
    fn reduce_binary_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::GreaterThan, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression le binary_expression
    #[inline]
    fn reduce_binary_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::LessThanOrEqual, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression ge binary_expression
    #[inline]
    fn reduce_binary_expression_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::GreaterThanOrEqual, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression eq binary_expression
    #[inline]
    fn reduce_binary_expression_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::Equal, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression ne binary_expression
    #[inline]
    fn reduce_binary_expression_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::NotEqual, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression ampersand binary_expression
    #[inline]
    fn reduce_binary_expression_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::BitwiseAnd, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression caret binary_expression
    #[inline]
    fn reduce_binary_expression_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::BitwiseXor, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression pipe binary_expression
    #[inline]
    fn reduce_binary_expression_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::BitwiseOr, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression and_op binary_expression
    #[inline]
    fn reduce_binary_expression_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::LogicalAnd, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///binary_expression -> binary_expression or_op binary_expression
    #[inline]
    fn reduce_binary_expression_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::LogicalOr, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///conditional_expression -> binary_expression
    #[inline]
    fn reduce_conditional_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut binary_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = binary_expression;
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///conditional_expression -> binary_expression question expression colon conditional_expression
    #[inline]
    fn reduce_conditional_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut else_expr = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut then_expr = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Expression::Conditional(expression::ExprConditional {
                cond: Box::new(cond),
                then_expr: Box::new(then_expr),
                else_expr: Box::new(else_expr),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::Assign(false), lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression mul_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::MulAssign, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression div_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::DivAssign, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression mod_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::ModAssign, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression add_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::AddAssign, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression sub_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(expression::ExprBinaryOperator::SubAssign, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression left_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::ShiftLeftAssign, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression right_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::ShiftRightAssign, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression and_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::BitwiseAndAssign, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression xor_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::BitwiseXorAssign, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///assignment_expression -> unary_expression or_assign assignment_expression
    #[inline]
    fn reduce_assignment_expression_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(expression::ExprBinaryOperator::BitwiseOrAssign, lhs, rhs)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///expression -> expression comma assignment_expression
    #[inline]
    fn reduce_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut assignment_expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            binary_expr(
                expression::ExprBinaryOperator::Comma,
                expression,
                assignment_expression,
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///initializer -> lbrace $sep(initializer, comma, +) comma? rbrace
    #[inline]
    fn reduce_initializer_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant19(_)))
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
        let mut initializers = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Expression::InitializerList(expression::ExprInitializerList {
                initializers,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant1(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///labeled_statement -> ident colon statement
    #[inline]
    fn reduce_labeled_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __rustylr_data_0 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut label = __rustylr_data_0;
        let __res = {
            Statement::Labeled(statement::StmtLabeled {
                label,
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///labeled_statement -> case conditional_expression colon statement
    #[inline]
    fn reduce_labeled_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut value = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Statement::Case(statement::StmtCase {
                value,
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///labeled_statement -> default colon statement
    #[inline]
    fn reduce_labeled_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Statement::Default(statement::StmtDefault {
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///scope_enter -> lbrace scope_empty
    #[inline]
    fn reduce_scope_enter_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.truncate(__data_stack.len() - 2);
        {
            data.push_scope();
        };
        __data_stack.push(Self::Empty);
        Ok(())
    }
    ///compound_statement -> scope_enter statement_or_declaration* rbrace
    #[inline]
    fn reduce_compound_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant20(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut statement_or_declaration = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            data.pop_scope();
            Statement::Compound(statement::StmtCompound {
                statements: statement_or_declaration,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///expression_statement -> semicolon
    #[inline]
    fn reduce_expression_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { Statement::Null(statement::StmtNull {}) };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///expression_statement -> expression semicolon
    #[inline]
    fn reduce_expression_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Statement::Expression(statement::StmtExpression {
                expression,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///selection_statement -> if_ lparen expression rparen statement
    #[inline]
    fn reduce_selection_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Statement::If(statement::StmtIf {
                cond: expression,
                then_statement: Box::new(statement),
                else_statement: None,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///selection_statement -> if_ lparen expression rparen statement else_ statement
    #[inline]
    fn reduce_selection_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant2(_)))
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
        let mut elsestmt = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut thenstmt = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Statement::If(statement::StmtIf {
                cond: expression,
                then_statement: Box::new(thenstmt),
                else_statement: Some(Box::new(elsestmt)),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///selection_statement -> switch lparen expression rparen statement
    #[inline]
    fn reduce_selection_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Statement::Switch(statement::StmtSwitch {
                target: expression,
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///iteration_statement -> while_ lparen expression rparen statement
    #[inline]
    fn reduce_iteration_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Statement::While(statement::StmtWhile {
                cond: expression,
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///iteration_statement -> do_ statement while_ lparen expression rparen semicolon
    #[inline]
    fn reduce_iteration_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant2(_)))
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
        let mut expression = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Statement::DoWhile(statement::StmtDoWhile {
                cond: expression,
                statement: Box::new(statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///iteration_statement -> for_ lparen declaration_or_expression expression_statement expression? rparen statement
    #[inline]
    fn reduce_iteration_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant2(_)))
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
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut next = match __data_stack.pop().unwrap() {
            Data::__variant21(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let mut init = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let Statement::Expression(cond) = cond else { unreachable!() };
            Statement::For(statement::StmtFor {
                init: Box::new(init),
                cond: cond.expression,
                next,
                statement: Box::new(body),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///jump_statement -> goto_ ident semicolon
    #[inline]
    fn reduce_jump_statement_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut __rustylr_data_1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut label = __rustylr_data_1;
        let __res = { Statement::Goto(statement::StmtGoto { label }) };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///jump_statement -> continue_ semicolon
    #[inline]
    fn reduce_jump_statement_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { Statement::Continue(statement::StmtContinue {}) };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///jump_statement -> break_ semicolon
    #[inline]
    fn reduce_jump_statement_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { Statement::Break(statement::StmtBreak {}) };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///jump_statement -> return_ expression? semicolon
    #[inline]
    fn reduce_jump_statement_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut expr = match __data_stack.pop().unwrap() {
            Data::__variant21(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { Statement::Return(statement::StmtReturn { expr }) };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration -> declaration_specifier+? ($sep(init_declarator, comma, +))? semicolon
    #[inline]
    fn reduce_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut inits = match __data_stack.pop().unwrap() {
            Data::__variant24(val) => val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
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
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///function_definition -> declaration_specifier+? declarator compound_statement
    #[inline]
    fn reduce_function_definition_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut compound_statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            if let Some(name) = declarator_name(&declarator) {
                data.define_value(name);
            }
            Statement::FunctionDefinition(statement::StmtFunctionDefinition {
                specs: Some(specs),
                decl: declarator,
                body: Box::new(compound_statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///function_definition -> declarator compound_statement
    #[inline]
    fn reduce_function_definition_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut compound_statement = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            if let Some(name) = declarator_name(&declarator) {
                data.define_value(name);
            }
            Statement::FunctionDefinition(statement::StmtFunctionDefinition {
                specs: None,
                decl: declarator,
                body: Box::new(compound_statement),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///translation_unit -> external_declaration*
    #[inline]
    fn reduce_translation_unit_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut external_declaration = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            statement::TranslationUnit {
                statements: external_declaration,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier -> const_
    #[inline]
    fn reduce_type_qualifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeQualifier::Const };
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier -> volatile
    #[inline]
    fn reduce_type_qualifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeQualifier::Volatile };
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declarator -> direct_declarator
    #[inline]
    fn reduce_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut direct_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = direct_declarator;
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declarator -> star type_qualifier* declarator
    #[inline]
    fn reduce_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let mut type_qualifier = match __data_stack.pop().unwrap() {
            Data::__variant25(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { wrap_pointer_qualifiers(type_qualifier, Some(declarator)) };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> ident
    #[inline]
    fn reduce_direct_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::Identifier(ident) = ident else { unreachable!() };
            Declarator::Identifier(declarator::DeclIdentifier {
                name: ident,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> lparen declarator rparen
    #[inline]
    fn reduce_direct_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = declarator;
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> direct_declarator lbracket conditional_expression rbracket
    #[inline]
    fn reduce_direct_declarator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut size = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut direct_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::ArrayFixed(declarator::DeclArrayFixed {
                declarator: Some(Box::new(direct_declarator)),
                size,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> direct_declarator lbracket rbracket
    #[inline]
    fn reduce_direct_declarator_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut direct_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::ArrayUnbounded(declarator::DeclArrayUnbounded {
                declarator: Some(Box::new(direct_declarator)),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> direct_declarator lparen parameter_type_list rparen
    #[inline]
    fn reduce_direct_declarator_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut parameter_type_list = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut direct_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_declarator)),
                params: parameter_type_list,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_declarator -> direct_declarator lparen rparen
    #[inline]
    fn reduce_direct_declarator_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut direct_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_declarator)),
                params: declarator::ParameterList {
                    params: Vec::new(),
                    variadic: false,
                },
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///abstract_declarator -> star type_qualifier* abstract_declarator
    #[inline]
    fn reduce_abstract_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let mut type_qualifier = match __data_stack.pop().unwrap() {
            Data::__variant25(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            wrap_pointer_qualifiers(type_qualifier, Some(abstract_declarator))
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///abstract_declarator -> star type_qualifier*
    #[inline]
    fn reduce_abstract_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant25(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut type_qualifier = match __data_stack.pop().unwrap() {
            Data::__variant25(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { wrap_pointer_qualifiers(type_qualifier, None) };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///abstract_declarator -> direct_abstract_declarator
    #[inline]
    fn reduce_abstract_declarator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut direct_abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = direct_abstract_declarator;
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> lparen abstract_declarator rparen
    #[inline]
    fn reduce_direct_abstract_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = abstract_declarator;
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> lbracket rbracket
    #[inline]
    fn reduce_direct_abstract_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Declarator::ArrayUnbounded(declarator::DeclArrayUnbounded {
                declarator: None,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> lbracket conditional_expression rbracket
    #[inline]
    fn reduce_direct_abstract_declarator_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let mut size = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Declarator::ArrayFixed(declarator::DeclArrayFixed {
                declarator: None,
                size,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator lbracket rbracket
    #[inline]
    fn reduce_direct_abstract_declarator_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut direct_abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::ArrayUnbounded(declarator::DeclArrayUnbounded {
                declarator: Some(Box::new(direct_abstract_declarator)),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator lbracket conditional_expression rbracket
    #[inline]
    fn reduce_direct_abstract_declarator_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut size = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut direct_abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::ArrayFixed(declarator::DeclArrayFixed {
                declarator: Some(Box::new(direct_abstract_declarator)),
                size,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> lparen rparen
    #[inline]
    fn reduce_direct_abstract_declarator_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: None,
                params: declarator::ParameterList {
                    params: Vec::new(),
                    variadic: false,
                },
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> lparen parameter_type_list rparen
    #[inline]
    fn reduce_direct_abstract_declarator_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut parameter_type_list = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: None,
                params: parameter_type_list,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator lparen rparen
    #[inline]
    fn reduce_direct_abstract_declarator_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut direct_abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_abstract_declarator)),
                params: declarator::ParameterList {
                    params: Vec::new(),
                    variadic: false,
                },
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///direct_abstract_declarator -> direct_abstract_declarator lparen parameter_type_list rparen
    #[inline]
    fn reduce_direct_abstract_declarator_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant12(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut parameter_type_list = match __data_stack.pop().unwrap() {
            Data::__variant12(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut direct_abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::Function(declarator::DeclFunction {
                declarator: Some(Box::new(direct_abstract_declarator)),
                params: parameter_type_list,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///specifier_qualifier -> type_qualifier
    #[inline]
    fn reduce_specifier_qualifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_qualifier = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let __res = { declarator::SpecifierQualifier::TypeQualifier(type_qualifier) };
        if __push_data {
            __data_stack.push(Self::__variant6(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///specifier_qualifier -> type_specifier
    #[inline]
    fn reduce_specifier_qualifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut type_specifier = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => *val,
            _ => unreachable!(),
        };
        let __res = { declarator::SpecifierQualifier::TypeSpecifier(type_specifier) };
        if __push_data {
            __data_stack.push(Self::__variant6(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_name -> specifier_qualifier+? abstract_declarator?
    #[inline]
    fn reduce_type_name_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant27(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant26(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant27(val) => val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant26(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::Typename {
                specs,
                declarator: abstract_declarator.map(Box::new),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant7(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> void_
    #[inline]
    fn reduce_type_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Void };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> char_
    #[inline]
    fn reduce_type_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Char };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> short_
    #[inline]
    fn reduce_type_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Short };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> int_
    #[inline]
    fn reduce_type_specifier_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Int };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> long_
    #[inline]
    fn reduce_type_specifier_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Long };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> float_
    #[inline]
    fn reduce_type_specifier_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Float };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> double_
    #[inline]
    fn reduce_type_specifier_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Double };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> signed
    #[inline]
    fn reduce_type_specifier_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Signed };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> unsigned
    #[inline]
    fn reduce_type_specifier_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::TypeSpecifier::Unsigned };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> ident
    #[inline]
    fn reduce_type_specifier_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut ident = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let Token::Identifier(ident) = ident else { unreachable!() };
            if !data.is_typename(&ident) {
                return Err(ParseSemanticError::NotATypeName(ident));
            }
            declarator::TypeSpecifier::Typename(ident)
        };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> struct_or_union_specifier
    #[inline]
    fn reduce_type_specifier_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant15(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut struct_or_union_specifier = match __data_stack.pop().unwrap() {
            Data::__variant15(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::TypeSpecifier::StructOrUnion(struct_or_union_specifier)
        };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_specifier -> enum_specifier
    #[inline]
    fn reduce_type_specifier_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut enum_specifier = match __data_stack.pop().unwrap() {
            Data::__variant16(val) => *val,
            _ => unreachable!(),
        };
        let __res = { declarator::TypeSpecifier::Enum(enum_specifier) };
        if __push_data {
            __data_stack.push(Self::__variant8(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///storage_class_specifier -> typedef
    #[inline]
    fn reduce_storage_class_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::StorageClassSpecifier::Typedef };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///storage_class_specifier -> extern_
    #[inline]
    fn reduce_storage_class_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::StorageClassSpecifier::Extern };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///storage_class_specifier -> static_
    #[inline]
    fn reduce_storage_class_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::StorageClassSpecifier::Static };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///storage_class_specifier -> auto
    #[inline]
    fn reduce_storage_class_specifier_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::StorageClassSpecifier::Auto };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///storage_class_specifier -> register
    #[inline]
    fn reduce_storage_class_specifier_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { declarator::StorageClassSpecifier::Register };
        if __push_data {
            __data_stack.push(Self::__variant9(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier -> storage_class_specifier
    #[inline]
    fn reduce_declaration_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut storage_class_specifier = match __data_stack.pop().unwrap() {
            Data::__variant9(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::DeclarationSpecifier::StorageClassSpecifier(
                storage_class_specifier,
            )
        };
        if __push_data {
            __data_stack.push(Self::__variant10(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier -> type_specifier
    #[inline]
    fn reduce_declaration_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut type_specifier = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => *val,
            _ => unreachable!(),
        };
        let __res = { declarator::DeclarationSpecifier::TypeSpecifier(type_specifier) };
        if __push_data {
            __data_stack.push(Self::__variant10(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier -> type_qualifier
    #[inline]
    fn reduce_declaration_specifier_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut type_qualifier = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let __res = { declarator::DeclarationSpecifier::TypeQualifier(type_qualifier) };
        if __push_data {
            __data_stack.push(Self::__variant10(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///parameter_declaration -> declaration_specifier+? declarator
    #[inline]
    fn reduce_parameter_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::ParameterDeclaration {
                specs,
                declarator: Some(Box::new(declarator)),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///parameter_declaration -> declaration_specifier+? abstract_declarator
    #[inline]
    fn reduce_parameter_declaration_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut abstract_declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::ParameterDeclaration {
                specs,
                declarator: Some(Box::new(abstract_declarator)),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///parameter_declaration -> declaration_specifier+?
    #[inline]
    fn reduce_parameter_declaration_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::ParameterDeclaration {
                specs,
                declarator: None,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant11(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///parameter_type_list -> $sep(parameter_declaration, comma, +)
    #[inline]
    fn reduce_parameter_type_list_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant28(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant28(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::ParameterList {
                params,
                variadic: false,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///parameter_type_list -> $sep(parameter_declaration, comma, +) comma ellipsis
    #[inline]
    fn reduce_parameter_type_list_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant28(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant28(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::ParameterList {
                params,
                variadic: true,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant12(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_or_union -> struct_
    #[inline]
    fn reduce_struct_or_union_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { true };
        if __push_data {
            __data_stack.push(Self::__variant13(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_or_union -> union_
    #[inline]
    fn reduce_struct_or_union_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        __data_stack.pop();
        let __res = { false };
        if __push_data {
            __data_stack.push(Self::__variant13(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declarator -> declarator
    #[inline]
    fn reduce_struct_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = declarator;
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declarator -> declarator? colon conditional_expression
    #[inline]
    fn reduce_struct_declarator_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant27(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut width = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant27(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Declarator::BitField(declarator::DeclBitField {
                declarator: declarator.map(Box::new),
                width,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant5(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declaration -> specifier_qualifier+? $sep(struct_declarator, comma, +) semicolon
    #[inline]
    fn reduce_struct_declaration_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant29(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant26(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut declarators = match __data_stack.pop().unwrap() {
            Data::__variant29(val) => val,
            _ => unreachable!(),
        };
        let mut specs = match __data_stack.pop().unwrap() {
            Data::__variant26(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::StructDeclaration {
                specs,
                declarators,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant14(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_or_union_specifier -> struct_or_union Ident? lbrace struct_declaration* rbrace
    #[inline]
    fn reduce_struct_or_union_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant31(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant30(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant13(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut decls = match __data_stack.pop().unwrap() {
            Data::__variant31(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__variant30(val) => val,
            _ => unreachable!(),
        };
        let mut is_struct = match __data_stack.pop().unwrap() {
            Data::__variant13(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::StructOrUnionSpecifier {
                is_struct,
                name,
                decls: Some(decls),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant15(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_or_union_specifier -> struct_or_union ident
    #[inline]
    fn reduce_struct_or_union_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant13(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut is_struct = match __data_stack.pop().unwrap() {
            Data::__variant13(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_1;
        let __res = {
            declarator::StructOrUnionSpecifier {
                is_struct,
                name: Some(name),
                decls: None,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant15(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///enum_specifier -> enum_ Ident? lbrace $sep(enumerator, comma, +) comma? rbrace
    #[inline]
    fn reduce_enum_specifier_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant32(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant30(_)))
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
        let mut enumerators = match __data_stack.pop().unwrap() {
            Data::__variant32(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__variant30(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            declarator::EnumSpecifier {
                name,
                enumerators: Some(enumerators),
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant16(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///enum_specifier -> enum_ ident
    #[inline]
    fn reduce_enum_specifier_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __rustylr_data_1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_data_1 = Self::custom_reduce_action_0(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_1;
        let __res = {
            declarator::EnumSpecifier {
                name: Some(name),
                enumerators: None,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant16(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///enumerator -> ident (assign, conditional_expression)?
    #[inline]
    fn reduce_enumerator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut value = match __data_stack.pop().unwrap() {
            Data::__variant21(val) => val,
            _ => unreachable!(),
        };
        let mut __rustylr_data_0 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_0;
        let __res = {
            declarator::Enumerator {
                name,
                value,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant17(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///init_declarator -> declarator (assign, initializer)?
    #[inline]
    fn reduce_init_declarator_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant21(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut initializer = match __data_stack.pop().unwrap() {
            Data::__variant21(val) => val,
            _ => unreachable!(),
        };
        let mut declarator = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = {
            declarator::DeclInit {
                declarator: Box::new(declarator),
                initializer,
            }
        };
        if __push_data {
            __data_stack.push(Self::__variant18(::std::boxed::Box::new(__res)));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(assignment_expression, comma, +) -> assignment_expression
    #[inline]
    fn reduce__assignment_expressionSepPlusInner45_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(assignment_expression, comma, +) -> $sep(assignment_expression, comma, +) comma assignment_expression
    #[inline]
    fn reduce__assignment_expressionSepPlusInner45_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant19(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(assignment_expression, comma, *) -> $sep(assignment_expression, comma, +)
    #[inline]
    fn reduce__assignment_expressionSepStar46_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(assignment_expression, comma, *) ->
    #[inline]
    fn reduce__assignment_expressionSepStar46_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(initializer, comma, +) -> initializer
    #[inline]
    fn reduce__initializerSepPlusInner47_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(initializer, comma, +) -> $sep(initializer, comma, +) comma initializer
    #[inline]
    fn reduce__initializerSepPlusInner47_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant19(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(initializer, comma, +) -> $sep(initializer, comma, +)
    #[inline]
    fn reduce__initializerSepPlus48_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant19(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant19(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///statement_or_declaration+ -> statement_or_declaration
    #[inline]
    fn reduce__statement_or_declarationPlusInner50_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///statement_or_declaration+ -> statement_or_declaration+ statement_or_declaration
    #[inline]
    fn reduce__statement_or_declarationPlusInner50_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant20(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///statement_or_declaration* -> statement_or_declaration+
    #[inline]
    fn reduce__statement_or_declarationStar51_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///statement_or_declaration* ->
    #[inline]
    fn reduce__statement_or_declarationStar51_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///expression? -> expression
    #[inline]
    fn reduce__expressionQuestion52_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///expression? ->
    #[inline]
    fn reduce__expressionQuestion52_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier+ -> declaration_specifier
    #[inline]
    fn reduce__declaration_specifierPlusInner53_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant22(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier+ -> declaration_specifier+ declaration_specifier
    #[inline]
    fn reduce__declaration_specifierPlusInner53_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant22(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant10(val) => *val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant22(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declaration_specifier+? -> declaration_specifier+
    #[inline]
    fn reduce__declaration_specifierPlusLazy54_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant22(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant22(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(init_declarator, comma, +) -> init_declarator
    #[inline]
    fn reduce__init_declaratorSepPlusInner55_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant23(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +) comma init_declarator
    #[inline]
    fn reduce__init_declaratorSepPlusInner55_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant23(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant18(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant23(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant23(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(init_declarator, comma, +) -> $sep(init_declarator, comma, +)
    #[inline]
    fn reduce__init_declaratorSepPlus56_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant23(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant23(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///($sep(init_declarator, comma, +))? -> $sep(init_declarator, comma, +)
    #[inline]
    fn reduce___init_declaratorSepPlus56Question57_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant23(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant24(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///($sep(init_declarator, comma, +))? ->
    #[inline]
    fn reduce___init_declaratorSepPlus56Question57_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant24(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///external_declaration+ -> external_declaration
    #[inline]
    fn reduce__external_declarationPlusInner58_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///external_declaration+ -> external_declaration+ external_declaration
    #[inline]
    fn reduce__external_declarationPlusInner58_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant20(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => *val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///external_declaration* -> external_declaration+
    #[inline]
    fn reduce__external_declarationStar59_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant20(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///external_declaration* ->
    #[inline]
    fn reduce__external_declarationStar59_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant20(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier+ -> type_qualifier
    #[inline]
    fn reduce__type_qualifierPlusInner60_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant25(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier+ -> type_qualifier+ type_qualifier
    #[inline]
    fn reduce__type_qualifierPlusInner60_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant25(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant25(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier* -> type_qualifier+
    #[inline]
    fn reduce__type_qualifierStar61_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant25(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant25(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant25(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///type_qualifier* ->
    #[inline]
    fn reduce__type_qualifierStar61_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant25(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///specifier_qualifier+ -> specifier_qualifier
    #[inline]
    fn reduce__specifier_qualifierPlusInner62_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant26(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///specifier_qualifier+ -> specifier_qualifier+ specifier_qualifier
    #[inline]
    fn reduce__specifier_qualifierPlusInner62_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant26(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => *val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant26(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant26(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///specifier_qualifier+? -> specifier_qualifier+
    #[inline]
    fn reduce__specifier_qualifierPlusLazy63_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant26(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant26(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///abstract_declarator? -> abstract_declarator
    #[inline]
    fn reduce__abstract_declaratorQuestion64_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant27(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///abstract_declarator? ->
    #[inline]
    fn reduce__abstract_declaratorQuestion64_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant27(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(parameter_declaration, comma, +) -> parameter_declaration
    #[inline]
    fn reduce__parameter_declarationSepPlusInner65_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant11(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant28(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +) comma parameter_declaration
    #[inline]
    fn reduce__parameter_declarationSepPlusInner65_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant28(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant11(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant28(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant28(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(parameter_declaration, comma, +) -> $sep(parameter_declaration, comma, +)
    #[inline]
    fn reduce__parameter_declarationSepPlus66_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant28(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant28(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant28(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declarator? -> declarator
    #[inline]
    fn reduce__declaratorQuestion67_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant27(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///declarator? ->
    #[inline]
    fn reduce__declaratorQuestion67_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant27(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(struct_declarator, comma, +) -> struct_declarator
    #[inline]
    fn reduce__struct_declaratorSepPlusInner68_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant29(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +) comma struct_declarator
    #[inline]
    fn reduce__struct_declaratorSepPlusInner68_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant29(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant29(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(struct_declarator, comma, +) -> $sep(struct_declarator, comma, +)
    #[inline]
    fn reduce__struct_declaratorSepPlus69_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant29(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant29(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Ident? -> ident
    #[inline]
    fn reduce__IdentQuestion70_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __rustylr_data_0 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut A = __rustylr_data_0;
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant30(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Ident? ->
    #[inline]
    fn reduce__IdentQuestion70_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant30(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declaration+ -> struct_declaration
    #[inline]
    fn reduce__struct_declarationPlusInner71_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant31(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declaration+ -> struct_declaration+ struct_declaration
    #[inline]
    fn reduce__struct_declarationPlusInner71_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant31(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant14(val) => *val,
            _ => unreachable!(),
        };
        let mut Ap = match __data_stack.pop().unwrap() {
            Data::__variant31(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Ap.push(A);
            Ap
        };
        if __push_data {
            __data_stack.push(Self::__variant31(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declaration* -> struct_declaration+
    #[inline]
    fn reduce__struct_declarationStar72_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant31(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant31(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///struct_declaration* ->
    #[inline]
    fn reduce__struct_declarationStar72_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant31(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(enumerator, comma, +) -> enumerator
    #[inline]
    fn reduce__enumeratorSepPlusInner73_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant17(val) => *val,
            _ => unreachable!(),
        };
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant32(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(enumerator, comma, +) -> $sep(enumerator, comma, +) comma enumerator
    #[inline]
    fn reduce__enumeratorSepPlusInner73_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant17(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant32(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant32(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(enumerator, comma, +) -> $sep(enumerator, comma, +)
    #[inline]
    fn reduce__enumeratorSepPlus74_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant32(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant32(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant32(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, conditional_expression) -> assign conditional_expression
    #[inline]
    fn reduce__Group75_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant33(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, conditional_expression)? -> (assign, conditional_expression)
    #[inline]
    fn reduce___Group75Question76_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant33(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant33(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, conditional_expression)? ->
    #[inline]
    fn reduce___Group75Question76_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, initializer) -> assign initializer
    #[inline]
    fn reduce__Group77_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => *val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant33(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, initializer)? -> (assign, initializer)
    #[inline]
    fn reduce___Group77Question78_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant33(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant33(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(assign, initializer)? ->
    #[inline]
    fn reduce___Group77Question78_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut ParserState,
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ParseSemanticError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant21(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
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
    fn reduce_action(
        data_stack: &mut Vec<Self>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        push_data: bool,
        rule_index: usize,
        shift: &mut bool,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_unary_expression_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce_cast_expression_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_conditional_expression_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_assignment_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_assignment_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_assignment_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_assignment_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_assignment_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_assignment_expression_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_assignment_expression_8(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_assignment_expression_9(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_assignment_expression_10(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_assignment_expression_11(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_initializer_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_labeled_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_labeled_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_labeled_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_scope_enter_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_compound_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_expression_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_expression_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_selection_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_selection_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_selection_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_iteration_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_iteration_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_iteration_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            86usize => {
                Self::reduce_jump_statement_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_jump_statement_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_jump_statement_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_jump_statement_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_function_definition_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_function_definition_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce_translation_unit_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce_type_qualifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce_type_qualifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce_direct_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce_direct_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce_direct_declarator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce_direct_declarator_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce_direct_declarator_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce_direct_declarator_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce_abstract_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce_abstract_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce_abstract_declarator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce_direct_abstract_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce_direct_abstract_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce_direct_abstract_declarator_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce_direct_abstract_declarator_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce_direct_abstract_declarator_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce_direct_abstract_declarator_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce_direct_abstract_declarator_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            122usize => {
                Self::reduce_direct_abstract_declarator_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce_direct_abstract_declarator_8(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce_specifier_qualifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce_specifier_qualifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            126usize => {
                Self::reduce_type_name_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            127usize => {
                Self::reduce_type_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            128usize => {
                Self::reduce_type_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            129usize => {
                Self::reduce_type_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce_type_specifier_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            131usize => {
                Self::reduce_type_specifier_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            132usize => {
                Self::reduce_type_specifier_5(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            133usize => {
                Self::reduce_type_specifier_6(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            134usize => {
                Self::reduce_type_specifier_7(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            135usize => {
                Self::reduce_type_specifier_8(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            136usize => {
                Self::reduce_type_specifier_9(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            137usize => {
                Self::reduce_type_specifier_10(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            138usize => {
                Self::reduce_type_specifier_11(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            139usize => {
                Self::reduce_storage_class_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            140usize => {
                Self::reduce_storage_class_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            141usize => {
                Self::reduce_storage_class_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            142usize => {
                Self::reduce_storage_class_specifier_3(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            143usize => {
                Self::reduce_storage_class_specifier_4(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            144usize => {
                Self::reduce_declaration_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            145usize => {
                Self::reduce_declaration_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            146usize => {
                Self::reduce_declaration_specifier_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            147usize => {
                Self::reduce_parameter_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            148usize => {
                Self::reduce_parameter_declaration_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            149usize => {
                Self::reduce_parameter_declaration_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            150usize => {
                Self::reduce_parameter_type_list_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            151usize => {
                Self::reduce_parameter_type_list_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            152usize => {
                Self::reduce_struct_or_union_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            153usize => {
                Self::reduce_struct_or_union_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            154usize => {
                Self::reduce_struct_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            155usize => {
                Self::reduce_struct_declarator_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            156usize => {
                Self::reduce_struct_declaration_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            157usize => {
                Self::reduce_struct_or_union_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            158usize => {
                Self::reduce_struct_or_union_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            159usize => {
                Self::reduce_enum_specifier_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            160usize => {
                Self::reduce_enum_specifier_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            161usize => {
                Self::reduce_enumerator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            162usize => {
                Self::reduce_init_declarator_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            163usize => {
                Self::reduce__assignment_expressionSepPlusInner45_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            164usize => {
                Self::reduce__assignment_expressionSepPlusInner45_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            165usize => {
                Self::reduce__assignment_expressionSepStar46_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            166usize => {
                Self::reduce__assignment_expressionSepStar46_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            167usize => {
                Self::reduce__initializerSepPlusInner47_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce__initializerSepPlusInner47_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            169usize => {
                Self::reduce__initializerSepPlus48_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            172usize => {
                Self::reduce__statement_or_declarationPlusInner50_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce__statement_or_declarationPlusInner50_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            174usize => {
                Self::reduce__statement_or_declarationStar51_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce__statement_or_declarationStar51_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            176usize => {
                Self::reduce__expressionQuestion52_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            177usize => {
                Self::reduce__expressionQuestion52_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce__declaration_specifierPlusInner53_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            179usize => {
                Self::reduce__declaration_specifierPlusInner53_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            180usize => {
                Self::reduce__declaration_specifierPlusLazy54_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            181usize => {
                Self::reduce__init_declaratorSepPlusInner55_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            182usize => {
                Self::reduce__init_declaratorSepPlusInner55_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            183usize => {
                Self::reduce__init_declaratorSepPlus56_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            184usize => {
                Self::reduce___init_declaratorSepPlus56Question57_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            185usize => {
                Self::reduce___init_declaratorSepPlus56Question57_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            186usize => {
                Self::reduce__external_declarationPlusInner58_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            187usize => {
                Self::reduce__external_declarationPlusInner58_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            188usize => {
                Self::reduce__external_declarationStar59_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            189usize => {
                Self::reduce__external_declarationStar59_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            190usize => {
                Self::reduce__type_qualifierPlusInner60_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            191usize => {
                Self::reduce__type_qualifierPlusInner60_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            192usize => {
                Self::reduce__type_qualifierStar61_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            193usize => {
                Self::reduce__type_qualifierStar61_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            194usize => {
                Self::reduce__specifier_qualifierPlusInner62_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            195usize => {
                Self::reduce__specifier_qualifierPlusInner62_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            196usize => {
                Self::reduce__specifier_qualifierPlusLazy63_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            197usize => {
                Self::reduce__abstract_declaratorQuestion64_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            198usize => {
                Self::reduce__abstract_declaratorQuestion64_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            199usize => {
                Self::reduce__parameter_declarationSepPlusInner65_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            200usize => {
                Self::reduce__parameter_declarationSepPlusInner65_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            201usize => {
                Self::reduce__parameter_declarationSepPlus66_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            202usize => {
                Self::reduce__declaratorQuestion67_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            203usize => {
                Self::reduce__declaratorQuestion67_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            204usize => {
                Self::reduce__struct_declaratorSepPlusInner68_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            205usize => {
                Self::reduce__struct_declaratorSepPlusInner68_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            206usize => {
                Self::reduce__struct_declaratorSepPlus69_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            207usize => {
                Self::reduce__IdentQuestion70_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            208usize => {
                Self::reduce__IdentQuestion70_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            209usize => {
                Self::reduce__struct_declarationPlusInner71_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            210usize => {
                Self::reduce__struct_declarationPlusInner71_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            211usize => {
                Self::reduce__struct_declarationStar72_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            212usize => {
                Self::reduce__struct_declarationStar72_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            213usize => {
                Self::reduce__enumeratorSepPlusInner73_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            214usize => {
                Self::reduce__enumeratorSepPlusInner73_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            215usize => {
                Self::reduce__enumeratorSepPlus74_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            216usize => {
                Self::reduce__Group75_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            217usize => {
                Self::reduce___Group75Question76_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            218usize => {
                Self::reduce___Group75Question76_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            219usize => {
                Self::reduce__Group77_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            220usize => {
                Self::reduce___Group77Question78_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            221usize => {
                Self::reduce___Group77Question78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize | 171usize => {
                data_stack.push(Self::Empty);
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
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
impl ::rusty_lr::parser::Parser for Parser {
    type Term = Token;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u16;
    type ReduceRules = ::rusty_lr::parser::table::ArrayVec<u8, 2usize>;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_FOLDS: bool = false;
    const HAS_EMPTY_LOOP_FOLDS: bool = false;
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 0, 0, 0, 0, 0, 0, 1, 1, 1, 1, 2, 2, 2, 2, 2, 2, 2, 3, 3, 3, 3, 3,
                    3, 3, 3, 3, 3, 3, 4, 4, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5, 5,
                    5, 5, 5, 5, 6, 6, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 7, 8, 8, 9, 9, 10,
                    10, 10, 11, 11, 12, 13, 14, 15, 15, 16, 16, 16, 17, 17, 18, 18, 18,
                    19, 19, 19, 19, 20, 21, 21, 22, 22, 22, 22, 22, 22, 23, 23, 24, 25,
                    25, 26, 26, 27, 27, 27, 27, 27, 27, 28, 28, 28, 29, 29, 29, 29, 29,
                    29, 29, 29, 29, 30, 30, 31, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32,
                    32, 32, 33, 33, 33, 33, 33, 34, 34, 34, 35, 35, 35, 36, 36, 37, 37,
                    38, 38, 39, 40, 40, 41, 41, 42, 43, 44, 44, 45, 45, 46, 46, 47, 48,
                    48, 49, 49, 50, 50, 51, 51, 52, 52, 53, 54, 54, 55, 56, 56, 57, 57,
                    58, 58, 59, 59, 60, 60, 61, 61, 62, 63, 63, 64, 64, 65, 66, 66, 67,
                    67, 68, 69, 69, 70, 70, 71, 71, 72, 72, 73, 74, 75, 75, 76, 77, 77,
                    78,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 4, 4, 3, 3, 2, 2, 1, 2, 2, 2, 2,
                    2, 2, 2, 2, 2, 4, 1, 4, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3,
                    3, 3, 3, 3, 1, 5, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 1, 3, 1, 4, 3,
                    4, 3, 1, 1, 0, 2, 3, 1, 2, 5, 7, 5, 1, 1, 5, 7, 7, 3, 2, 2, 3, 3, 3,
                    2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 3, 4, 3, 4, 3, 3, 2, 1,
                    3, 2, 3, 3, 4, 2, 3, 3, 4, 1, 1, 2, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 2, 1, 1, 3, 1, 1, 1, 3, 3, 5, 2, 6, 2,
                    2, 2, 1, 3, 1, 0, 1, 3, 1, 1, 0, 1, 2, 1, 0, 1, 0, 1, 2, 1, 1, 3, 1,
                    1, 0, 1, 2, 1, 0, 1, 2, 1, 0, 1, 2, 1, 1, 0, 1, 3, 1, 1, 0, 1, 3, 1,
                    1, 0, 1, 2, 1, 0, 1, 3, 1, 2, 1, 0, 2, 1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516506, 2147549184, 98305, 18382878, 557124, 589893, 622662,
                    655431, 688200, 196681, 229450, 720971, 753740, 786509, 819278,
                    852047, 884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
                    2147614720, 98305, 163870, 196681, 229450, 196681, 229450,
                    2147614720, 98305, 163870, 458753, 12681227, 2147975168, 524290,
                    557124, 589893, 622662, 655431, 688200, 196681, 229450, 720971,
                    753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
                    1015892, 1048661, 1081430, 2148597760, 1179661, 2148696064, 1245229,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 2148827136,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 196681, 229450,
                    720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354,
                    983123, 1015892, 1048661, 1081430, 2148761600, 1703937, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1703937, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1802241, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148827136, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 2148761600, 1867777, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 1671190, 1736727, 1769496, 1835033, 1900570, 1933339,
                    1966108, 1998877, 2031646, 2148827136, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 2148761600, 1867777, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 1671190, 1736727, 1769496, 1835033, 1900570, 1933339,
                    1966108, 1998877, 2031646, 2148761600, 1867777, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1867777, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1867777, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2148761600, 1867777, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2097153, 5111819, 6553620,
                    6619157, 6684694, 6717463, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 2162733, 16318510, 16351279,
                    16384048, 16416817, 16449586, 16482355, 16515124, 16547893, 16580662,
                    16613431, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 2228242, 15237145, 15302684, 15466525, 15368222, 15400991,
                    15433760, 15532065, 15597602, 15663139, 15728676, 16056357, 16121894,
                    15794215, 15859752, 15925289, 15990826, 16187435, 16252972,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 6062102, 6094871,
                    6127640, 6160409, 6291482, 6324251, 6357020, 6389789, 6422558,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 2359311,
                    2148696064, 2457615, 2490382, 2555906, 2588687, 2148761600, 1376257,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 2752514,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 7307286, 7340055,
                    7372824, 7405593, 7438362, 7471131, 7503900, 7536669, 7569438,
                    2150334464, 2916365, 2147975168, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 2147975168, 196681, 229450, 720971, 753740, 786509,
                    819278, 852047, 884816, 917585, 950354, 983123, 1015892, 1048661,
                    1081430, 2147614720, 98305, 3211294, 3178498, 196681, 229450,
                    2147614720, 98305, 3211294, 3473410, 2147975168, 196681, 229450,
                    720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354,
                    983123, 1015892, 1048661, 1081430, 3604494, 2147975168, 557124,
                    589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 2147614720, 3735553, 3833867, 12615710, 2151251968,
                    3735553, 3801090, 3833867, 12550174, 557124, 589893, 622662, 655431,
                    688200, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
                    884816, 917585, 950354, 983123, 1015892, 1048661, 1081430,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 12451852, 3964950,
                    3997719, 4030488, 4718617, 4751386, 4784155, 4816924, 4849693,
                    4882462, 2148827136, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
                    884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 3932162,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    4096002, 4161537, 3833867, 4194334, 2147975168, 4161537, 3801090,
                    3833867, 4194334, 557124, 589893, 622662, 655431, 688200, 196681,
                    229450, 720971, 753740, 786509, 819278, 852047, 884816, 917585,
                    950354, 983123, 1015892, 1048661, 1081430, 196681, 229450, 4161537,
                    3833867, 4194334, 4325377, 4653067, 2147975168, 4358146, 557124,
                    589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 4423682, 4489231, 2147975168, 557124, 589893,
                    622662, 655431, 688200, 196681, 229450, 720971, 753740, 786509,
                    819278, 852047, 884816, 917585, 950354, 983123, 1015892, 1048661,
                    1081430, 4587535, 4620305, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 4685836, 3964950, 3997719, 4030488, 4718617,
                    4751386, 4784155, 4816924, 4849693, 4882462, 2148761600, 3866625,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 4980751,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    5079042, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5537814,
                    5570583, 5603352, 5636121, 5767194, 5799963, 5832732, 5865501,
                    5898270, 2148827136, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
                    884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 5210114,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 5734402,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5668865, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    5963821, 10649646, 10682415, 10715184, 10747953, 10780722, 10813491,
                    10846260, 10879029, 10911798, 10944567, 2148761600, 5144577,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 5537814, 5570583, 5603352,
                    5636121, 5767194, 5799963, 5832732, 5865501, 5898270, 6029330,
                    9568281, 9633820, 9797661, 9699358, 9732127, 9764896, 9863201,
                    9928738, 9994275, 10059812, 10387493, 10453030, 10125351, 10190888,
                    10256425, 10321962, 10518571, 10584108, 2148761600, 2260993,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    1703937, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    1703937, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    1802241, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148827136,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 196681, 229450,
                    720971, 753740, 786509, 819278, 852047, 884816, 917585, 950354,
                    983123, 1015892, 1048661, 1081430, 6258690, 2148761600, 6193153,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    6193153, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 6488076,
                    6520847, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5537814,
                    5570583, 5603352, 5636121, 5767194, 5799963, 5832732, 5865501,
                    5898270, 2154070016, 2154135552, 7110701, 8847406, 8912943, 8978480,
                    9044017, 9109554, 9175091, 9240628, 9306165, 9371702, 9437239,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 6062102, 6094871,
                    6127640, 6160409, 6291482, 6324251, 6357020, 6389789, 6422558,
                    7176210, 7634969, 7700508, 7962653, 7766046, 7831583, 7897120,
                    8028193, 8093730, 8159267, 8224804, 8552485, 8618022, 8290343,
                    8355880, 8421417, 8486954, 8683563, 8749100, 2148761600, 2260993,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    7274515, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 6062102,
                    6094871, 6127640, 6160409, 6291482, 6324251, 6357020, 6389789,
                    6422558, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 1802241, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 7700508, 7962653, 7766046, 7831583, 7897120, 8028193,
                    8093730, 8159267, 8224804, 8290343, 8355880, 8421417, 8486954,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 7307286, 7340055,
                    7372824, 7405593, 7438362, 7471131, 7503900, 7536669, 7569438,
                    7766046, 7831583, 7897120, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7766046, 7831583, 7897120,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 7307286, 7340055,
                    7372824, 7405593, 7438362, 7471131, 7503900, 7536669, 7569438,
                    7700508, 7962653, 7766046, 7831583, 7897120, 2148761600, 2260993,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 7307286, 7340055, 7372824,
                    7405593, 7438362, 7471131, 7503900, 7536669, 7569438, 7700508,
                    7962653, 7766046, 7831583, 7897120, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 2148761600, 2260993, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 7307286, 7340055, 7372824, 7405593, 7438362,
                    7471131, 7503900, 7536669, 7569438, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 8159267, 8224804, 8290343,
                    8355880, 2148761600, 2260993, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 7307286,
                    7340055, 7372824, 7405593, 7438362, 7471131, 7503900, 7536669,
                    7569438, 7700508, 7962653, 7766046, 7831583, 7897120, 8028193,
                    8093730, 8159267, 8224804, 8290343, 8355880, 2148761600, 2260993,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 7307286, 7340055, 7372824,
                    7405593, 7438362, 7471131, 7503900, 7536669, 7569438, 7634969,
                    7700508, 7962653, 7766046, 7831583, 7897120, 8028193, 8093730,
                    8159267, 8224804, 8290343, 8355880, 8421417, 8486954, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 7307286, 7340055, 7372824,
                    7405593, 7438362, 7471131, 7503900, 7536669, 7569438, 7634969,
                    7700508, 7962653, 7766046, 7831583, 7897120, 8028193, 8093730,
                    8159267, 8224804, 8552485, 8290343, 8355880, 8421417, 8486954,
                    2148761600, 2260993, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 7307286, 7340055,
                    7372824, 7405593, 7438362, 7471131, 7503900, 7536669, 7569438,
                    7634969, 7700508, 7962653, 7766046, 7831583, 7897120, 8028193,
                    8093730, 8159267, 8224804, 8552485, 8618022, 8290343, 8355880,
                    8421417, 8486954, 2148761600, 2260993, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 7307286, 7340055, 7372824, 7405593, 7438362, 7471131,
                    7503900, 7536669, 7569438, 7634969, 7700508, 7962653, 7766046,
                    7831583, 7897120, 8028193, 8093730, 8159267, 8224804, 8552485,
                    8618022, 8290343, 8355880, 8421417, 8486954, 8683563, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    9535507, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5242902,
                    5275671, 5308440, 5341209, 5373978, 5406747, 5439516, 5472285,
                    5505054, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5242902,
                    5275671, 5308440, 5341209, 5373978, 5406747, 5439516, 5472285,
                    5505054, 9633820, 9797661, 9699358, 9732127, 9764896, 9863201,
                    9928738, 9994275, 10059812, 10125351, 10190888, 10256425, 10321962,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    9699358, 9732127, 9764896, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9699358, 9732127, 9764896,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    9633820, 9797661, 9699358, 9732127, 9764896, 2148761600, 5144577,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 5242902, 5275671, 5308440,
                    5341209, 5373978, 5406747, 5439516, 5472285, 5505054, 9633820,
                    9797661, 9699358, 9732127, 9764896, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9633820, 9797661, 9699358,
                    9732127, 9764896, 9863201, 9928738, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9633820, 9797661, 9699358,
                    9732127, 9764896, 9863201, 9928738, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9633820, 9797661, 9699358,
                    9732127, 9764896, 9863201, 9928738, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9633820, 9797661, 9699358,
                    9732127, 9764896, 9863201, 9928738, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9633820, 9797661, 9699358,
                    9732127, 9764896, 9863201, 9928738, 9994275, 10059812, 10125351,
                    10190888, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5242902,
                    5275671, 5308440, 5341209, 5373978, 5406747, 5439516, 5472285,
                    5505054, 9633820, 9797661, 9699358, 9732127, 9764896, 9863201,
                    9928738, 9994275, 10059812, 10125351, 10190888, 2148761600, 5144577,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 5242902, 5275671, 5308440,
                    5341209, 5373978, 5406747, 5439516, 5472285, 5505054, 9568281,
                    9633820, 9797661, 9699358, 9732127, 9764896, 9863201, 9928738,
                    9994275, 10059812, 10125351, 10190888, 10256425, 10321962,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5242902, 5275671,
                    5308440, 5341209, 5373978, 5406747, 5439516, 5472285, 5505054,
                    9568281, 9633820, 9797661, 9699358, 9732127, 9764896, 9863201,
                    9928738, 9994275, 10059812, 10387493, 10125351, 10190888, 10256425,
                    10321962, 2148761600, 5144577, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 5242902,
                    5275671, 5308440, 5341209, 5373978, 5406747, 5439516, 5472285,
                    5505054, 9568281, 9633820, 9797661, 9699358, 9732127, 9764896,
                    9863201, 9928738, 9994275, 10059812, 10387493, 10453030, 10125351,
                    10190888, 10256425, 10321962, 2148761600, 5144577, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 5242902, 5275671, 5308440, 5341209, 5373978,
                    5406747, 5439516, 5472285, 5505054, 9568281, 9633820, 9797661,
                    9699358, 9732127, 9764896, 9863201, 9928738, 9994275, 10059812,
                    10387493, 10453030, 10125351, 10190888, 10256425, 10321962, 10518571,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    2148761600, 5144577, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 5537814, 5570583,
                    5603352, 5636121, 5767194, 5799963, 5832732, 5865501, 5898270,
                    11010066, 11108377, 11173916, 11337757, 11239454, 11272223, 11304992,
                    11403297, 11468834, 11534371, 11599908, 11927589, 11993126, 11665447,
                    11730984, 11796521, 11862058, 12058667, 12124204, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    11075603, 2148761600, 3866625, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 3964950,
                    3997719, 4030488, 4718617, 4751386, 4784155, 4816924, 4849693,
                    4882462, 2148761600, 3866625, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 3964950,
                    3997719, 4030488, 4718617, 4751386, 4784155, 4816924, 4849693,
                    4882462, 11173916, 11337757, 11239454, 11272223, 11304992, 11403297,
                    11468834, 11534371, 11599908, 11665447, 11730984, 11796521, 11862058,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11239454, 11272223, 11304992, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 3964950, 3997719, 4030488, 4718617, 4751386,
                    4784155, 4816924, 4849693, 4882462, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 3964950, 3997719, 4030488, 4718617, 4751386,
                    4784155, 4816924, 4849693, 4882462, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 3964950, 3997719, 4030488, 4718617, 4751386,
                    4784155, 4816924, 4849693, 4882462, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 3964950, 3997719, 4030488, 4718617, 4751386,
                    4784155, 4816924, 4849693, 4882462, 11239454, 11272223, 11304992,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11173916, 11337757, 11239454, 11272223, 11304992, 2148761600,
                    3866625, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 11173916,
                    11337757, 11239454, 11272223, 11304992, 2148761600, 3866625,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 11173916,
                    11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11173916, 11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11173916, 11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11173916, 11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11173916, 11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    11534371, 11599908, 11665447, 11730984, 2148761600, 3866625,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 11173916,
                    11337757, 11239454, 11272223, 11304992, 11403297, 11468834, 11534371,
                    11599908, 11665447, 11730984, 2148761600, 3866625, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 3964950, 3997719, 4030488, 4718617, 4751386,
                    4784155, 4816924, 4849693, 4882462, 11108377, 11173916, 11337757,
                    11239454, 11272223, 11304992, 11403297, 11468834, 11534371, 11599908,
                    11665447, 11730984, 11796521, 11862058, 2148761600, 3866625,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 3964950, 3997719, 4030488,
                    4718617, 4751386, 4784155, 4816924, 4849693, 4882462, 11108377,
                    11173916, 11337757, 11239454, 11272223, 11304992, 11403297, 11468834,
                    11534371, 11599908, 11927589, 11665447, 11730984, 11796521, 11862058,
                    2148761600, 3866625, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 3964950, 3997719,
                    4030488, 4718617, 4751386, 4784155, 4816924, 4849693, 4882462,
                    11108377, 11173916, 11337757, 11239454, 11272223, 11304992, 11403297,
                    11468834, 11534371, 11599908, 11927589, 11993126, 11665447, 11730984,
                    11796521, 11862058, 2148761600, 3866625, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 3964950, 3997719, 4030488, 4718617, 4751386, 4784155,
                    4816924, 4849693, 4882462, 11108377, 11173916, 11337757, 11239454,
                    11272223, 11304992, 11403297, 11468834, 11534371, 11599908, 11927589,
                    11993126, 11665447, 11730984, 11796521, 11862058, 12058667, 12222476,
                    12288002, 12353538, 12517388, 196681, 229450, 2147614720, 3735553,
                    3833867, 12550174, 196681, 229450, 2147614720, 3735553, 3833867,
                    12615710, 2148761600, 3866625, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 12713996,
                    3964950, 3997719, 4030488, 4718617, 4751386, 4784155, 4816924,
                    4849693, 4882462, 12779532, 12976147, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 13107222, 13139991, 13172760,
                    13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 13074434,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13434898, 13533209, 13598748, 13762589, 13664286, 13697055, 13729824,
                    13828129, 13893666, 13959203, 14024740, 14352421, 14417958, 14090279,
                    14155816, 14221353, 14286890, 14483499, 14549036, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    13500435, 2148761600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 13107222,
                    13139991, 13172760, 13205529, 13238298, 13271067, 13303836, 13336605,
                    13369374, 2148761600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 13107222,
                    13139991, 13172760, 13205529, 13238298, 13271067, 13303836, 13336605,
                    13369374, 13598748, 13762589, 13664286, 13697055, 13729824, 13828129,
                    13893666, 13959203, 14024740, 14090279, 14155816, 14221353, 14286890,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13664286, 13697055, 13729824, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 13107222, 13139991, 13172760, 13205529,
                    13238298, 13271067, 13303836, 13336605, 13369374, 2148761600,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 13107222, 13139991, 13172760,
                    13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13664286, 13697055, 13729824, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 13107222, 13139991, 13172760, 13205529,
                    13238298, 13271067, 13303836, 13336605, 13369374, 13598748, 13762589,
                    13664286, 13697055, 13729824, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 13107222, 13139991, 13172760, 13205529,
                    13238298, 13271067, 13303836, 13336605, 13369374, 13598748, 13762589,
                    13664286, 13697055, 13729824, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 13107222, 13139991, 13172760, 13205529,
                    13238298, 13271067, 13303836, 13336605, 13369374, 13598748, 13762589,
                    13664286, 13697055, 13729824, 13828129, 13893666, 2148761600,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 13107222, 13139991, 13172760,
                    13205529, 13238298, 13271067, 13303836, 13336605, 13369374, 13598748,
                    13762589, 13664286, 13697055, 13729824, 13828129, 13893666,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13598748, 13762589, 13664286, 13697055, 13729824, 13828129, 13893666,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13598748, 13762589, 13664286, 13697055, 13729824, 13828129, 13893666,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13598748, 13762589, 13664286, 13697055, 13729824, 13828129, 13893666,
                    13959203, 14024740, 14090279, 14155816, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 13107222, 13139991, 13172760,
                    13205529, 13238298, 13271067, 13303836, 13336605, 13369374, 13598748,
                    13762589, 13664286, 13697055, 13729824, 13828129, 13893666, 13959203,
                    14024740, 14090279, 14155816, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 13107222, 13139991, 13172760, 13205529,
                    13238298, 13271067, 13303836, 13336605, 13369374, 13533209, 13598748,
                    13762589, 13664286, 13697055, 13729824, 13828129, 13893666, 13959203,
                    14024740, 14090279, 14155816, 14221353, 14286890, 2148761600,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 13107222, 13139991, 13172760,
                    13205529, 13238298, 13271067, 13303836, 13336605, 13369374, 13533209,
                    13598748, 13762589, 13664286, 13697055, 13729824, 13828129, 13893666,
                    13959203, 14024740, 14352421, 14090279, 14155816, 14221353, 14286890,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 13107222, 13139991,
                    13172760, 13205529, 13238298, 13271067, 13303836, 13336605, 13369374,
                    13533209, 13598748, 13762589, 13664286, 13697055, 13729824, 13828129,
                    13893666, 13959203, 14024740, 14352421, 14417958, 14090279, 14155816,
                    14221353, 14286890, 2148761600, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 13107222, 13139991, 13172760, 13205529, 13238298,
                    13271067, 13303836, 13336605, 13369374, 13533209, 13598748, 13762589,
                    13664286, 13697055, 13729824, 13828129, 13893666, 13959203, 14024740,
                    14352421, 14417958, 14090279, 14155816, 14221353, 14286890, 14483499,
                    14680079, 2147614720, 98305, 3211294, 14778384, 7241743, 14843923,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    14909442, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1802241, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 14942230,
                    14974999, 15007768, 15040537, 15073306, 15106075, 15138844, 15171613,
                    15204382, 15302684, 15466525, 15368222, 15400991, 15433760, 15532065,
                    15597602, 15663139, 15728676, 15794215, 15859752, 15925289, 15990826,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15368222, 15400991, 15433760, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 14942230, 14974999, 15007768, 15040537,
                    15073306, 15106075, 15138844, 15171613, 15204382, 2148761600,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 14942230, 14974999, 15007768,
                    15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15368222, 15400991, 15433760, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 14942230, 14974999, 15007768, 15040537,
                    15073306, 15106075, 15138844, 15171613, 15204382, 15302684, 15466525,
                    15368222, 15400991, 15433760, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 14942230, 14974999, 15007768, 15040537,
                    15073306, 15106075, 15138844, 15171613, 15204382, 15302684, 15466525,
                    15368222, 15400991, 15433760, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 14942230, 14974999, 15007768, 15040537,
                    15073306, 15106075, 15138844, 15171613, 15204382, 15302684, 15466525,
                    15368222, 15400991, 15433760, 15532065, 15597602, 2148761600,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 14942230, 14974999, 15007768,
                    15040537, 15073306, 15106075, 15138844, 15171613, 15204382, 15302684,
                    15466525, 15368222, 15400991, 15433760, 15532065, 15597602,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15302684, 15466525, 15368222, 15400991, 15433760, 15532065, 15597602,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15302684, 15466525, 15368222, 15400991, 15433760, 15532065, 15597602,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15302684, 15466525, 15368222, 15400991, 15433760, 15532065, 15597602,
                    15663139, 15728676, 15794215, 15859752, 2148761600, 1376257,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 14942230, 14974999, 15007768,
                    15040537, 15073306, 15106075, 15138844, 15171613, 15204382, 15302684,
                    15466525, 15368222, 15400991, 15433760, 15532065, 15597602, 15663139,
                    15728676, 15794215, 15859752, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 14942230, 14974999, 15007768, 15040537,
                    15073306, 15106075, 15138844, 15171613, 15204382, 15237145, 15302684,
                    15466525, 15368222, 15400991, 15433760, 15532065, 15597602, 15663139,
                    15728676, 15794215, 15859752, 15925289, 15990826, 2148761600,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 14942230, 14974999, 15007768,
                    15040537, 15073306, 15106075, 15138844, 15171613, 15204382, 15237145,
                    15302684, 15466525, 15368222, 15400991, 15433760, 15532065, 15597602,
                    15663139, 15728676, 16056357, 15794215, 15859752, 15925289, 15990826,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 14942230, 14974999,
                    15007768, 15040537, 15073306, 15106075, 15138844, 15171613, 15204382,
                    15237145, 15302684, 15466525, 15368222, 15400991, 15433760, 15532065,
                    15597602, 15663139, 15728676, 16056357, 16121894, 15794215, 15859752,
                    15925289, 15990826, 2148761600, 1376257, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 14942230, 14974999, 15007768, 15040537, 15073306,
                    15106075, 15138844, 15171613, 15204382, 15237145, 15302684, 15466525,
                    15368222, 15400991, 15433760, 15532065, 15597602, 15663139, 15728676,
                    16056357, 16121894, 15794215, 15859752, 15925289, 15990826, 16187435,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    16678914, 2148761600, 1867777, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 16744450, 2148761600, 1310721, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 16777238, 16810007, 16842776, 16875545, 16908314,
                    16941083, 16973852, 17006621, 17039390, 2148761600, 1703937,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 16777238, 16810007, 16842776,
                    16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17104914, 17203225, 17268764, 17432605, 17334302, 17367071, 17399840,
                    17498145, 17563682, 17629219, 17694756, 18022437, 18087974, 17760295,
                    17825832, 17891369, 17956906, 18153515, 18219052, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    17170451, 2148761600, 1310721, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 16777238,
                    16810007, 16842776, 16875545, 16908314, 16941083, 16973852, 17006621,
                    17039390, 2148761600, 1310721, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 16777238,
                    16810007, 16842776, 16875545, 16908314, 16941083, 16973852, 17006621,
                    17039390, 17268764, 17432605, 17334302, 17367071, 17399840, 17498145,
                    17563682, 17629219, 17694756, 17760295, 17825832, 17891369, 17956906,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17334302, 17367071, 17399840, 2148761600, 1310721, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 16777238, 16810007, 16842776, 16875545,
                    16908314, 16941083, 16973852, 17006621, 17039390, 2148761600,
                    1310721, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 16777238, 16810007, 16842776,
                    16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17334302, 17367071, 17399840, 2148761600, 1310721, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 16777238, 16810007, 16842776, 16875545,
                    16908314, 16941083, 16973852, 17006621, 17039390, 17268764, 17432605,
                    17334302, 17367071, 17399840, 2148761600, 1310721, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 16777238, 16810007, 16842776, 16875545,
                    16908314, 16941083, 16973852, 17006621, 17039390, 17268764, 17432605,
                    17334302, 17367071, 17399840, 2148761600, 1310721, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 16777238, 16810007, 16842776, 16875545,
                    16908314, 16941083, 16973852, 17006621, 17039390, 17268764, 17432605,
                    17334302, 17367071, 17399840, 17498145, 17563682, 2148761600,
                    1310721, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 16777238, 16810007, 16842776,
                    16875545, 16908314, 16941083, 16973852, 17006621, 17039390, 17268764,
                    17432605, 17334302, 17367071, 17399840, 17498145, 17563682,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17268764, 17432605, 17334302, 17367071, 17399840, 17498145, 17563682,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17268764, 17432605, 17334302, 17367071, 17399840, 17498145, 17563682,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17268764, 17432605, 17334302, 17367071, 17399840, 17498145, 17563682,
                    17629219, 17694756, 17760295, 17825832, 2148761600, 1310721,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 16777238, 16810007, 16842776,
                    16875545, 16908314, 16941083, 16973852, 17006621, 17039390, 17268764,
                    17432605, 17334302, 17367071, 17399840, 17498145, 17563682, 17629219,
                    17694756, 17760295, 17825832, 2148761600, 1310721, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 16777238, 16810007, 16842776, 16875545,
                    16908314, 16941083, 16973852, 17006621, 17039390, 17203225, 17268764,
                    17432605, 17334302, 17367071, 17399840, 17498145, 17563682, 17629219,
                    17694756, 17760295, 17825832, 17891369, 17956906, 2148761600,
                    1310721, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 16777238, 16810007, 16842776,
                    16875545, 16908314, 16941083, 16973852, 17006621, 17039390, 17203225,
                    17268764, 17432605, 17334302, 17367071, 17399840, 17498145, 17563682,
                    17629219, 17694756, 18022437, 17760295, 17825832, 17891369, 17956906,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 16777238, 16810007,
                    16842776, 16875545, 16908314, 16941083, 16973852, 17006621, 17039390,
                    17203225, 17268764, 17432605, 17334302, 17367071, 17399840, 17498145,
                    17563682, 17629219, 17694756, 18022437, 18087974, 17760295, 17825832,
                    17891369, 17956906, 2148761600, 1310721, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 16777238, 16810007, 16842776, 16875545, 16908314,
                    16941083, 16973852, 17006621, 17039390, 17203225, 17268764, 17432605,
                    17334302, 17367071, 17399840, 17498145, 17563682, 17629219, 17694756,
                    18022437, 18087974, 17760295, 17825832, 17891369, 17956906, 18153515,
                    196681, 229450, 2147614720, 98305, 18382878, 2165997657, 18579469,
                    2166161408, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 19202104, 20906041, 20971578, 24084540, 24215613,
                    21725246, 24510527, 23756864, 23822401, 23887938, 23953475, 557124,
                    589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 18710547, 2166226944, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    19202104, 20906041, 20971578, 24084540, 24215613, 21725246, 24510527,
                    23756864, 23822401, 23887938, 23953475, 18710547, 2148761600,
                    1703937, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 19005442,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 18939905, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148827136, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    196681, 229450, 720971, 753740, 786509, 819278, 852047, 884816,
                    917585, 950354, 983123, 1015892, 1048661, 1081430, 19300354,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 1703937, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 1802241, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19660818, 19759129, 19824668, 19988509, 19890206, 19922975, 19955744,
                    20054049, 20119586, 20185123, 20250660, 20578341, 20643878, 20316199,
                    20381736, 20447273, 20512810, 20709419, 20774956, 2148761600,
                    2260993, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 6062102, 6094871, 6127640,
                    6160409, 6291482, 6324251, 6357020, 6389789, 6422558, 7241743,
                    19726355, 2148761600, 19234817, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 19333142,
                    19365911, 19398680, 19431449, 19464218, 19496987, 19529756, 19562525,
                    19595294, 2148761600, 19234817, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 19333142,
                    19365911, 19398680, 19431449, 19464218, 19496987, 19529756, 19562525,
                    19595294, 19824668, 19988509, 19890206, 19922975, 19955744, 20054049,
                    20119586, 20185123, 20250660, 20316199, 20381736, 20447273, 20512810,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19890206, 19922975, 19955744, 2148761600, 19234817, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 19333142, 19365911, 19398680, 19431449,
                    19464218, 19496987, 19529756, 19562525, 19595294, 2148761600,
                    19234817, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19890206, 19922975, 19955744, 2148761600, 19234817, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 19333142, 19365911, 19398680, 19431449,
                    19464218, 19496987, 19529756, 19562525, 19595294, 19824668, 19988509,
                    19890206, 19922975, 19955744, 2148761600, 19234817, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 19333142, 19365911, 19398680, 19431449,
                    19464218, 19496987, 19529756, 19562525, 19595294, 19824668, 19988509,
                    19890206, 19922975, 19955744, 2148761600, 19234817, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 19333142, 19365911, 19398680, 19431449,
                    19464218, 19496987, 19529756, 19562525, 19595294, 19824668, 19988509,
                    19890206, 19922975, 19955744, 20054049, 20119586, 2148761600,
                    19234817, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294, 19824668,
                    19988509, 19890206, 19922975, 19955744, 20054049, 20119586,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19824668, 19988509, 19890206, 19922975, 19955744, 20054049, 20119586,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19824668, 19988509, 19890206, 19922975, 19955744, 20054049, 20119586,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19824668, 19988509, 19890206, 19922975, 19955744, 20054049, 20119586,
                    20185123, 20250660, 20316199, 20381736, 2148761600, 19234817,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294, 19824668,
                    19988509, 19890206, 19922975, 19955744, 20054049, 20119586, 20185123,
                    20250660, 20316199, 20381736, 2148761600, 19234817, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 19333142, 19365911, 19398680, 19431449,
                    19464218, 19496987, 19529756, 19562525, 19595294, 19759129, 19824668,
                    19988509, 19890206, 19922975, 19955744, 20054049, 20119586, 20185123,
                    20250660, 20316199, 20381736, 20447273, 20512810, 2148761600,
                    19234817, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294, 19759129,
                    19824668, 19988509, 19890206, 19922975, 19955744, 20054049, 20119586,
                    20185123, 20250660, 20578341, 20316199, 20381736, 20447273, 20512810,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    19759129, 19824668, 19988509, 19890206, 19922975, 19955744, 20054049,
                    20119586, 20185123, 20250660, 20578341, 20643878, 20316199, 20381736,
                    20447273, 20512810, 2148761600, 19234817, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 19333142, 19365911, 19398680, 19431449, 19464218,
                    19496987, 19529756, 19562525, 19595294, 19759129, 19824668, 19988509,
                    19890206, 19922975, 19955744, 20054049, 20119586, 20185123, 20250660,
                    20578341, 20643878, 20316199, 20381736, 20447273, 20512810, 20709419,
                    20873235, 2166226944, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 19202104, 20906041, 20971578, 24084540,
                    24215613, 21725246, 24510527, 23756864, 23822401, 23887938, 23953475,
                    20938771, 2166226944, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 19202104, 20906041, 20971578, 24084540,
                    24215613, 21725246, 24510527, 23756864, 23822401, 23887938, 23953475,
                    21004289, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 21069826, 2588687, 2168586240, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    21168184, 21266489, 21332026, 21463100, 21594173, 21725246, 26968127,
                    23756864, 23822401, 23887938, 23953475, 21135379, 2168586240,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18579469, 18776080, 18808854,
                    18841623, 18874392, 18907161, 19038234, 19071003, 19103772, 19136541,
                    19169310, 21168184, 21266489, 21332026, 21463100, 21594173, 21725246,
                    26968127, 23756864, 23822401, 23887938, 23953475, 2148761600,
                    19234817, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294, 21233683,
                    2168586240, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 21168184, 21266489, 21332026, 21463100, 21594173,
                    21725246, 26968127, 23756864, 23822401, 23887938, 23953475, 21299219,
                    2168586240, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 21168184, 21266489, 21332026, 21463100, 21594173,
                    21725246, 26968127, 23756864, 23822401, 23887938, 23953475, 21364737,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    21430274, 2588687, 2168586240, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 18579469, 18776080, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310, 21168184,
                    21266489, 21332026, 21463100, 21594173, 21725246, 26968127, 23756864,
                    23822401, 23887938, 23953475, 21495809, 2148761600, 1376257,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 21561346,
                    2588687, 2168586240, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21168184, 21266489, 21332026, 21463100,
                    21594173, 21725246, 26968127, 23756864, 23822401, 23887938, 23953475,
                    21626881, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 21692418, 2588687, 2168586240, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    21168184, 21266489, 21332026, 21463100, 21594173, 21725246, 26968127,
                    23756864, 23822401, 23887938, 23953475, 2169241600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18579469, 18776080, 18808854,
                    18841623, 18874392, 18907161, 19038234, 19071003, 19103772, 19136541,
                    19169310, 21823544, 21921849, 21987386, 22741052, 22872125, 21725246,
                    23003199, 23756864, 23822401, 23887938, 23953475, 21790739,
                    2169241600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 21823544, 21921849, 21987386, 22741052, 22872125,
                    21725246, 23003199, 23756864, 23822401, 23887938, 23953475,
                    2148761600, 19234817, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 19333142, 19365911,
                    19398680, 19431449, 19464218, 19496987, 19529756, 19562525, 19595294,
                    21889043, 2169241600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21823544, 21921849, 21987386, 22741052,
                    22872125, 21725246, 23003199, 23756864, 23822401, 23887938, 23953475,
                    21954579, 2169241600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21823544, 21921849, 21987386, 22741052,
                    22872125, 21725246, 23003199, 23756864, 23822401, 23887938, 23953475,
                    22020097, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 22085634, 2588687, 2169602048, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    22183992, 22282297, 22347834, 22478908, 22609981, 21725246, 26509375,
                    23756864, 23822401, 23887938, 23953475, 22151187, 2169602048,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18579469, 18776080, 18808854,
                    18841623, 18874392, 18907161, 19038234, 19071003, 19103772, 19136541,
                    19169310, 22183992, 22282297, 22347834, 22478908, 22609981, 21725246,
                    26509375, 23756864, 23822401, 23887938, 23953475, 2148761600,
                    19234817, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 19333142, 19365911, 19398680,
                    19431449, 19464218, 19496987, 19529756, 19562525, 19595294, 22249491,
                    2169602048, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 22183992, 22282297, 22347834, 22478908, 22609981,
                    21725246, 26509375, 23756864, 23822401, 23887938, 23953475, 22315027,
                    2169602048, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 22183992, 22282297, 22347834, 22478908, 22609981,
                    21725246, 26509375, 23756864, 23822401, 23887938, 23953475, 22380545,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    22446082, 2588687, 2169602048, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 18579469, 18776080, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310, 22183992,
                    22282297, 22347834, 22478908, 22609981, 21725246, 26509375, 23756864,
                    23822401, 23887938, 23953475, 22511617, 2148761600, 1376257,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 22577154,
                    2588687, 2169602048, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 22183992, 22282297, 22347834, 22478908,
                    22609981, 21725246, 26509375, 23756864, 23822401, 23887938, 23953475,
                    22642689, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 22708226, 2588687, 2169602048, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    22183992, 22282297, 22347834, 22478908, 22609981, 21725246, 26509375,
                    23756864, 23822401, 23887938, 23953475, 22773761, 2148761600,
                    1376257, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 1671190, 1736727, 1769496,
                    1835033, 1900570, 1933339, 1966108, 1998877, 2031646, 22839298,
                    2588687, 2169241600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21823544, 21921849, 21987386, 22741052,
                    22872125, 21725246, 23003199, 23756864, 23822401, 23887938, 23953475,
                    22904833, 2148761600, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 22970370, 2588687, 2169241600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18579469, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    21823544, 21921849, 21987386, 22741052, 22872125, 21725246, 23003199,
                    23756864, 23822401, 23887938, 23953475, 23035905, 2170552320,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    557124, 589893, 622662, 655431, 688200, 196681, 229450, 720971,
                    753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
                    1015892, 1048661, 1081430, 23134253, 23167022, 23199791, 23232560,
                    23265329, 23298098, 23330867, 23363636, 23396405, 23429174, 23461943,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    23527439, 23560208, 2148761600, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 18808854, 18841623, 18874392, 18907161, 19038234,
                    19071003, 19103772, 19136541, 19169310, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    2588687, 23724034, 2169241600, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 18579469, 18776080, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310, 21823544,
                    21921849, 21987386, 22741052, 22872125, 21725246, 23003199, 23756864,
                    23822401, 23887938, 23953475, 23855120, 23920656, 2148761600,
                    13008897, 2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310, 23527439,
                    24051728, 24117249, 2148761600, 1376257, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 1671190, 1736727, 1769496, 1835033, 1900570, 1933339,
                    1966108, 1998877, 2031646, 24182786, 2588687, 2166226944, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18579469, 18776080, 18808854,
                    18841623, 18874392, 18907161, 19038234, 19071003, 19103772, 19136541,
                    19169310, 19202104, 20906041, 20971578, 24084540, 24215613, 21725246,
                    24510527, 23756864, 23822401, 23887938, 23953475, 24248321,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    24313858, 2588687, 2166226944, 13008897, 2148892675, 2148925444,
                    2148958213, 2148990982, 2149023751, 2149056520, 2149089289,
                    2149122058, 18579469, 18776080, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310, 19202104,
                    20906041, 20971578, 24084540, 24215613, 21725246, 24510527, 23756864,
                    23822401, 23887938, 23953475, 2148761600, 1376257, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 1671190, 1736727, 1769496, 1835033, 1900570,
                    1933339, 1966108, 1998877, 2031646, 24444930, 2588687, 24477712,
                    24543233, 2170552320, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 557124, 589893, 622662, 655431, 688200, 196681,
                    229450, 720971, 753740, 786509, 819278, 852047, 884816, 917585,
                    950354, 983123, 1015892, 1048661, 1081430, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    24674306, 2166226944, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 19202104, 20906041, 20971578, 24084540,
                    24215613, 21725246, 24510527, 23756864, 23822401, 23887938, 23953475,
                    2166161408, 13008897, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 18579469, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 19202104, 20906041, 20971578, 24084540, 24215613,
                    21725246, 24510527, 23756864, 23822401, 23887938, 23953475, 557124,
                    589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430, 2147614720, 98305, 24838174, 196681, 229450,
                    2147614720, 98305, 24838174, 24936493, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 24969229, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 24969229, 25002006,
                    25034775, 25067544, 25100313, 25231386, 25264155, 25296924, 25329693,
                    25362462, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 25002006,
                    25034775, 25067544, 25100313, 25231386, 25264155, 25296924, 25329693,
                    25362462, 2148761600, 1703937, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 25002006,
                    25034775, 25067544, 25100313, 25231386, 25264155, 25296924, 25329693,
                    25362462, 2148761600, 1802241, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 25002006,
                    25034775, 25067544, 25100313, 25231386, 25264155, 25296924, 25329693,
                    25362462, 2148761600, 25133057, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 25002006,
                    25034775, 25067544, 25100313, 25231386, 25264155, 25296924, 25329693,
                    25362462, 2148827136, 1376257, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 1671190,
                    1736727, 1769496, 1835033, 1900570, 1933339, 1966108, 1998877,
                    2031646, 196681, 229450, 720971, 753740, 786509, 819278, 852047,
                    884816, 917585, 950354, 983123, 1015892, 1048661, 1081430, 25198594,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 25133057, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    25428013, 25460782, 25493551, 25526320, 25559089, 25591858, 25624627,
                    25657396, 25690165, 25722934, 25755703, 2148761600, 1310721,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 25002006, 25034775, 25067544,
                    25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    2148761600, 1310721, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 25002006, 25034775,
                    25067544, 25100313, 25231386, 25264155, 25296924, 25329693, 25362462,
                    25853967, 2148761600, 1310721, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 24969229,
                    25002006, 25034775, 25067544, 25100313, 25231386, 25264155, 25296924,
                    25329693, 25362462, 25952271, 25985038, 26181647, 2147614720, 98305,
                    24838174, 26312720, 26378254, 26542081, 2170552320, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    557124, 589893, 622662, 655431, 688200, 196681, 229450, 720971,
                    753740, 786509, 819278, 852047, 884816, 917585, 950354, 983123,
                    1015892, 1048661, 1081430, 2148761600, 13008897, 2148892675,
                    2148925444, 2148958213, 2148990982, 2149023751, 2149056520,
                    2149089289, 2149122058, 18776080, 18808854, 18841623, 18874392,
                    18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    26673154, 2169602048, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 22183992, 22282297, 22347834, 22478908,
                    22609981, 21725246, 26509375, 23756864, 23822401, 23887938, 23953475,
                    26738747, 2169602048, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 22183992, 22282297, 22347834, 22478908,
                    22609981, 21725246, 26509375, 23756864, 23822401, 23887938, 23953475,
                    26935355, 2169241600, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21823544, 21921849, 21987386, 22741052,
                    22872125, 21725246, 23003199, 23756864, 23822401, 23887938, 23953475,
                    27000833, 2170552320, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18776080,
                    18808854, 18841623, 18874392, 18907161, 19038234, 19071003, 19103772,
                    19136541, 19169310, 557124, 589893, 622662, 655431, 688200, 196681,
                    229450, 720971, 753740, 786509, 819278, 852047, 884816, 917585,
                    950354, 983123, 1015892, 1048661, 1081430, 2148761600, 13008897,
                    2148892675, 2148925444, 2148958213, 2148990982, 2149023751,
                    2149056520, 2149089289, 2149122058, 18776080, 18808854, 18841623,
                    18874392, 18907161, 19038234, 19071003, 19103772, 19136541, 19169310,
                    2148761600, 1376257, 2148892675, 2148925444, 2148958213, 2148990982,
                    2149023751, 2149056520, 2149089289, 2149122058, 1671190, 1736727,
                    1769496, 1835033, 1900570, 1933339, 1966108, 1998877, 2031646,
                    27131906, 2168586240, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21168184, 21266489, 21332026, 21463100,
                    21594173, 21725246, 26968127, 23756864, 23822401, 23887938, 23953475,
                    27197499, 2168586240, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 21168184, 21266489, 21332026, 21463100,
                    21594173, 21725246, 26968127, 23756864, 23822401, 23887938, 23953475,
                    27263035, 2166226944, 13008897, 2148892675, 2148925444, 2148958213,
                    2148990982, 2149023751, 2149056520, 2149089289, 2149122058, 18579469,
                    18776080, 18808854, 18841623, 18874392, 18907161, 19038234, 19071003,
                    19103772, 19136541, 19169310, 19202104, 20906041, 20971578, 24084540,
                    24215613, 21725246, 24510527, 23756864, 23822401, 23887938, 23953475,
                    2147614720, 98305, 27361310, 196681, 229450, 2147614720, 98305,
                    27361310, 18579469, 24936493, 2147549184, 98305, 18382878, 557124,
                    589893, 622662, 655431, 688200, 196681, 229450, 720971, 753740,
                    786509, 819278, 852047, 884816, 917585, 950354, 983123, 1015892,
                    1048661, 1081430,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 23, 23, 26, 26, 28, 28, 28, 28, 30, 30, 33, 33, 35, 56, 56, 56,
                    56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 56, 57,
                    57, 58, 59, 60, 79, 79, 112, 112, 145, 145, 145, 145, 145, 145, 145,
                    145, 145, 164, 183, 202, 221, 254, 273, 306, 325, 344, 363, 382, 401,
                    407, 426, 437, 456, 475, 494, 527, 527, 528, 529, 529, 530, 531, 531,
                    533, 533, 552, 552, 552, 552, 553, 572, 572, 573, 573, 574, 589, 589,
                    589, 589, 604, 604, 607, 608, 608, 610, 613, 613, 613, 613, 613, 613,
                    614, 614, 629, 629, 630, 630, 650, 650, 654, 678, 678, 678, 698, 731,
                    732, 751, 770, 789, 808, 809, 809, 812, 836, 838, 841, 841, 843, 864,
                    864, 865, 865, 866, 886, 886, 887, 888, 888, 908, 908, 927, 946, 965,
                    984, 1003, 1022, 1022, 1023, 1042, 1042, 1043, 1043, 1062, 1095,
                    1096, 1115, 1134, 1153, 1172, 1191, 1210, 1229, 1248, 1267, 1286,
                    1305, 1324, 1343, 1362, 1395, 1396, 1415, 1434, 1453, 1472, 1491,
                    1510, 1521, 1540, 1559, 1578, 1597, 1616, 1635, 1654, 1687, 1688,
                    1707, 1726, 1745, 1764, 1783, 1802, 1804, 1804, 1823, 1824, 1824,
                    1825, 1825, 1825, 1825, 1825, 1825, 1825, 1825, 1825, 1825, 1825,
                    1825, 1825, 1825, 1836, 1855, 1874, 1893, 1895, 1914, 1933, 1952,
                    1971, 1990, 2009, 2028, 2047, 2066, 2085, 2104, 2104, 2123, 2136,
                    2155, 2158, 2177, 2177, 2196, 2196, 2215, 2215, 2234, 2237, 2256,
                    2261, 2280, 2285, 2304, 2311, 2330, 2337, 2356, 2363, 2382, 2389,
                    2408, 2419, 2438, 2449, 2468, 2482, 2501, 2516, 2535, 2551, 2570,
                    2587, 2587, 2606, 2606, 2625, 2625, 2644, 2644, 2663, 2663, 2682,
                    2682, 2701, 2701, 2720, 2720, 2739, 2739, 2758, 2758, 2777, 2777,
                    2779, 2798, 2817, 2830, 2849, 2852, 2871, 2890, 2909, 2928, 2931,
                    2950, 2955, 2974, 2979, 2998, 3005, 3024, 3031, 3050, 3057, 3076,
                    3083, 3102, 3113, 3132, 3143, 3162, 3176, 3195, 3210, 3229, 3245,
                    3264, 3281, 3300, 3319, 3338, 3357, 3376, 3395, 3414, 3433, 3452,
                    3471, 3490, 3509, 3511, 3530, 3549, 3562, 3581, 3584, 3603, 3622,
                    3641, 3660, 3663, 3682, 3687, 3706, 3711, 3730, 3737, 3756, 3763,
                    3782, 3789, 3808, 3815, 3834, 3845, 3864, 3875, 3894, 3908, 3927,
                    3942, 3961, 3977, 3996, 4013, 4014, 4014, 4015, 4015, 4016, 4016,
                    4016, 4016, 4016, 4017, 4017, 4019, 4023, 4025, 4029, 4049, 4049,
                    4050, 4050, 4050, 4050, 4050, 4050, 4051, 4070, 4103, 4104, 4123,
                    4142, 4161, 4180, 4199, 4218, 4237, 4256, 4275, 4294, 4313, 4332,
                    4334, 4353, 4372, 4385, 4404, 4407, 4426, 4445, 4464, 4483, 4486,
                    4505, 4510, 4529, 4534, 4553, 4560, 4579, 4586, 4605, 4612, 4631,
                    4638, 4657, 4668, 4687, 4698, 4717, 4731, 4750, 4765, 4784, 4800,
                    4819, 4836, 4836, 4837, 4840, 4840, 4841, 4841, 4843, 4862, 4863,
                    4882, 4901, 4920, 4939, 4958, 4977, 4996, 5015, 5034, 5053, 5072,
                    5085, 5104, 5107, 5126, 5145, 5164, 5183, 5186, 5205, 5210, 5229,
                    5234, 5253, 5260, 5279, 5286, 5305, 5312, 5331, 5338, 5357, 5368,
                    5387, 5398, 5417, 5431, 5450, 5465, 5484, 5500, 5519, 5536, 5555,
                    5574, 5593, 5612, 5631, 5650, 5669, 5688, 5707, 5726, 5727, 5746,
                    5747, 5766, 5785, 5804, 5823, 5842, 5861, 5880, 5899, 5918, 5937,
                    5956, 5975, 5977, 5996, 6015, 6028, 6047, 6050, 6069, 6088, 6107,
                    6126, 6129, 6148, 6153, 6172, 6177, 6196, 6203, 6222, 6229, 6248,
                    6255, 6274, 6281, 6300, 6311, 6330, 6341, 6360, 6374, 6393, 6408,
                    6427, 6443, 6462, 6479, 6479, 6479, 6479, 6481, 6484, 6484, 6485,
                    6485, 6486, 6486, 6486, 6537, 6538, 6570, 6571, 6571, 6590, 6609,
                    6628, 6647, 6680, 6681, 6700, 6719, 6738, 6757, 6776, 6795, 6814,
                    6847, 6848, 6867, 6886, 6905, 6924, 6943, 6962, 6981, 7000, 7019,
                    7038, 7057, 7076, 7078, 7097, 7116, 7129, 7148, 7151, 7170, 7189,
                    7208, 7227, 7230, 7249, 7254, 7273, 7278, 7297, 7304, 7323, 7330,
                    7349, 7356, 7375, 7382, 7401, 7412, 7431, 7442, 7461, 7475, 7494,
                    7509, 7528, 7544, 7563, 7580, 7581, 7613, 7614, 7646, 7647, 7666,
                    7668, 7700, 7701, 7733, 7752, 7753, 7785, 7786, 7818, 7819, 7838,
                    7840, 7872, 7873, 7892, 7894, 7926, 7927, 7946, 7948, 7980, 8012,
                    8013, 8045, 8064, 8065, 8097, 8098, 8130, 8131, 8150, 8152, 8184,
                    8185, 8217, 8236, 8237, 8269, 8270, 8302, 8303, 8322, 8324, 8356,
                    8357, 8376, 8378, 8410, 8411, 8430, 8432, 8464, 8465, 8484, 8486,
                    8518, 8519, 8538, 8540, 8572, 8573, 8612, 8612, 8623, 8642, 8661,
                    8680, 8699, 8718, 8737, 8756, 8775, 8794, 8813, 8832, 8834, 8853,
                    8853, 8873, 8892, 8893, 8894, 8926, 8926, 8926, 8927, 8927, 8928,
                    8928, 8947, 8948, 8949, 8949, 8950, 8969, 8971, 9003, 9004, 9023,
                    9025, 9057, 9057, 9076, 9078, 9079, 9079, 9080, 9119, 9139, 9158,
                    9159, 9191, 9191, 9242, 9242, 9245, 9247, 9250, 9251, 9271, 9291,
                    9310, 9329, 9348, 9367, 9400, 9401, 9420, 9439, 9458, 9477, 9496,
                    9515, 9526, 9545, 9564, 9583, 9602, 9621, 9640, 9659, 9678, 9697,
                    9716, 9735, 9735, 9736, 9756, 9756, 9757, 9758, 9758, 9758, 9758,
                    9758, 9758, 9759, 9762, 9762, 9762, 9763, 9763, 9764, 9764, 9764,
                    9764, 9764, 9765, 9804, 9824, 9843, 9844, 9876, 9877, 9909, 9909,
                    9909, 9909, 9909, 9910, 9942, 9943, 9982, 10002, 10021, 10022, 10054,
                    10055, 10087, 10088, 10120, 10120, 10123, 10125, 10128, 10130, 10130,
                    10152, 10152, 10152,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2165932052, 2165932053, 2165932055, 2165964824, 2150760473,
                    2166030362, 2147909659, 2150793248, 2150826017, 2150858786,
                    2150301733, 2150465576, 2150498345, 2151120948, 2174812213,
                    2174976057, 2175041594, 2150629402, 2147909659, 2147745817,
                    2147778619, 2147844156, 2147811353, 2147876890, 2147909659,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150891555,
                    2150924324, 2150301733, 2150465576, 2150498345, 2151120948,
                    2151186485, 2151940160, 2152038465, 2148630597, 2149777450,
                    2149810248, 2149908553, 2165801034, 2165833803, 2149548032,
                    2149548033, 2149548034, 2164555779, 2164555780, 2164555781,
                    2165768198, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2150137881, 2150170654, 2164195359, 2150268960, 2150301733,
                    2150465576, 2150498345, 2150531133, 2151612478, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2150006790, 2150006791, 2150006792, 2150137881, 2150170654,
                    2162360351, 2150268960, 2150301733, 2150465576, 2150498345,
                    2150531133, 2151612478, 2149548032, 2149548033, 2149548034,
                    2154528771, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2149548032, 2149548033, 2149548034, 2154496003, 2149548032,
                    2149548033, 2149548034, 2154463235, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2150006790,
                    2150006791, 2150006792, 2150137881, 2150170654, 2151546911,
                    2150268960, 2150301733, 2150465576, 2150498345, 2150531133,
                    2151612478, 2149548032, 2149548033, 2149548034, 2154430467,
                    2154430468, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2150137881, 2150170654, 2164129823, 2150268960, 2150301733,
                    2150465576, 2150498345, 2150531133, 2151612478, 2149548032,
                    2149548033, 2149548034, 2154364931, 2154364932, 2149548032,
                    2149548033, 2149548034, 2154332163, 2154332164, 2149548032,
                    2149548033, 2149548034, 2154299395, 2154299396, 2149548032,
                    2149548033, 2149548034, 2154266627, 2154266628, 2149548032,
                    2149548033, 2149548034, 2154233859, 2154233860, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2152398854, 2152398855, 2152431660, 2152529965, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2156298246, 2156298247, 2149548032, 2149548033, 2149548034,
                    2154561539, 2154627076, 2154627077, 2162294790, 2162294791,
                    2162294792, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2150137881, 2150170654, 2150203423, 2150268960, 2150301733,
                    2150465576, 2150498345, 2150531133, 2151612478, 2149875754,
                    2149941296, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150105094, 2150105095, 2149548032,
                    2149548033, 2149548034, 2154397699, 2154397700, 2150367301,
                    2150137881, 2150170654, 2150268960, 2150301733, 2150432807,
                    2150465576, 2150498345, 2150531133, 2150596670, 2150989894,
                    2151055431, 2150137881, 2150563870, 2150268960, 2150301733,
                    2150465576, 2150498345, 2160361498, 2147909659, 2160394278,
                    2160427074, 2162131011, 2162229316, 2147745817, 2147778619,
                    2150727740, 2147876890, 2147909659, 2150137881, 2150170654,
                    2150268960, 2150301733, 2151022631, 2150465576, 2150498345,
                    2150531133, 2150596670, 2150760473, 2150793248, 2150826017,
                    2151153698, 2150301733, 2150465576, 2150498345, 2160295962,
                    2147909659, 2160328732, 2151776285, 2150760473, 2150629402,
                    2147909659, 2159738908, 2151776285, 2150793248, 2150826017,
                    2150858786, 2150891555, 2159804452, 2150301733, 2150465576,
                    2150498345, 2151120948, 2151186485, 2151940160, 2152038465,
                    2149548032, 2149548033, 2149548034, 2158460931, 2158460932,
                    2158460933, 2159968262, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2150006790, 2150006791,
                    2150006792, 2150137881, 2150170654, 2151383071, 2150268960,
                    2150301733, 2150465576, 2150498345, 2150531133, 2151612478,
                    2149548032, 2149548033, 2149548034, 2154397699, 2154397700,
                    2149548032, 2149548033, 2149548034, 2154528771, 2149548032,
                    2149548033, 2149548034, 2154496003, 2149548032, 2149548033,
                    2149548034, 2154463235, 2159869980, 2151776285, 2159902783,
                    2150760473, 2159738908, 2151776285, 2150793248, 2150826017,
                    2150858786, 2150891555, 2159804452, 2150301733, 2150465576,
                    2150498345, 2151120948, 2151186485, 2151940160, 2152038465,
                    2147745817, 2147778619, 2151710780, 2151743516, 2151776285,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150891555,
                    2151874596, 2150301733, 2150465576, 2150498345, 2151120948,
                    2151186485, 2151940160, 2152038465, 2150760473, 2150793248,
                    2150826017, 2150858786, 2152005667, 2150301733, 2150465576,
                    2150498345, 2151120948, 2151186485, 2149548032, 2149548033,
                    2149548034, 2158460931, 2158460932, 2158460933, 2159673350,
                    2149548032, 2149548033, 2149548034, 2154430467, 2154430468,
                    2149548032, 2149548033, 2149548034, 2154364931, 2154364932,
                    2149548032, 2149548033, 2149548034, 2154332163, 2154332164,
                    2149548032, 2149548033, 2149548034, 2154299395, 2154299396,
                    2149548032, 2149548033, 2149548034, 2154266627, 2154266628,
                    2149548032, 2149548033, 2149548034, 2154233859, 2154233860,
                    2149548032, 2149548033, 2149548034, 2149613571, 2149679108,
                    2149679109, 2152497158, 2152497159, 2149548032, 2149548033,
                    2149548034, 2153414659, 2153480196, 2153480197, 2153938950,
                    2153938951, 2153938952, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2150006790, 2150006791,
                    2150006792, 2150137881, 2150170654, 2152661023, 2150268960,
                    2150301733, 2150465576, 2150498345, 2150531133, 2151612478,
                    2149548032, 2149548033, 2149548034, 2154397699, 2154397700,
                    2149548032, 2149548033, 2149548034, 2154528771, 2149548032,
                    2149548033, 2149548034, 2154496003, 2149548032, 2149548033,
                    2149548034, 2154463235, 2149548032, 2149548033, 2149548034,
                    2154430467, 2154430468, 2149548032, 2149548033, 2149548034,
                    2154364931, 2154364932, 2149548032, 2149548033, 2149548034,
                    2154332163, 2154332164, 2149548032, 2149548033, 2149548034,
                    2154299395, 2154299396, 2149548032, 2149548033, 2149548034,
                    2154266627, 2154266628, 2149548032, 2149548033, 2149548034,
                    2154233859, 2154233860, 2149548032, 2149548033, 2149548034,
                    2154528771, 2149548032, 2149548033, 2149548034, 2154496003,
                    2149548032, 2149548033, 2149548034, 2154463235, 2149548032,
                    2149548033, 2149548034, 2154430467, 2154430468, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2150006790, 2150006791, 2150006792, 2150137881, 2150170654,
                    2153185311, 2150268960, 2150301733, 2150465576, 2150498345,
                    2150531133, 2151612478, 2149548032, 2149548033, 2149548034,
                    2154397699, 2154397700, 2149548032, 2149548033, 2149548034,
                    2154364931, 2154364932, 2149548032, 2149548033, 2149548034,
                    2154332163, 2154332164, 2149548032, 2149548033, 2149548034,
                    2154299395, 2154299396, 2149548032, 2149548033, 2149548034,
                    2154266627, 2154266628, 2149548032, 2149548033, 2149548034,
                    2154233859, 2154233860, 2149548032, 2149548033, 2149548034,
                    2153414659, 2153480196, 2153480197, 2156298246, 2156298247,
                    2149548032, 2149548033, 2149548034, 2154561539, 2154627076,
                    2154627077, 2156986374, 2156986375, 2156986376, 2149548032,
                    2149548033, 2149548034, 2154528771, 2149548032, 2149548033,
                    2149548034, 2154496003, 2149548032, 2149548033, 2149548034,
                    2154463235, 2149548032, 2149548033, 2149548034, 2154430467,
                    2154430468, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2150137881, 2150170654, 2153709599, 2150268960, 2150301733,
                    2150465576, 2150498345, 2150531133, 2151612478, 2149548032,
                    2149548033, 2149548034, 2154397699, 2154397700, 2149548032,
                    2149548033, 2149548034, 2154364931, 2154364932, 2149548032,
                    2149548033, 2149548034, 2154332163, 2154332164, 2149548032,
                    2149548033, 2149548034, 2154299395, 2154299396, 2149548032,
                    2149548033, 2149548034, 2154266627, 2154266628, 2149548032,
                    2149548033, 2149548034, 2154233859, 2154233860, 2149548032,
                    2149548033, 2149548034, 2153414659, 2153480196, 2153480197,
                    2150105094, 2150105095, 2149548032, 2149548033, 2149548034,
                    2154561539, 2154627076, 2154627077, 2156298246, 2156298247,
                    2149548032, 2149548033, 2149548034, 2154561539, 2154627076,
                    2154627077, 2154692614, 2154692615, 2154692616, 2149548032,
                    2149548033, 2149548034, 2154561539, 2154627076, 2154627077,
                    2150105094, 2150105095, 2149548032, 2149548033, 2149548034,
                    2154627075, 2154627076, 2154627077, 2155085830, 2149548032,
                    2149548033, 2149548034, 2154528771, 2149548032, 2149548033,
                    2149548034, 2154496003, 2149548032, 2149548033, 2149548034,
                    2154463235, 2149548032, 2149548033, 2149548034, 2154430467,
                    2154430468, 2149548032, 2149548033, 2149548034, 2154364931,
                    2154364932, 2149548032, 2149548033, 2149548034, 2154332163,
                    2154332164, 2149548032, 2149548033, 2149548034, 2154299395,
                    2154299396, 2149548032, 2149548033, 2149548034, 2154266627,
                    2154266628, 2149548032, 2149548033, 2149548034, 2154233859,
                    2154233860, 2149548032, 2149548033, 2149548034, 2155151363,
                    2155151364, 2155151365, 2149548032, 2149548033, 2149548034,
                    2155216899, 2155216900, 2155216901, 2149548032, 2149548033,
                    2149548034, 2155282435, 2155282436, 2155282437, 2149548032,
                    2149548033, 2149548034, 2155347971, 2155347972, 2155347973,
                    2149548032, 2149548033, 2149548034, 2155413507, 2155413508,
                    2155413509, 2149548032, 2149548033, 2149548034, 2155479043,
                    2155479044, 2155479045, 2149548032, 2149548033, 2149548034,
                    2155544579, 2155544580, 2155544581, 2149548032, 2149548033,
                    2149548034, 2155610115, 2155610116, 2155610117, 2149548032,
                    2149548033, 2149548034, 2155675651, 2155675652, 2155675653,
                    2149548032, 2149548033, 2149548034, 2155741187, 2155741188,
                    2155741189, 2149548032, 2149548033, 2149548034, 2155806723,
                    2155806724, 2155806725, 2149548032, 2149548033, 2149548034,
                    2155872259, 2155872260, 2155872261, 2149548032, 2149548033,
                    2149548034, 2155937795, 2155937796, 2155937797, 2149548032,
                    2149548033, 2149548034, 2156003331, 2156003332, 2156003333,
                    2149548032, 2149548033, 2149548034, 2156068867, 2156068868,
                    2156068869, 2149548032, 2149548033, 2149548034, 2156134403,
                    2156134404, 2156134405, 2149548032, 2149548033, 2149548034,
                    2156199939, 2156199940, 2156199941, 2149548032, 2149548033,
                    2149548034, 2156265475, 2156265476, 2156265477, 2149548032,
                    2149548033, 2149548034, 2154561539, 2154627076, 2154627077,
                    2156363782, 2156363783, 2149548032, 2149548033, 2149548034,
                    2154561539, 2154627076, 2154627077, 2156429318, 2156429319,
                    2149548032, 2149548033, 2149548034, 2154561539, 2154627076,
                    2154627077, 2156494854, 2156494855, 2149548032, 2149548033,
                    2149548034, 2154561539, 2154627076, 2154627077, 2156560390,
                    2156560391, 2149548032, 2149548033, 2149548034, 2154561539,
                    2154627076, 2154627077, 2156625926, 2156625927, 2149548032,
                    2149548033, 2149548034, 2154561539, 2154627076, 2154627077,
                    2156691462, 2156691463, 2149548032, 2149548033, 2149548034,
                    2154561539, 2154627076, 2154627077, 2156756998, 2156756999,
                    2149548032, 2149548033, 2149548034, 2154561539, 2154627076,
                    2154627077, 2156822534, 2156822535, 2149548032, 2149548033,
                    2149548034, 2154561539, 2154627076, 2154627077, 2156888070,
                    2156888071, 2149548032, 2149548033, 2149548034, 2154561539,
                    2154627076, 2154627077, 2156953606, 2156953607, 2149548032,
                    2149548033, 2149548034, 2153480195, 2153480196, 2153480197,
                    2155085830, 2149548032, 2149548033, 2149548034, 2157084675,
                    2157084676, 2157084677, 2149548032, 2149548033, 2149548034,
                    2157150211, 2157150212, 2157150213, 2149548032, 2149548033,
                    2149548034, 2155282435, 2155282436, 2155282437, 2149548032,
                    2149548033, 2149548034, 2155347971, 2155347972, 2155347973,
                    2149548032, 2149548033, 2149548034, 2155413507, 2155413508,
                    2155413509, 2149548032, 2149548033, 2149548034, 2157314051,
                    2157314052, 2157314053, 2149548032, 2149548033, 2149548034,
                    2157379587, 2157379588, 2157379589, 2149548032, 2149548033,
                    2149548034, 2157445123, 2157445124, 2157445125, 2149548032,
                    2149548033, 2149548034, 2157510659, 2157510660, 2157510661,
                    2149548032, 2149548033, 2149548034, 2157576195, 2157576196,
                    2157576197, 2149548032, 2149548033, 2149548034, 2157641731,
                    2157641732, 2157641733, 2149548032, 2149548033, 2149548034,
                    2157707267, 2157707268, 2157707269, 2149548032, 2149548033,
                    2149548034, 2157772803, 2157772804, 2157772805, 2149548032,
                    2149548033, 2149548034, 2157838339, 2157838340, 2157838341,
                    2149548032, 2149548033, 2149548034, 2157903875, 2157903876,
                    2157903877, 2149548032, 2149548033, 2149548034, 2157969411,
                    2157969412, 2157969413, 2149548032, 2149548033, 2149548034,
                    2158034947, 2158034948, 2158034949, 2149548032, 2149548033,
                    2149548034, 2158100483, 2158100484, 2158100485, 2149548032,
                    2149548033, 2149548034, 2153414659, 2153480196, 2153480197,
                    2156363782, 2156363783, 2149548032, 2149548033, 2149548034,
                    2153414659, 2153480196, 2153480197, 2156429318, 2156429319,
                    2149548032, 2149548033, 2149548034, 2153414659, 2153480196,
                    2153480197, 2156494854, 2156494855, 2149548032, 2149548033,
                    2149548034, 2153414659, 2153480196, 2153480197, 2156560390,
                    2156560391, 2149548032, 2149548033, 2149548034, 2153414659,
                    2153480196, 2153480197, 2156625926, 2156625927, 2149548032,
                    2149548033, 2149548034, 2153414659, 2153480196, 2153480197,
                    2156691462, 2156691463, 2149548032, 2149548033, 2149548034,
                    2153414659, 2153480196, 2153480197, 2156756998, 2156756999,
                    2149548032, 2149548033, 2149548034, 2153414659, 2153480196,
                    2153480197, 2156822534, 2156822535, 2149548032, 2149548033,
                    2149548034, 2153414659, 2153480196, 2153480197, 2156888070,
                    2156888071, 2149548032, 2149548033, 2149548034, 2153414659,
                    2153480196, 2153480197, 2156953606, 2156953607, 2149548032,
                    2149548033, 2149548034, 2154561539, 2154627076, 2154627077,
                    2158526470, 2158526471, 2158526472, 2149548032, 2149548033,
                    2149548034, 2158460931, 2158460932, 2158460933, 2155085830,
                    2149548032, 2149548033, 2149548034, 2158624771, 2158624772,
                    2158624773, 2149548032, 2149548033, 2149548034, 2158690307,
                    2158690308, 2158690309, 2149548032, 2149548033, 2149548034,
                    2155282435, 2155282436, 2155282437, 2149548032, 2149548033,
                    2149548034, 2155347971, 2155347972, 2155347973, 2149548032,
                    2149548033, 2149548034, 2155413507, 2155413508, 2155413509,
                    2149548032, 2149548033, 2149548034, 2158854147, 2158854148,
                    2158854149, 2149548032, 2149548033, 2149548034, 2158919683,
                    2158919684, 2158919685, 2149548032, 2149548033, 2149548034,
                    2158985219, 2158985220, 2158985221, 2149548032, 2149548033,
                    2149548034, 2159050755, 2159050756, 2159050757, 2149548032,
                    2149548033, 2149548034, 2159116291, 2159116292, 2159116293,
                    2149548032, 2149548033, 2149548034, 2159181827, 2159181828,
                    2159181829, 2149548032, 2149548033, 2149548034, 2159247363,
                    2159247364, 2159247365, 2149548032, 2149548033, 2149548034,
                    2159312899, 2159312900, 2159312901, 2149548032, 2149548033,
                    2149548034, 2159378435, 2159378436, 2159378437, 2149548032,
                    2149548033, 2149548034, 2159443971, 2159443972, 2159443973,
                    2149548032, 2149548033, 2149548034, 2159509507, 2159509508,
                    2159509509, 2149548032, 2149548033, 2149548034, 2159575043,
                    2159575044, 2159575045, 2149548032, 2149548033, 2149548034,
                    2159640579, 2159640580, 2159640581, 2147745817, 2147778619,
                    2160066620, 2147876890, 2147909659, 2151743516, 2151776285,
                    2147745817, 2147778619, 2160132156, 2147876890, 2147909659,
                    2151743516, 2151776285, 2149548032, 2149548033, 2149548034,
                    2158460931, 2158460932, 2158460933, 2160230406, 2149548032,
                    2149548033, 2149548034, 2160885763, 2160885764, 2160885765,
                    2162098182, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2150006790, 2150006791, 2150006792,
                    2150137881, 2150170654, 2160525343, 2150268960, 2150301733,
                    2150465576, 2150498345, 2150531133, 2151612478, 2149548032,
                    2149548033, 2149548034, 2154397699, 2154397700, 2149548032,
                    2149548033, 2149548034, 2154528771, 2149548032, 2149548033,
                    2149548034, 2154496003, 2149548032, 2149548033, 2149548034,
                    2154463235, 2149548032, 2149548033, 2149548034, 2154430467,
                    2154430468, 2149548032, 2149548033, 2149548034, 2154364931,
                    2154364932, 2149548032, 2149548033, 2149548034, 2154332163,
                    2154332164, 2149548032, 2149548033, 2149548034, 2154299395,
                    2154299396, 2149548032, 2149548033, 2149548034, 2154266627,
                    2154266628, 2149548032, 2149548033, 2149548034, 2154233859,
                    2154233860, 2149548032, 2149548033, 2149548034, 2154561539,
                    2154627076, 2154627077, 2160951302, 2160951303, 2160951304,
                    2149548032, 2149548033, 2149548034, 2160885763, 2160885764,
                    2160885765, 2155085830, 2149548032, 2149548033, 2149548034,
                    2161049603, 2161049604, 2161049605, 2149548032, 2149548033,
                    2149548034, 2161115139, 2161115140, 2161115141, 2149548032,
                    2149548033, 2149548034, 2155282435, 2155282436, 2155282437,
                    2149548032, 2149548033, 2149548034, 2155347971, 2155347972,
                    2155347973, 2149548032, 2149548033, 2149548034, 2155413507,
                    2155413508, 2155413509, 2149548032, 2149548033, 2149548034,
                    2161278979, 2161278980, 2161278981, 2149548032, 2149548033,
                    2149548034, 2161344515, 2161344516, 2161344517, 2149548032,
                    2149548033, 2149548034, 2161410051, 2161410052, 2161410053,
                    2149548032, 2149548033, 2149548034, 2161475587, 2161475588,
                    2161475589, 2149548032, 2149548033, 2149548034, 2161541123,
                    2161541124, 2161541125, 2149548032, 2149548033, 2149548034,
                    2161606659, 2161606660, 2161606661, 2149548032, 2149548033,
                    2149548034, 2161672195, 2161672196, 2161672197, 2149548032,
                    2149548033, 2149548034, 2161737731, 2161737732, 2161737733,
                    2149548032, 2149548033, 2149548034, 2161803267, 2161803268,
                    2161803269, 2149548032, 2149548033, 2149548034, 2161868803,
                    2161868804, 2161868805, 2149548032, 2149548033, 2149548034,
                    2161934339, 2161934340, 2161934341, 2149548032, 2149548033,
                    2149548034, 2161999875, 2161999876, 2161999877, 2149548032,
                    2149548033, 2149548034, 2162065411, 2162065412, 2162065413,
                    2160361498, 2147909659, 2162196518, 2160427074, 2149548032,
                    2149548033, 2149548034, 2149679107, 2149679108, 2149679109,
                    2155085830, 2149548032, 2149548033, 2149548034, 2154397699,
                    2154397700, 2149548032, 2149548033, 2149548034, 2154528771,
                    2149548032, 2149548033, 2149548034, 2154496003, 2149548032,
                    2149548033, 2149548034, 2154463235, 2149548032, 2149548033,
                    2149548034, 2154430467, 2154430468, 2149548032, 2149548033,
                    2149548034, 2154364931, 2154364932, 2149548032, 2149548033,
                    2149548034, 2154332163, 2154332164, 2149548032, 2149548033,
                    2149548034, 2154299395, 2154299396, 2149548032, 2149548033,
                    2149548034, 2154266627, 2154266628, 2149548032, 2149548033,
                    2149548034, 2154233859, 2154233860, 2149548032, 2149548033,
                    2149548034, 2162753539, 2162753540, 2162753541, 2149548032,
                    2149548033, 2149548034, 2162819075, 2162819076, 2162819077,
                    2149548032, 2149548033, 2149548034, 2155282435, 2155282436,
                    2155282437, 2149548032, 2149548033, 2149548034, 2155347971,
                    2155347972, 2155347973, 2149548032, 2149548033, 2149548034,
                    2155413507, 2155413508, 2155413509, 2149548032, 2149548033,
                    2149548034, 2162982915, 2162982916, 2162982917, 2149548032,
                    2149548033, 2149548034, 2163048451, 2163048452, 2163048453,
                    2149548032, 2149548033, 2149548034, 2163113987, 2163113988,
                    2163113989, 2149548032, 2149548033, 2149548034, 2163179523,
                    2163179524, 2163179525, 2149548032, 2149548033, 2149548034,
                    2163245059, 2163245060, 2163245061, 2149548032, 2149548033,
                    2149548034, 2163310595, 2163310596, 2163310597, 2149548032,
                    2149548033, 2149548034, 2163376131, 2163376132, 2163376133,
                    2149548032, 2149548033, 2149548034, 2163441667, 2163441668,
                    2163441669, 2149548032, 2149548033, 2149548034, 2163507203,
                    2163507204, 2163507205, 2149548032, 2149548033, 2149548034,
                    2163572739, 2163572740, 2163572741, 2149548032, 2149548033,
                    2149548034, 2163638275, 2163638276, 2163638277, 2149548032,
                    2149548033, 2149548034, 2163703811, 2163703812, 2163703813,
                    2149548032, 2149548033, 2149548034, 2163769347, 2163769348,
                    2163769349, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2156363782, 2156363783, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2156429318, 2156429319, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2156494854, 2156494855,
                    2149548032, 2149548033, 2149548034, 2149613571, 2149679108,
                    2149679109, 2156560390, 2156560391, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2156625926,
                    2156625927, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2156691462, 2156691463, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2156756998, 2156756999, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2156822534, 2156822535,
                    2149548032, 2149548033, 2149548034, 2149613571, 2149679108,
                    2149679109, 2156888070, 2156888071, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2156953606,
                    2156953607, 2149548032, 2149548033, 2149548034, 2154397699,
                    2154397700, 2149548032, 2149548033, 2149548034, 2154397699,
                    2154397700, 2149548032, 2149548033, 2149548034, 2154528771,
                    2149548032, 2149548033, 2149548034, 2154496003, 2149548032,
                    2149548033, 2149548034, 2154463235, 2149548032, 2149548033,
                    2149548034, 2154430467, 2154430468, 2149548032, 2149548033,
                    2149548034, 2154364931, 2154364932, 2149548032, 2149548033,
                    2149548034, 2154332163, 2154332164, 2149548032, 2149548033,
                    2149548034, 2154299395, 2154299396, 2149548032, 2149548033,
                    2149548034, 2154266627, 2154266628, 2149548032, 2149548033,
                    2149548034, 2154233859, 2154233860, 2149548032, 2149548033,
                    2149548034, 2154561539, 2154627076, 2154627077, 2164621318,
                    2164621319, 2164621320, 2149548032, 2149548033, 2149548034,
                    2164555779, 2164555780, 2164555781, 2155085830, 2149548032,
                    2149548033, 2149548034, 2164719619, 2164719620, 2164719621,
                    2149548032, 2149548033, 2149548034, 2164785155, 2164785156,
                    2164785157, 2149548032, 2149548033, 2149548034, 2155282435,
                    2155282436, 2155282437, 2149548032, 2149548033, 2149548034,
                    2155347971, 2155347972, 2155347973, 2149548032, 2149548033,
                    2149548034, 2155413507, 2155413508, 2155413509, 2149548032,
                    2149548033, 2149548034, 2164948995, 2164948996, 2164948997,
                    2149548032, 2149548033, 2149548034, 2165014531, 2165014532,
                    2165014533, 2149548032, 2149548033, 2149548034, 2165080067,
                    2165080068, 2165080069, 2149548032, 2149548033, 2149548034,
                    2165145603, 2165145604, 2165145605, 2149548032, 2149548033,
                    2149548034, 2165211139, 2165211140, 2165211141, 2149548032,
                    2149548033, 2149548034, 2165276675, 2165276676, 2165276677,
                    2149548032, 2149548033, 2149548034, 2165342211, 2165342212,
                    2165342213, 2149548032, 2149548033, 2149548034, 2165407747,
                    2165407748, 2165407749, 2149548032, 2149548033, 2149548034,
                    2165473283, 2165473284, 2165473285, 2149548032, 2149548033,
                    2149548034, 2165538819, 2165538820, 2165538821, 2149548032,
                    2149548033, 2149548034, 2165604355, 2165604356, 2165604357,
                    2149548032, 2149548033, 2149548034, 2165669891, 2165669892,
                    2165669893, 2149548032, 2149548033, 2149548034, 2165735427,
                    2165735428, 2165735429, 2147745817, 2147778619, 2165899324,
                    2147876890, 2147909659, 2166128653, 2174779406, 2166095884,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2172190730,
                    2172190731, 2166128653, 2172190734, 2172190735, 2172190736,
                    2172190738, 2172190739, 2172190740, 2172190742, 2150760473,
                    2150793248, 2150826017, 2150858786, 2150301733, 2150465576,
                    2150498345, 2172223537, 2173829170, 2151120948, 2172289077,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174353418,
                    2166128653, 2174353422, 2174353423, 2174353424, 2174353426,
                    2174353427, 2174353430, 2149548032, 2149548033, 2149548034,
                    2154528771, 2149548032, 2149548033, 2149548034, 2154496003,
                    2149548032, 2149548033, 2149548034, 2154463235, 2149548032,
                    2149548033, 2149548034, 2154430467, 2154430468, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2150006790, 2150006791, 2150006792, 2150137881, 2150170654,
                    2166456351, 2150268960, 2150301733, 2150465576, 2150498345,
                    2150531133, 2151612478, 2149548032, 2149548033, 2149548034,
                    2154397699, 2154397700, 2149548032, 2149548033, 2149548034,
                    2154364931, 2154364932, 2149548032, 2149548033, 2149548034,
                    2154332163, 2154332164, 2149548032, 2149548033, 2149548034,
                    2154299395, 2154299396, 2149548032, 2149548033, 2149548034,
                    2154266627, 2154266628, 2149548032, 2149548033, 2149548034,
                    2154233859, 2154233860, 2149548032, 2149548033, 2149548034,
                    2167111683, 2167111684, 2167111685, 2168324102, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2150006790, 2150006791, 2150006792, 2150137881, 2150170654,
                    2166751263, 2150268960, 2150301733, 2150465576, 2150498345,
                    2150531133, 2151612478, 2149548032, 2149548033, 2149548034,
                    2154397699, 2154397700, 2149548032, 2149548033, 2149548034,
                    2154528771, 2149548032, 2149548033, 2149548034, 2154496003,
                    2149548032, 2149548033, 2149548034, 2154463235, 2149548032,
                    2149548033, 2149548034, 2154430467, 2154430468, 2149548032,
                    2149548033, 2149548034, 2154364931, 2154364932, 2149548032,
                    2149548033, 2149548034, 2154332163, 2154332164, 2149548032,
                    2149548033, 2149548034, 2154299395, 2154299396, 2149548032,
                    2149548033, 2149548034, 2154266627, 2154266628, 2149548032,
                    2149548033, 2149548034, 2154233859, 2154233860, 2149548032,
                    2149548033, 2149548034, 2154561539, 2154627076, 2154627077,
                    2167177222, 2167177223, 2167177224, 2149548032, 2149548033,
                    2149548034, 2167111683, 2167111684, 2167111685, 2155085830,
                    2149548032, 2149548033, 2149548034, 2167275523, 2167275524,
                    2167275525, 2149548032, 2149548033, 2149548034, 2167341059,
                    2167341060, 2167341061, 2149548032, 2149548033, 2149548034,
                    2155282435, 2155282436, 2155282437, 2149548032, 2149548033,
                    2149548034, 2155347971, 2155347972, 2155347973, 2149548032,
                    2149548033, 2149548034, 2155413507, 2155413508, 2155413509,
                    2149548032, 2149548033, 2149548034, 2167504899, 2167504900,
                    2167504901, 2149548032, 2149548033, 2149548034, 2167570435,
                    2167570436, 2167570437, 2149548032, 2149548033, 2149548034,
                    2167635971, 2167635972, 2167635973, 2149548032, 2149548033,
                    2149548034, 2167701507, 2167701508, 2167701509, 2149548032,
                    2149548033, 2149548034, 2167767043, 2167767044, 2167767045,
                    2149548032, 2149548033, 2149548034, 2167832579, 2167832580,
                    2167832581, 2149548032, 2149548033, 2149548034, 2167898115,
                    2167898116, 2167898117, 2149548032, 2149548033, 2149548034,
                    2167963651, 2167963652, 2167963653, 2149548032, 2149548033,
                    2149548034, 2168029187, 2168029188, 2168029189, 2149548032,
                    2149548033, 2149548034, 2168094723, 2168094724, 2168094725,
                    2149548032, 2149548033, 2149548034, 2168160259, 2168160260,
                    2168160261, 2149548032, 2149548033, 2149548034, 2168225795,
                    2168225796, 2168225797, 2149548032, 2149548033, 2149548034,
                    2168291331, 2168291332, 2168291333, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174320650, 2166128653, 2174320654,
                    2174320655, 2174320656, 2174320658, 2174320659, 2174320662,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174287882,
                    2166128653, 2174287886, 2174287887, 2174287888, 2174287890,
                    2174287891, 2174287894, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2168520710, 2168520711,
                    2168520712, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2174713866, 2166128653, 2174713870, 2174713871, 2174713872,
                    2174713874, 2174713875, 2174713878, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174353418, 2166128653, 2174353422,
                    2174353423, 2174353424, 2174353426, 2174353427, 2174353430,
                    2149548032, 2149548033, 2149548034, 2167111683, 2167111684,
                    2167111685, 2168684550, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2170978310, 2170978311,
                    2170978312, 2174320650, 2166128653, 2174320654, 2174320655,
                    2174320656, 2174320658, 2174320659, 2174320662, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2174287882, 2166128653,
                    2174287886, 2174287887, 2174287888, 2174287890, 2174287891,
                    2174287894, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2168881158, 2168881159, 2168881160,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174648330,
                    2166128653, 2174648334, 2174648335, 2174648336, 2174648338,
                    2174648339, 2174648342, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2169012230, 2169012231,
                    2169012232, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2173960202, 2166128653, 2173960206, 2173960207, 2173960208,
                    2173960210, 2173960211, 2173960214, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2169143302,
                    2169143303, 2169143304, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2170978310, 2170978311,
                    2170978312, 2173927434, 2166128653, 2173927438, 2173927439,
                    2173927440, 2173927442, 2173927443, 2173927446, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2171830282, 2166128653,
                    2171830286, 2171830287, 2171830288, 2171830290, 2171830291,
                    2171830294, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2174353418, 2166128653, 2174353422, 2174353423, 2174353424,
                    2174353426, 2174353427, 2174353430, 2149548032, 2149548033,
                    2149548034, 2167111683, 2167111684, 2167111685, 2169339910,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174320650,
                    2166128653, 2174320654, 2174320655, 2174320656, 2174320658,
                    2174320659, 2174320662, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2170978310, 2170978311,
                    2170978312, 2174287882, 2166128653, 2174287886, 2174287887,
                    2174287888, 2174287890, 2174287891, 2174287894, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2169536518, 2169536519, 2169536520, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174386186, 2166128653, 2174386190,
                    2174386191, 2174386192, 2174386194, 2174386195, 2174386198,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174353418,
                    2166128653, 2174353422, 2174353423, 2174353424, 2174353426,
                    2174353427, 2174353430, 2149548032, 2149548033, 2149548034,
                    2167111683, 2167111684, 2167111685, 2169700358, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2174320650, 2166128653,
                    2174320654, 2174320655, 2174320656, 2174320658, 2174320659,
                    2174320662, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2174287882, 2166128653, 2174287886, 2174287887, 2174287888,
                    2174287890, 2174287891, 2174287894, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2169896966,
                    2169896967, 2169896968, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2170978310, 2170978311,
                    2170978312, 2174189578, 2166128653, 2174189582, 2174189583,
                    2174189584, 2174189586, 2174189587, 2174189590, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2170028038, 2170028039, 2170028040, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2173960202, 2166128653, 2173960206,
                    2173960207, 2173960208, 2173960210, 2173960211, 2173960214,
                    2149548032, 2149548033, 2149548034, 2149613571, 2149679108,
                    2149679109, 2170159110, 2170159111, 2170159112, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2173927434, 2166128653,
                    2173927438, 2173927439, 2173927440, 2173927442, 2173927443,
                    2173927446, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2170290182, 2170290183, 2170290184,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2173960202,
                    2166128653, 2173960206, 2173960207, 2173960208, 2173960210,
                    2173960211, 2173960214, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2170421254, 2170421255,
                    2170421256, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2173927434, 2166128653, 2173927438, 2173927439, 2173927440,
                    2173927442, 2173927443, 2173927446, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2171076623, 2171076625, 2171076628,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150301733,
                    2150465576, 2150498345, 2151120948, 2172289077, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2156298246, 2156298247, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2156363782, 2156363783,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2156429318, 2156429319, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2156494854,
                    2156494855, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2156560390, 2156560391, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2156625926, 2156625927, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2156691462, 2156691463,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2156756998, 2156756999, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2156822534,
                    2156822535, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2156888070, 2156888071, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2156953606, 2156953607, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2150105094, 2150105095,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2171109391,
                    2149548032, 2149548033, 2149548034, 2149613571, 2149679108,
                    2149679109, 2171142150, 2171142151, 2171142152, 2171174963,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2173894666,
                    2166128653, 2173894670, 2173894671, 2173894672, 2173894674,
                    2173894675, 2173894678, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2171469830, 2171469831,
                    2171469832, 2171502643, 2149548032, 2149548033, 2149548034,
                    2149613571, 2149679108, 2149679109, 2171633670, 2171633671,
                    2171633672, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2173960202, 2166128653, 2173960206, 2173960207, 2173960208,
                    2173960210, 2173960211, 2173960214, 2149548032, 2149548033,
                    2149548034, 2149613571, 2149679108, 2149679109, 2171764742,
                    2171764743, 2171764744, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2170978310, 2170978311,
                    2170978312, 2173927434, 2166128653, 2173927438, 2173927439,
                    2173927440, 2173927442, 2173927443, 2173927446, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2171895814, 2171895815, 2171895816, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2172059663, 2172059665, 2172059668,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150301733,
                    2150465576, 2150498345, 2151120948, 2172289077, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2172092431, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2171142150, 2171142151, 2171142152, 2172125235, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2173894666, 2166128653,
                    2173894670, 2173894671, 2173894672, 2173894674, 2173894675,
                    2173894678, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2172256266, 2172256267, 2166128653, 2172256270, 2172256271,
                    2172256272, 2172256274, 2172256275, 2172256276, 2172256278,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150301733,
                    2150465576, 2150498345, 2151120948, 2172289077, 2172387354,
                    2147909659, 2173599787, 2173632566, 2173730871, 2173763640,
                    2147745817, 2147778619, 2172354620, 2147876890, 2147909659,
                    2173534284, 2173567053, 2149548032, 2149548033, 2149548034,
                    2170585091, 2160885764, 2160885765, 2173501446, 2173501447,
                    2173501449, 2149548032, 2149548033, 2149548034, 2172878851,
                    2164555780, 2164555781, 2173272070, 2173272071, 2173272073,
                    2173304878, 2173403183, 2149548032, 2149548033, 2149548034,
                    2154528771, 2149548032, 2149548033, 2149548034, 2154496003,
                    2149548032, 2149548033, 2149548034, 2154463235, 2149548032,
                    2149548033, 2149548034, 2154430467, 2154430468, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2150006790, 2150006791, 2150006792, 2150137881, 2150170654,
                    2172649503, 2150268960, 2150301733, 2150465576, 2150498345,
                    2150531133, 2151612478, 2149548032, 2149548033, 2149548034,
                    2154397699, 2154397700, 2149548032, 2149548033, 2149548034,
                    2154364931, 2154364932, 2149548032, 2149548033, 2149548034,
                    2154332163, 2154332164, 2149548032, 2149548033, 2149548034,
                    2154299395, 2154299396, 2149548032, 2149548033, 2149548034,
                    2154266627, 2154266628, 2149548032, 2149548033, 2149548034,
                    2154233859, 2154233860, 2149548032, 2149548033, 2149548034,
                    2172878851, 2164555780, 2164555781, 2156298246, 2156298247,
                    2149548032, 2149548033, 2149548034, 2172878851, 2164555780,
                    2164555781, 2156363782, 2156363783, 2149548032, 2149548033,
                    2149548034, 2172878851, 2164555780, 2164555781, 2156429318,
                    2156429319, 2149548032, 2149548033, 2149548034, 2172878851,
                    2164555780, 2164555781, 2156494854, 2156494855, 2149548032,
                    2149548033, 2149548034, 2172878851, 2164555780, 2164555781,
                    2156560390, 2156560391, 2149548032, 2149548033, 2149548034,
                    2172878851, 2164555780, 2164555781, 2156625926, 2156625927,
                    2149548032, 2149548033, 2149548034, 2172878851, 2164555780,
                    2164555781, 2156691462, 2156691463, 2149548032, 2149548033,
                    2149548034, 2172878851, 2164555780, 2164555781, 2156756998,
                    2156756999, 2149548032, 2149548033, 2149548034, 2172878851,
                    2164555780, 2164555781, 2156822534, 2156822535, 2149548032,
                    2149548033, 2149548034, 2172878851, 2164555780, 2164555781,
                    2156888070, 2156888071, 2149548032, 2149548033, 2149548034,
                    2172878851, 2164555780, 2164555781, 2156953606, 2156953607,
                    2149548032, 2149548033, 2149548034, 2172878851, 2164555780,
                    2164555781, 2173370374, 2173370375, 2173370377, 2173435952,
                    2172387354, 2147909659, 2173698091, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174058511, 2174058513, 2174058516,
                    2150760473, 2150793248, 2150826017, 2150858786, 2150301733,
                    2150465576, 2150498345, 2151120948, 2172289077, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2174091279, 2149548032,
                    2149548033, 2149548034, 2149613571, 2149679108, 2149679109,
                    2171142150, 2171142151, 2171142152, 2174124083, 2149548032,
                    2149548033, 2149548034, 2170585091, 2160885764, 2160885765,
                    2170978310, 2170978311, 2170978312, 2173894666, 2166128653,
                    2173894670, 2173894671, 2173894672, 2173894674, 2173894675,
                    2173894678, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2174255114, 2166128653, 2174255118, 2174255119, 2174255120,
                    2174255122, 2174255123, 2174255126, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174255114, 2166128653, 2174255118,
                    2174255119, 2174255120, 2174255122, 2174255123, 2174255126,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174517263,
                    2174517265, 2174517268, 2150760473, 2150793248, 2150826017,
                    2150858786, 2150301733, 2150465576, 2150498345, 2151120948,
                    2172289077, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2174550031, 2149548032, 2149548033, 2149548034, 2149613571,
                    2149679108, 2149679109, 2171142150, 2171142151, 2171142152,
                    2174582835, 2149548032, 2149548033, 2149548034, 2170585091,
                    2160885764, 2160885765, 2170978310, 2170978311, 2170978312,
                    2173894666, 2166128653, 2173894670, 2173894671, 2173894672,
                    2173894674, 2173894675, 2173894678, 2149548032, 2149548033,
                    2149548034, 2170585091, 2160885764, 2160885765, 2170978310,
                    2170978311, 2170978312, 2174255114, 2166128653, 2174255118,
                    2174255119, 2174255120, 2174255122, 2174255123, 2174255126,
                    2149548032, 2149548033, 2149548034, 2170585091, 2160885764,
                    2160885765, 2170978310, 2170978311, 2170978312, 2174255114,
                    2166128653, 2174255118, 2174255119, 2174255120, 2174255122,
                    2174255123, 2174255126, 2174910490, 2147909659, 2173599787,
                    2173632566, 2173730871, 2173763640, 2147745817, 2147778619,
                    2174877756, 2147876890, 2147909659, 2166128653, 2174943246,
                    2173534284, 2173567053, 2175008788, 2175008789, 2175008791,
                    2150760473, 2166030362, 2147909659, 2150793248, 2150826017,
                    2150858786, 2150301733, 2150465576, 2150498345, 2151120948,
                    2174812213,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 17, 17, 19, 19, 22, 22, 22, 22, 23, 23, 25, 25, 25, 38, 38, 38,
                    38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 38, 39,
                    39, 39, 42, 44, 51, 51, 69, 69, 87, 87, 87, 87, 87, 87, 87, 87, 87,
                    91, 100, 104, 108, 126, 131, 149, 154, 159, 164, 169, 174, 174, 184,
                    184, 192, 192, 201, 219, 219, 219, 220, 220, 221, 221, 221, 221, 221,
                    229, 229, 229, 229, 229, 234, 234, 235, 235, 235, 246, 246, 246, 246,
                    252, 252, 258, 258, 258, 261, 263, 263, 263, 263, 263, 263, 263, 263,
                    272, 272, 272, 272, 279, 279, 283, 300, 300, 300, 307, 325, 325, 330,
                    334, 338, 342, 342, 342, 345, 360, 363, 365, 365, 365, 378, 378, 378,
                    378, 378, 388, 388, 388, 388, 388, 395, 395, 400, 405, 410, 415, 420,
                    425, 425, 425, 433, 433, 433, 433, 442, 460, 460, 465, 469, 473, 477,
                    482, 487, 492, 497, 502, 507, 511, 515, 519, 524, 542, 542, 547, 552,
                    557, 562, 567, 572, 572, 580, 580, 589, 593, 597, 601, 606, 624, 624,
                    629, 634, 639, 644, 649, 654, 654, 654, 662, 662, 662, 662, 662, 662,
                    662, 662, 662, 662, 662, 662, 662, 662, 662, 662, 662, 662, 670, 670,
                    679, 679, 687, 694, 698, 702, 706, 711, 716, 721, 726, 731, 736, 736,
                    742, 742, 748, 748, 754, 754, 760, 760, 766, 766, 772, 772, 778, 778,
                    784, 784, 790, 790, 796, 796, 802, 802, 808, 808, 814, 814, 820, 820,
                    826, 826, 832, 832, 838, 838, 844, 844, 844, 852, 852, 860, 860, 868,
                    868, 876, 876, 884, 884, 892, 892, 900, 900, 908, 908, 916, 916, 924,
                    924, 924, 931, 937, 937, 943, 943, 949, 955, 961, 967, 967, 973, 973,
                    979, 979, 985, 985, 991, 991, 997, 997, 1003, 1003, 1009, 1009, 1015,
                    1015, 1021, 1021, 1027, 1027, 1033, 1033, 1039, 1039, 1047, 1055,
                    1063, 1071, 1079, 1087, 1095, 1103, 1111, 1119, 1119, 1128, 1128,
                    1135, 1141, 1141, 1147, 1147, 1153, 1159, 1165, 1171, 1171, 1177,
                    1177, 1183, 1183, 1189, 1189, 1195, 1195, 1201, 1201, 1207, 1207,
                    1213, 1213, 1219, 1219, 1225, 1225, 1231, 1231, 1237, 1237, 1243,
                    1243, 1243, 1243, 1243, 1243, 1243, 1243, 1243, 1243, 1243, 1243,
                    1243, 1246, 1250, 1253, 1257, 1264, 1264, 1264, 1264, 1264, 1264,
                    1264, 1264, 1264, 1271, 1289, 1289, 1294, 1298, 1302, 1306, 1311,
                    1316, 1321, 1326, 1331, 1336, 1336, 1345, 1345, 1352, 1358, 1358,
                    1364, 1364, 1370, 1376, 1382, 1388, 1388, 1394, 1394, 1400, 1400,
                    1406, 1406, 1412, 1412, 1418, 1418, 1424, 1424, 1430, 1430, 1436,
                    1436, 1442, 1442, 1448, 1448, 1454, 1454, 1460, 1460, 1460, 1460,
                    1464, 1464, 1464, 1464, 1464, 1471, 1471, 1476, 1480, 1484, 1488,
                    1493, 1498, 1503, 1508, 1513, 1518, 1524, 1524, 1530, 1530, 1536,
                    1542, 1548, 1554, 1554, 1560, 1560, 1566, 1566, 1572, 1572, 1578,
                    1578, 1584, 1584, 1590, 1590, 1596, 1596, 1602, 1602, 1608, 1608,
                    1614, 1614, 1620, 1620, 1626, 1626, 1634, 1642, 1650, 1658, 1666,
                    1674, 1682, 1690, 1698, 1706, 1706, 1711, 1711, 1716, 1720, 1724,
                    1728, 1733, 1738, 1743, 1748, 1753, 1758, 1758, 1767, 1767, 1774,
                    1780, 1780, 1786, 1786, 1792, 1798, 1804, 1810, 1810, 1816, 1816,
                    1822, 1822, 1828, 1828, 1834, 1834, 1840, 1840, 1846, 1846, 1852,
                    1852, 1858, 1858, 1864, 1864, 1870, 1870, 1876, 1876, 1882, 1882,
                    1882, 1882, 1882, 1885, 1887, 1887, 1887, 1887, 1889, 1890, 1890,
                    1920, 1920, 1937, 1937, 1937, 1941, 1945, 1949, 1954, 1972, 1972,
                    1977, 1982, 1987, 1992, 1997, 2002, 2009, 2027, 2027, 2032, 2036,
                    2040, 2044, 2049, 2054, 2059, 2064, 2069, 2074, 2074, 2083, 2083,
                    2090, 2096, 2096, 2102, 2102, 2108, 2114, 2120, 2126, 2126, 2132,
                    2132, 2138, 2138, 2144, 2144, 2150, 2150, 2156, 2156, 2162, 2162,
                    2168, 2168, 2174, 2174, 2180, 2180, 2186, 2186, 2192, 2192, 2198,
                    2198, 2198, 2215, 2215, 2232, 2232, 2241, 2241, 2258, 2258, 2275,
                    2282, 2282, 2299, 2299, 2316, 2316, 2325, 2325, 2342, 2342, 2351,
                    2351, 2368, 2368, 2377, 2377, 2394, 2411, 2411, 2428, 2435, 2435,
                    2452, 2452, 2469, 2469, 2478, 2478, 2495, 2495, 2512, 2519, 2519,
                    2536, 2536, 2553, 2553, 2562, 2562, 2579, 2579, 2588, 2588, 2605,
                    2605, 2614, 2614, 2631, 2631, 2640, 2640, 2657, 2657, 2666, 2666,
                    2683, 2683, 2704, 2704, 2704, 2712, 2720, 2728, 2736, 2744, 2752,
                    2760, 2768, 2776, 2784, 2792, 2792, 2800, 2800, 2810, 2820, 2820,
                    2820, 2837, 2837, 2837, 2837, 2837, 2837, 2837, 2847, 2847, 2847,
                    2847, 2847, 2856, 2856, 2873, 2873, 2882, 2882, 2899, 2899, 2908,
                    2908, 2908, 2908, 2908, 2929, 2939, 2949, 2949, 2966, 2966, 2994,
                    2994, 3000, 3003, 3005, 3007, 3016, 3027, 3031, 3035, 3039, 3044,
                    3062, 3062, 3067, 3072, 3077, 3082, 3087, 3092, 3092, 3100, 3108,
                    3116, 3124, 3132, 3140, 3148, 3156, 3164, 3172, 3180, 3180, 3180,
                    3189, 3189, 3190, 3190, 3190, 3190, 3190, 3190, 3190, 3190, 3193,
                    3193, 3193, 3193, 3193, 3193, 3193, 3193, 3193, 3193, 3193, 3214,
                    3224, 3234, 3234, 3251, 3251, 3268, 3268, 3268, 3268, 3268, 3268,
                    3285, 3285, 3306, 3316, 3326, 3326, 3343, 3343, 3360, 3360, 3377,
                    3377, 3383, 3386, 3388, 3392, 3392, 3406, 3406, 3406,
                ];
                static REDUCE_DATA: &[u32] = &[
                    89, 1, 189, 0, 1, 136, 1, 2, 106, 136, 11, 1, 106, 13, 1, 106, 16, 1,
                    136, 30, 1, 136, 68, 1, 136, 69, 1, 136, 70, 1, 136, 71, 1, 136, 72,
                    1, 136, 73, 1, 136, 74, 1, 136, 75, 1, 136, 76, 1, 136, 77, 1, 136,
                    78, 1, 136, 79, 1, 136, 80, 1, 136, 81, 1, 136, 82, 1, 136, 83, 1,
                    136, 84, 1, 136, 85, 1, 136, 86, 1, 136, 1, 1, 106, 2, 1, 106, 11, 1,
                    106, 13, 1, 106, 15, 1, 106, 16, 1, 106, 19, 1, 106, 45, 1, 106, 0,
                    1, 193, 1, 1, 193, 30, 1, 193, 0, 1, 102, 1, 1, 102, 2, 1, 102, 11,
                    1, 102, 15, 1, 102, 16, 1, 102, 19, 1, 102, 30, 1, 102, 68, 1, 102,
                    69, 1, 102, 70, 1, 102, 71, 1, 102, 72, 1, 102, 73, 1, 102, 74, 1,
                    102, 75, 1, 102, 76, 1, 102, 77, 1, 102, 78, 1, 102, 79, 1, 102, 80,
                    1, 102, 81, 1, 102, 82, 1, 102, 83, 1, 102, 84, 1, 102, 85, 1, 102,
                    86, 1, 102, 0, 1, 103, 1, 1, 103, 2, 1, 103, 11, 1, 103, 15, 1, 103,
                    16, 1, 103, 19, 1, 103, 30, 1, 103, 68, 1, 103, 69, 1, 103, 70, 1,
                    103, 71, 1, 103, 72, 1, 103, 73, 1, 103, 74, 1, 103, 75, 1, 103, 76,
                    1, 103, 77, 1, 103, 78, 1, 103, 79, 1, 103, 80, 1, 103, 81, 1, 103,
                    82, 1, 103, 83, 1, 103, 84, 1, 103, 85, 1, 103, 86, 1, 103, 0, 1,
                    190, 1, 1, 190, 2, 1, 190, 11, 1, 190, 15, 1, 190, 30, 1, 190, 73, 1,
                    190, 74, 1, 190, 0, 1, 192, 1, 1, 192, 2, 1, 192, 11, 1, 192, 15, 1,
                    192, 30, 1, 192, 0, 1, 191, 1, 1, 191, 2, 1, 191, 11, 1, 191, 15, 1,
                    191, 30, 1, 191, 73, 1, 191, 74, 1, 191, 2, 1, 105, 13, 1, 105, 15,
                    1, 105, 16, 1, 105, 19, 1, 105, 45, 1, 105, 2, 1, 104, 13, 1, 104,
                    15, 1, 104, 16, 1, 104, 19, 1, 104, 45, 1, 104, 0, 1, 136, 1, 1, 136,
                    2, 1, 136, 11, 1, 136, 15, 1, 136, 16, 1, 136, 19, 1, 136, 30, 1,
                    136, 68, 1, 136, 69, 1, 136, 70, 1, 136, 71, 1, 136, 72, 1, 136, 73,
                    1, 136, 74, 1, 136, 75, 1, 136, 76, 1, 136, 77, 1, 136, 78, 1, 136,
                    79, 1, 136, 80, 1, 136, 81, 1, 136, 82, 1, 136, 83, 1, 136, 84, 1,
                    136, 85, 1, 136, 86, 1, 136, 1, 1, 111, 2, 1, 111, 11, 1, 111, 13, 1,
                    111, 15, 1, 111, 16, 1, 111, 19, 1, 111, 45, 1, 111, 0, 1, 139, 1, 1,
                    139, 2, 1, 139, 11, 1, 139, 15, 1, 139, 16, 1, 139, 30, 1, 139, 68,
                    1, 139, 69, 1, 139, 70, 1, 139, 71, 1, 139, 72, 1, 139, 73, 1, 139,
                    74, 1, 139, 75, 1, 139, 76, 1, 139, 77, 1, 139, 78, 1, 139, 79, 1,
                    139, 80, 1, 139, 81, 1, 139, 82, 1, 139, 83, 1, 139, 84, 1, 139, 85,
                    1, 139, 86, 1, 139, 0, 1, 140, 1, 1, 140, 2, 1, 140, 11, 1, 140, 15,
                    1, 140, 16, 1, 140, 30, 1, 140, 68, 1, 140, 69, 1, 140, 70, 1, 140,
                    71, 1, 140, 72, 1, 140, 73, 1, 140, 74, 1, 140, 75, 1, 140, 76, 1,
                    140, 77, 1, 140, 78, 1, 140, 79, 1, 140, 80, 1, 140, 81, 1, 140, 82,
                    1, 140, 83, 1, 140, 84, 1, 140, 85, 1, 140, 86, 1, 140, 0, 1, 141, 1,
                    1, 141, 2, 1, 141, 11, 1, 141, 15, 1, 141, 16, 1, 141, 30, 1, 141,
                    68, 1, 141, 69, 1, 141, 70, 1, 141, 71, 1, 141, 72, 1, 141, 73, 1,
                    141, 74, 1, 141, 75, 1, 141, 76, 1, 141, 77, 1, 141, 78, 1, 141, 79,
                    1, 141, 80, 1, 141, 81, 1, 141, 82, 1, 141, 83, 1, 141, 84, 1, 141,
                    85, 1, 141, 86, 1, 141, 0, 1, 142, 1, 1, 142, 2, 1, 142, 11, 1, 142,
                    15, 1, 142, 16, 1, 142, 30, 1, 142, 68, 1, 142, 69, 1, 142, 70, 1,
                    142, 71, 1, 142, 72, 1, 142, 73, 1, 142, 74, 1, 142, 75, 1, 142, 76,
                    1, 142, 77, 1, 142, 78, 1, 142, 79, 1, 142, 80, 1, 142, 81, 1, 142,
                    82, 1, 142, 83, 1, 142, 84, 1, 142, 85, 1, 142, 86, 1, 142, 0, 1,
                    143, 1, 1, 143, 2, 1, 143, 11, 1, 143, 15, 1, 143, 16, 1, 143, 30, 1,
                    143, 68, 1, 143, 69, 1, 143, 70, 1, 143, 71, 1, 143, 72, 1, 143, 73,
                    1, 143, 74, 1, 143, 75, 1, 143, 76, 1, 143, 77, 1, 143, 78, 1, 143,
                    79, 1, 143, 80, 1, 143, 81, 1, 143, 82, 1, 143, 83, 1, 143, 84, 1,
                    143, 85, 1, 143, 86, 1, 143, 0, 1, 127, 1, 1, 127, 2, 1, 127, 11, 1,
                    127, 15, 1, 127, 16, 1, 127, 19, 1, 127, 30, 1, 127, 68, 1, 127, 69,
                    1, 127, 70, 1, 127, 71, 1, 127, 72, 1, 127, 73, 1, 127, 74, 1, 127,
                    75, 1, 127, 76, 1, 127, 77, 1, 127, 78, 1, 127, 79, 1, 127, 80, 1,
                    127, 81, 1, 127, 82, 1, 127, 83, 1, 127, 84, 1, 127, 85, 1, 127, 86,
                    1, 127, 0, 1, 128, 1, 1, 128, 2, 1, 128, 11, 1, 128, 15, 1, 128, 16,
                    1, 128, 19, 1, 128, 30, 1, 128, 68, 1, 128, 69, 1, 128, 70, 1, 128,
                    71, 1, 128, 72, 1, 128, 73, 1, 128, 74, 1, 128, 75, 1, 128, 76, 1,
                    128, 77, 1, 128, 78, 1, 128, 79, 1, 128, 80, 1, 128, 81, 1, 128, 82,
                    1, 128, 83, 1, 128, 84, 1, 128, 85, 1, 128, 86, 1, 128, 0, 1, 129, 1,
                    1, 129, 2, 1, 129, 11, 1, 129, 15, 1, 129, 16, 1, 129, 19, 1, 129,
                    30, 1, 129, 68, 1, 129, 69, 1, 129, 70, 1, 129, 71, 1, 129, 72, 1,
                    129, 73, 1, 129, 74, 1, 129, 75, 1, 129, 76, 1, 129, 77, 1, 129, 78,
                    1, 129, 79, 1, 129, 80, 1, 129, 81, 1, 129, 82, 1, 129, 83, 1, 129,
                    84, 1, 129, 85, 1, 129, 86, 1, 129, 0, 1, 130, 1, 1, 130, 2, 1, 130,
                    11, 1, 130, 15, 1, 130, 16, 1, 130, 19, 1, 130, 30, 1, 130, 68, 1,
                    130, 69, 1, 130, 70, 1, 130, 71, 1, 130, 72, 1, 130, 73, 1, 130, 74,
                    1, 130, 75, 1, 130, 76, 1, 130, 77, 1, 130, 78, 1, 130, 79, 1, 130,
                    80, 1, 130, 81, 1, 130, 82, 1, 130, 83, 1, 130, 84, 1, 130, 85, 1,
                    130, 86, 1, 130, 0, 1, 131, 1, 1, 131, 2, 1, 131, 11, 1, 131, 15, 1,
                    131, 16, 1, 131, 19, 1, 131, 30, 1, 131, 68, 1, 131, 69, 1, 131, 70,
                    1, 131, 71, 1, 131, 72, 1, 131, 73, 1, 131, 74, 1, 131, 75, 1, 131,
                    76, 1, 131, 77, 1, 131, 78, 1, 131, 79, 1, 131, 80, 1, 131, 81, 1,
                    131, 82, 1, 131, 83, 1, 131, 84, 1, 131, 85, 1, 131, 86, 1, 131, 0,
                    1, 132, 1, 1, 132, 2, 1, 132, 11, 1, 132, 15, 1, 132, 16, 1, 132, 19,
                    1, 132, 30, 1, 132, 68, 1, 132, 69, 1, 132, 70, 1, 132, 71, 1, 132,
                    72, 1, 132, 73, 1, 132, 74, 1, 132, 75, 1, 132, 76, 1, 132, 77, 1,
                    132, 78, 1, 132, 79, 1, 132, 80, 1, 132, 81, 1, 132, 82, 1, 132, 83,
                    1, 132, 84, 1, 132, 85, 1, 132, 86, 1, 132, 0, 1, 133, 1, 1, 133, 2,
                    1, 133, 11, 1, 133, 15, 1, 133, 16, 1, 133, 19, 1, 133, 30, 1, 133,
                    68, 1, 133, 69, 1, 133, 70, 1, 133, 71, 1, 133, 72, 1, 133, 73, 1,
                    133, 74, 1, 133, 75, 1, 133, 76, 1, 133, 77, 1, 133, 78, 1, 133, 79,
                    1, 133, 80, 1, 133, 81, 1, 133, 82, 1, 133, 83, 1, 133, 84, 1, 133,
                    85, 1, 133, 86, 1, 133, 0, 1, 134, 1, 1, 134, 2, 1, 134, 11, 1, 134,
                    15, 1, 134, 16, 1, 134, 19, 1, 134, 30, 1, 134, 68, 1, 134, 69, 1,
                    134, 70, 1, 134, 71, 1, 134, 72, 1, 134, 73, 1, 134, 74, 1, 134, 75,
                    1, 134, 76, 1, 134, 77, 1, 134, 78, 1, 134, 79, 1, 134, 80, 1, 134,
                    81, 1, 134, 82, 1, 134, 83, 1, 134, 84, 1, 134, 85, 1, 134, 86, 1,
                    134, 0, 1, 135, 1, 1, 135, 2, 1, 135, 11, 1, 135, 15, 1, 135, 16, 1,
                    135, 19, 1, 135, 30, 1, 135, 68, 1, 135, 69, 1, 135, 70, 1, 135, 71,
                    1, 135, 72, 1, 135, 73, 1, 135, 74, 1, 135, 75, 1, 135, 76, 1, 135,
                    77, 1, 135, 78, 1, 135, 79, 1, 135, 80, 1, 135, 81, 1, 135, 82, 1,
                    135, 83, 1, 135, 84, 1, 135, 85, 1, 135, 86, 1, 135, 0, 1, 152, 13,
                    1, 152, 0, 1, 153, 13, 1, 153, 13, 1, 208, 0, 1, 160, 1, 1, 160, 2,
                    1, 160, 11, 1, 160, 13, 1, 207, 15, 1, 160, 16, 1, 160, 19, 1, 160,
                    30, 1, 160, 68, 1, 160, 69, 1, 160, 70, 1, 160, 71, 1, 160, 72, 1,
                    160, 73, 1, 160, 74, 1, 160, 75, 1, 160, 76, 1, 160, 77, 1, 160, 78,
                    1, 160, 79, 1, 160, 80, 1, 160, 81, 1, 160, 82, 1, 160, 83, 1, 160,
                    84, 1, 160, 85, 1, 160, 86, 1, 160, 14, 1, 218, 15, 1, 218, 1, 1, 7,
                    2, 1, 7, 11, 1, 7, 12, 1, 7, 14, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1, 7,
                    19, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7,
                    29, 1, 7, 30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7,
                    36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7,
                    43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7,
                    50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 0, 1,
                    136, 1, 2, 7, 136, 2, 2, 7, 136, 11, 2, 7, 136, 15, 1, 7, 18, 1, 7,
                    20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7,
                    30, 2, 7, 136, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36,
                    1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43,
                    1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50,
                    1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 73, 1, 136,
                    74, 1, 136, 75, 1, 136, 76, 1, 136, 77, 1, 136, 78, 1, 136, 79, 1,
                    136, 80, 1, 136, 81, 1, 136, 82, 1, 136, 83, 1, 136, 84, 1, 136, 85,
                    1, 136, 86, 1, 136, 1, 1, 9, 2, 1, 9, 11, 1, 9, 12, 1, 9, 14, 1, 9,
                    15, 1, 9, 16, 1, 9, 18, 1, 9, 19, 1, 9, 20, 1, 9, 21, 1, 9, 22, 1, 9,
                    23, 1, 9, 25, 1, 9, 28, 1, 9, 29, 1, 9, 30, 1, 9, 31, 1, 9, 32, 1, 9,
                    33, 1, 9, 34, 1, 9, 35, 1, 9, 36, 1, 9, 37, 1, 9, 38, 1, 9, 39, 1, 9,
                    40, 1, 9, 41, 1, 9, 42, 1, 9, 43, 1, 9, 44, 1, 9, 45, 1, 9, 46, 1, 9,
                    47, 1, 9, 48, 1, 9, 49, 1, 9, 50, 1, 9, 51, 1, 9, 52, 1, 9, 53, 1, 9,
                    54, 1, 9, 55, 1, 9, 1, 1, 0, 2, 1, 0, 11, 1, 0, 12, 1, 0, 14, 1, 0,
                    15, 1, 0, 16, 1, 0, 18, 1, 0, 19, 1, 0, 20, 1, 0, 21, 1, 0, 22, 1, 0,
                    23, 1, 0, 25, 1, 0, 28, 1, 0, 29, 1, 0, 30, 1, 0, 31, 1, 0, 32, 1, 0,
                    33, 1, 0, 34, 1, 0, 35, 1, 0, 36, 1, 0, 37, 1, 0, 38, 1, 0, 39, 1, 0,
                    40, 1, 0, 41, 1, 0, 42, 1, 0, 43, 1, 0, 44, 1, 0, 45, 1, 0, 46, 1, 0,
                    47, 1, 0, 48, 1, 0, 49, 1, 0, 50, 1, 0, 51, 1, 0, 52, 1, 0, 53, 1, 0,
                    54, 1, 0, 55, 1, 0, 1, 1, 1, 2, 1, 1, 11, 1, 1, 12, 1, 1, 14, 1, 1,
                    15, 1, 1, 16, 1, 1, 18, 1, 1, 19, 1, 1, 20, 1, 1, 21, 1, 1, 22, 1, 1,
                    23, 1, 1, 25, 1, 1, 28, 1, 1, 29, 1, 1, 30, 1, 1, 31, 1, 1, 32, 1, 1,
                    33, 1, 1, 34, 1, 1, 35, 1, 1, 36, 1, 1, 37, 1, 1, 38, 1, 1, 39, 1, 1,
                    40, 1, 1, 41, 1, 1, 42, 1, 1, 43, 1, 1, 44, 1, 1, 45, 1, 1, 46, 1, 1,
                    47, 1, 1, 48, 1, 1, 49, 1, 1, 50, 1, 1, 51, 1, 1, 52, 1, 1, 53, 1, 1,
                    54, 1, 1, 55, 1, 1, 1, 1, 2, 2, 1, 2, 11, 1, 2, 12, 1, 2, 14, 1, 2,
                    15, 1, 2, 16, 1, 2, 18, 1, 2, 19, 1, 2, 20, 1, 2, 21, 1, 2, 22, 1, 2,
                    23, 1, 2, 25, 1, 2, 28, 1, 2, 29, 1, 2, 30, 1, 2, 31, 1, 2, 32, 1, 2,
                    33, 1, 2, 34, 1, 2, 35, 1, 2, 36, 1, 2, 37, 1, 2, 38, 1, 2, 39, 1, 2,
                    40, 1, 2, 41, 1, 2, 42, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1, 2, 46, 1, 2,
                    47, 1, 2, 48, 1, 2, 49, 1, 2, 50, 1, 2, 51, 1, 2, 52, 1, 2, 53, 1, 2,
                    54, 1, 2, 55, 1, 2, 1, 1, 3, 2, 1, 3, 11, 1, 3, 12, 1, 3, 14, 1, 3,
                    15, 1, 3, 16, 1, 3, 18, 1, 3, 19, 1, 3, 20, 1, 3, 21, 1, 3, 22, 1, 3,
                    23, 1, 3, 25, 1, 3, 28, 1, 3, 29, 1, 3, 30, 1, 3, 31, 1, 3, 32, 1, 3,
                    33, 1, 3, 34, 1, 3, 35, 1, 3, 36, 1, 3, 37, 1, 3, 38, 1, 3, 39, 1, 3,
                    40, 1, 3, 41, 1, 3, 42, 1, 3, 43, 1, 3, 44, 1, 3, 45, 1, 3, 46, 1, 3,
                    47, 1, 3, 48, 1, 3, 49, 1, 3, 50, 1, 3, 51, 1, 3, 52, 1, 3, 53, 1, 3,
                    54, 1, 3, 55, 1, 3, 1, 1, 4, 2, 1, 4, 11, 1, 4, 12, 1, 4, 14, 1, 4,
                    15, 1, 4, 16, 1, 4, 18, 1, 4, 19, 1, 4, 20, 1, 4, 21, 1, 4, 22, 1, 4,
                    23, 1, 4, 25, 1, 4, 28, 1, 4, 29, 1, 4, 30, 1, 4, 31, 1, 4, 32, 1, 4,
                    33, 1, 4, 34, 1, 4, 35, 1, 4, 36, 1, 4, 37, 1, 4, 38, 1, 4, 39, 1, 4,
                    40, 1, 4, 41, 1, 4, 42, 1, 4, 43, 1, 4, 44, 1, 4, 45, 1, 4, 46, 1, 4,
                    47, 1, 4, 48, 1, 4, 49, 1, 4, 50, 1, 4, 51, 1, 4, 52, 1, 4, 53, 1, 4,
                    54, 1, 4, 55, 1, 4, 1, 1, 5, 2, 1, 5, 11, 1, 5, 12, 1, 5, 14, 1, 5,
                    15, 1, 5, 16, 1, 5, 18, 1, 5, 19, 1, 5, 20, 1, 5, 21, 1, 5, 22, 1, 5,
                    23, 1, 5, 25, 1, 5, 28, 1, 5, 29, 1, 5, 30, 1, 5, 31, 1, 5, 32, 1, 5,
                    33, 1, 5, 34, 1, 5, 35, 1, 5, 36, 1, 5, 37, 1, 5, 38, 1, 5, 39, 1, 5,
                    40, 1, 5, 41, 1, 5, 42, 1, 5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 46, 1, 5,
                    47, 1, 5, 48, 1, 5, 49, 1, 5, 50, 1, 5, 51, 1, 5, 52, 1, 5, 53, 1, 5,
                    54, 1, 5, 55, 1, 5, 1, 1, 6, 2, 1, 6, 11, 1, 6, 12, 1, 6, 14, 1, 6,
                    15, 1, 6, 16, 1, 6, 18, 1, 6, 19, 1, 6, 20, 1, 6, 21, 1, 6, 22, 1, 6,
                    23, 1, 6, 25, 1, 6, 28, 1, 6, 29, 1, 6, 30, 1, 6, 31, 1, 6, 32, 1, 6,
                    33, 1, 6, 34, 1, 6, 35, 1, 6, 36, 1, 6, 37, 1, 6, 38, 1, 6, 39, 1, 6,
                    40, 1, 6, 41, 1, 6, 42, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 46, 1, 6,
                    47, 1, 6, 48, 1, 6, 49, 1, 6, 50, 1, 6, 51, 1, 6, 52, 1, 6, 53, 1, 6,
                    54, 1, 6, 55, 1, 6, 2, 1, 18, 12, 1, 18, 14, 1, 18, 15, 1, 18, 16, 1,
                    18, 18, 1, 18, 19, 1, 18, 25, 1, 18, 28, 1, 18, 29, 1, 18, 30, 1, 18,
                    31, 1, 18, 32, 1, 18, 33, 1, 18, 34, 1, 18, 35, 1, 18, 36, 1, 18, 37,
                    1, 18, 38, 1, 18, 39, 1, 18, 40, 1, 18, 41, 1, 18, 42, 1, 18, 43, 1,
                    18, 44, 1, 18, 45, 1, 18, 46, 1, 18, 47, 1, 18, 48, 1, 18, 49, 1, 18,
                    50, 1, 18, 51, 1, 18, 52, 1, 18, 53, 1, 18, 54, 1, 18, 55, 1, 18, 2,
                    1, 166, 2, 1, 29, 15, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1,
                    29, 30, 1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29,
                    36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42,
                    1, 29, 43, 1, 29, 44, 1, 29, 2, 1, 50, 15, 1, 50, 14, 1, 213, 15, 1,
                    213, 14, 1, 215, 2147483663, 1, 215, 14, 1, 214, 15, 1, 214, 14, 1,
                    171, 0, 1, 159, 1, 1, 159, 2, 1, 159, 11, 1, 159, 15, 1, 159, 16, 1,
                    159, 19, 1, 159, 30, 1, 159, 68, 1, 159, 69, 1, 159, 70, 1, 159, 71,
                    1, 159, 72, 1, 159, 73, 1, 159, 74, 1, 159, 75, 1, 159, 76, 1, 159,
                    77, 1, 159, 78, 1, 159, 79, 1, 159, 80, 1, 159, 81, 1, 159, 82, 1,
                    159, 83, 1, 159, 84, 1, 159, 85, 1, 159, 86, 1, 159, 1, 1, 10, 2, 1,
                    10, 11, 1, 10, 12, 1, 10, 14, 1, 10, 15, 1, 10, 16, 1, 10, 18, 1, 10,
                    19, 1, 10, 20, 1, 10, 21, 1, 10, 22, 1, 10, 23, 1, 10, 25, 1, 10, 28,
                    1, 10, 29, 1, 10, 30, 1, 10, 31, 1, 10, 32, 1, 10, 33, 1, 10, 34, 1,
                    10, 35, 1, 10, 36, 1, 10, 37, 1, 10, 38, 1, 10, 39, 1, 10, 40, 1, 10,
                    41, 1, 10, 42, 1, 10, 43, 1, 10, 44, 1, 10, 45, 1, 10, 46, 1, 10, 47,
                    1, 10, 48, 1, 10, 49, 1, 10, 50, 1, 10, 51, 1, 10, 52, 1, 10, 53, 1,
                    10, 54, 1, 10, 55, 1, 10, 2, 1, 65, 12, 1, 65, 15, 1, 65, 16, 1, 65,
                    19, 1, 65, 0, 1, 124, 1, 1, 124, 2, 1, 124, 11, 1, 124, 19, 1, 124,
                    30, 1, 124, 73, 1, 124, 74, 1, 124, 75, 1, 124, 76, 1, 124, 77, 1,
                    124, 78, 1, 124, 79, 1, 124, 80, 1, 124, 81, 1, 124, 82, 1, 124, 83,
                    1, 124, 84, 1, 124, 85, 1, 124, 86, 1, 124, 0, 1, 194, 1, 1, 194, 2,
                    1, 194, 11, 1, 194, 19, 1, 194, 30, 1, 194, 73, 1, 194, 74, 1, 194,
                    75, 1, 194, 76, 1, 194, 77, 1, 194, 78, 1, 194, 79, 1, 194, 80, 1,
                    194, 81, 1, 194, 82, 1, 194, 83, 1, 194, 84, 1, 194, 85, 1, 194, 86,
                    1, 194, 0, 1, 125, 1, 1, 125, 2, 1, 125, 11, 1, 125, 19, 1, 125, 30,
                    1, 125, 73, 1, 125, 74, 1, 125, 75, 1, 125, 76, 1, 125, 77, 1, 125,
                    78, 1, 125, 79, 1, 125, 80, 1, 125, 81, 1, 125, 82, 1, 125, 83, 1,
                    125, 84, 1, 125, 85, 1, 125, 86, 1, 125, 13, 1, 208, 0, 1, 158, 1, 1,
                    158, 2, 1, 158, 11, 1, 158, 13, 1, 207, 15, 1, 158, 16, 1, 158, 19,
                    1, 158, 30, 1, 158, 68, 1, 158, 69, 1, 158, 70, 1, 158, 71, 1, 158,
                    72, 1, 158, 73, 1, 158, 74, 1, 158, 75, 1, 158, 76, 1, 158, 77, 1,
                    158, 78, 1, 158, 79, 1, 158, 80, 1, 158, 81, 1, 158, 82, 1, 158, 83,
                    1, 158, 84, 1, 158, 85, 1, 158, 86, 1, 158, 14, 1, 212, 0, 1, 209,
                    14, 1, 209, 73, 1, 209, 74, 1, 209, 75, 1, 209, 76, 1, 209, 77, 1,
                    209, 78, 1, 209, 79, 1, 209, 80, 1, 209, 81, 1, 209, 82, 1, 209, 83,
                    1, 209, 84, 1, 209, 85, 1, 209, 86, 1, 209, 0, 1, 137, 1, 1, 137, 2,
                    1, 137, 11, 1, 137, 15, 1, 137, 16, 1, 137, 19, 1, 137, 30, 1, 137,
                    68, 1, 137, 69, 1, 137, 70, 1, 137, 71, 1, 137, 72, 1, 137, 73, 1,
                    137, 74, 1, 137, 75, 1, 137, 76, 1, 137, 77, 1, 137, 78, 1, 137, 79,
                    1, 137, 80, 1, 137, 81, 1, 137, 82, 1, 137, 83, 1, 137, 84, 1, 137,
                    85, 1, 137, 86, 1, 137, 0, 1, 138, 1, 1, 138, 2, 1, 138, 11, 1, 138,
                    15, 1, 138, 16, 1, 138, 19, 1, 138, 30, 1, 138, 68, 1, 138, 69, 1,
                    138, 70, 1, 138, 71, 1, 138, 72, 1, 138, 73, 1, 138, 74, 1, 138, 75,
                    1, 138, 76, 1, 138, 77, 1, 138, 78, 1, 138, 79, 1, 138, 80, 1, 138,
                    81, 1, 138, 82, 1, 138, 83, 1, 138, 84, 1, 138, 85, 1, 138, 86, 1,
                    138, 0, 1, 196, 1, 1, 196, 2, 1, 196, 11, 1, 196, 19, 1, 196, 30, 1,
                    196, 0, 1, 195, 1, 1, 195, 2, 1, 195, 11, 1, 195, 19, 1, 195, 30, 1,
                    195, 73, 1, 195, 74, 1, 195, 75, 1, 195, 76, 1, 195, 77, 1, 195, 78,
                    1, 195, 79, 1, 195, 80, 1, 195, 81, 1, 195, 82, 1, 195, 83, 1, 195,
                    84, 1, 195, 85, 1, 195, 86, 1, 195, 19, 1, 203, 1, 1, 107, 2, 1, 107,
                    11, 1, 107, 13, 1, 107, 15, 1, 107, 16, 1, 107, 19, 1, 107, 45, 1,
                    107, 0, 1, 193, 1, 1, 193, 30, 1, 193, 0, 1, 146, 1, 1, 146, 2, 1,
                    146, 11, 1, 146, 15, 1, 146, 16, 1, 146, 30, 1, 146, 68, 1, 146, 69,
                    1, 146, 70, 1, 146, 71, 1, 146, 72, 1, 146, 73, 1, 146, 74, 1, 146,
                    75, 1, 146, 76, 1, 146, 77, 1, 146, 78, 1, 146, 79, 1, 146, 80, 1,
                    146, 81, 1, 146, 82, 1, 146, 83, 1, 146, 84, 1, 146, 85, 1, 146, 86,
                    1, 146, 0, 1, 145, 1, 1, 145, 2, 1, 145, 11, 1, 145, 15, 1, 145, 16,
                    1, 145, 30, 1, 145, 68, 1, 145, 69, 1, 145, 70, 1, 145, 71, 1, 145,
                    72, 1, 145, 73, 1, 145, 74, 1, 145, 75, 1, 145, 76, 1, 145, 77, 1,
                    145, 78, 1, 145, 79, 1, 145, 80, 1, 145, 81, 1, 145, 82, 1, 145, 83,
                    1, 145, 84, 1, 145, 85, 1, 145, 86, 1, 145, 0, 1, 144, 1, 1, 144, 2,
                    1, 144, 11, 1, 144, 15, 1, 144, 16, 1, 144, 30, 1, 144, 68, 1, 144,
                    69, 1, 144, 70, 1, 144, 71, 1, 144, 72, 1, 144, 73, 1, 144, 74, 1,
                    144, 75, 1, 144, 76, 1, 144, 77, 1, 144, 78, 1, 144, 79, 1, 144, 80,
                    1, 144, 81, 1, 144, 82, 1, 144, 83, 1, 144, 84, 1, 144, 85, 1, 144,
                    86, 1, 144, 0, 1, 178, 1, 1, 178, 2, 1, 178, 11, 1, 178, 15, 1, 178,
                    16, 1, 178, 30, 1, 178, 68, 1, 178, 69, 1, 178, 70, 1, 178, 71, 1,
                    178, 72, 1, 178, 73, 1, 178, 74, 1, 178, 75, 1, 178, 76, 1, 178, 77,
                    1, 178, 78, 1, 178, 79, 1, 178, 80, 1, 178, 81, 1, 178, 82, 1, 178,
                    83, 1, 178, 84, 1, 178, 85, 1, 178, 86, 1, 178, 2, 1, 199, 15, 1,
                    199, 1, 1, 110, 2, 1, 110, 11, 1, 110, 13, 1, 110, 15, 1, 110, 16, 1,
                    110, 19, 1, 110, 45, 1, 110, 14, 1, 211, 0, 1, 210, 14, 1, 210, 73,
                    1, 210, 74, 1, 210, 75, 1, 210, 76, 1, 210, 77, 1, 210, 78, 1, 210,
                    79, 1, 210, 80, 1, 210, 81, 1, 210, 82, 1, 210, 83, 1, 210, 84, 1,
                    210, 85, 1, 210, 86, 1, 210, 0, 1, 157, 1, 1, 157, 2, 1, 157, 11, 1,
                    157, 15, 1, 157, 16, 1, 157, 19, 1, 157, 30, 1, 157, 68, 1, 157, 69,
                    1, 157, 70, 1, 157, 71, 1, 157, 72, 1, 157, 73, 1, 157, 74, 1, 157,
                    75, 1, 157, 76, 1, 157, 77, 1, 157, 78, 1, 157, 79, 1, 157, 80, 1,
                    157, 81, 1, 157, 82, 1, 157, 83, 1, 157, 84, 1, 157, 85, 1, 157, 86,
                    1, 157, 0, 1, 180, 1, 1, 180, 2, 1, 180, 11, 1, 180, 15, 1, 180, 16,
                    1, 180, 30, 1, 180, 0, 1, 179, 1, 1, 179, 2, 1, 179, 11, 1, 179, 15,
                    1, 179, 16, 1, 179, 30, 1, 179, 68, 1, 179, 69, 1, 179, 70, 1, 179,
                    71, 1, 179, 72, 1, 179, 73, 1, 179, 74, 1, 179, 75, 1, 179, 76, 1,
                    179, 77, 1, 179, 78, 1, 179, 79, 1, 179, 80, 1, 179, 81, 1, 179, 82,
                    1, 179, 83, 1, 179, 84, 1, 179, 85, 1, 179, 86, 1, 179, 2, 1, 149,
                    15, 1, 149, 0, 1, 136, 1, 2, 106, 136, 2, 2, 106, 136, 11, 2, 106,
                    136, 15, 1, 136, 30, 1, 136, 68, 1, 136, 69, 1, 136, 70, 1, 136, 71,
                    1, 136, 72, 1, 136, 73, 1, 136, 74, 1, 136, 75, 1, 136, 76, 1, 136,
                    77, 1, 136, 78, 1, 136, 79, 1, 136, 80, 1, 136, 81, 1, 136, 82, 1,
                    136, 83, 1, 136, 84, 1, 136, 85, 1, 136, 86, 1, 136, 1, 1, 120, 2, 1,
                    120, 11, 1, 120, 15, 1, 120, 2, 1, 28, 12, 1, 28, 14, 1, 28, 15, 1,
                    28, 16, 1, 28, 18, 1, 28, 19, 1, 28, 25, 1, 28, 28, 1, 28, 29, 1, 28,
                    30, 1, 28, 31, 1, 28, 32, 1, 28, 33, 1, 28, 34, 1, 28, 35, 1, 28, 36,
                    1, 28, 37, 1, 28, 38, 1, 28, 39, 1, 28, 40, 1, 28, 41, 1, 28, 42, 1,
                    28, 43, 1, 28, 44, 1, 28, 45, 1, 28, 46, 1, 28, 47, 1, 28, 48, 1, 28,
                    49, 1, 28, 50, 1, 28, 51, 1, 28, 52, 1, 28, 53, 1, 28, 54, 1, 28, 55,
                    1, 28, 2, 1, 198, 1, 1, 193, 2, 1, 193, 11, 1, 193, 30, 1, 193, 2, 1,
                    113, 2, 1, 112, 15, 1, 112, 2, 1, 114, 15, 1, 114, 1, 1, 122, 2, 1,
                    122, 11, 1, 122, 15, 1, 122, 1, 1, 123, 2, 1, 123, 11, 1, 123, 15, 1,
                    123, 2, 1, 201, 2147483663, 1, 201, 2, 1, 200, 15, 1, 200, 2, 1, 150,
                    2, 1, 151, 1, 1, 118, 2, 1, 118, 11, 1, 118, 15, 1, 118, 2, 1, 163,
                    15, 1, 163, 2, 1, 165, 2, 1, 164, 15, 1, 164, 1, 1, 13, 2, 1, 13, 11,
                    1, 13, 12, 1, 13, 14, 1, 13, 15, 1, 13, 16, 1, 13, 18, 1, 13, 19, 1,
                    13, 20, 1, 13, 21, 1, 13, 22, 1, 13, 23, 1, 13, 25, 1, 13, 28, 1, 13,
                    29, 1, 13, 30, 1, 13, 31, 1, 13, 32, 1, 13, 33, 1, 13, 34, 1, 13, 35,
                    1, 13, 36, 1, 13, 37, 1, 13, 38, 1, 13, 39, 1, 13, 40, 1, 13, 41, 1,
                    13, 42, 1, 13, 43, 1, 13, 44, 1, 13, 45, 1, 13, 46, 1, 13, 47, 1, 13,
                    48, 1, 13, 49, 1, 13, 50, 1, 13, 51, 1, 13, 52, 1, 13, 53, 1, 13, 54,
                    1, 13, 55, 1, 13, 12, 1, 29, 15, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1,
                    29, 29, 1, 29, 30, 1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29,
                    35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41,
                    1, 29, 42, 1, 29, 43, 1, 29, 44, 1, 29, 12, 1, 50, 15, 1, 50, 1, 1,
                    12, 2, 1, 12, 11, 1, 12, 12, 1, 12, 14, 1, 12, 15, 1, 12, 16, 1, 12,
                    18, 1, 12, 19, 1, 12, 20, 1, 12, 21, 1, 12, 22, 1, 12, 23, 1, 12, 25,
                    1, 12, 28, 1, 12, 29, 1, 12, 30, 1, 12, 31, 1, 12, 32, 1, 12, 33, 1,
                    12, 34, 1, 12, 35, 1, 12, 36, 1, 12, 37, 1, 12, 38, 1, 12, 39, 1, 12,
                    40, 1, 12, 41, 1, 12, 42, 1, 12, 43, 1, 12, 44, 1, 12, 45, 1, 12, 46,
                    1, 12, 47, 1, 12, 48, 1, 12, 49, 1, 12, 50, 1, 12, 51, 1, 12, 52, 1,
                    12, 53, 1, 12, 54, 1, 12, 55, 1, 12, 1, 1, 14, 2, 1, 14, 11, 1, 14,
                    12, 1, 14, 14, 1, 14, 15, 1, 14, 16, 1, 14, 18, 1, 14, 19, 1, 14, 20,
                    1, 14, 21, 1, 14, 22, 1, 14, 23, 1, 14, 25, 1, 14, 28, 1, 14, 29, 1,
                    14, 30, 1, 14, 31, 1, 14, 32, 1, 14, 33, 1, 14, 34, 1, 14, 35, 1, 14,
                    36, 1, 14, 37, 1, 14, 38, 1, 14, 39, 1, 14, 40, 1, 14, 41, 1, 14, 42,
                    1, 14, 43, 1, 14, 44, 1, 14, 45, 1, 14, 46, 1, 14, 47, 1, 14, 48, 1,
                    14, 49, 1, 14, 50, 1, 14, 51, 1, 14, 52, 1, 14, 53, 1, 14, 54, 1, 14,
                    55, 1, 14, 1, 1, 15, 2, 1, 15, 11, 1, 15, 12, 1, 15, 14, 1, 15, 15,
                    1, 15, 16, 1, 15, 18, 1, 15, 19, 1, 15, 20, 1, 15, 21, 1, 15, 22, 1,
                    15, 23, 1, 15, 25, 1, 15, 28, 1, 15, 29, 1, 15, 30, 1, 15, 31, 1, 15,
                    32, 1, 15, 33, 1, 15, 34, 1, 15, 35, 1, 15, 36, 1, 15, 37, 1, 15, 38,
                    1, 15, 39, 1, 15, 40, 1, 15, 41, 1, 15, 42, 1, 15, 43, 1, 15, 44, 1,
                    15, 45, 1, 15, 46, 1, 15, 47, 1, 15, 48, 1, 15, 49, 1, 15, 50, 1, 15,
                    51, 1, 15, 52, 1, 15, 53, 1, 15, 54, 1, 15, 55, 1, 15, 1, 1, 16, 2,
                    1, 16, 11, 1, 16, 12, 1, 16, 14, 1, 16, 15, 1, 16, 16, 1, 16, 18, 1,
                    16, 19, 1, 16, 20, 1, 16, 21, 1, 16, 22, 1, 16, 23, 1, 16, 25, 1, 16,
                    28, 1, 16, 29, 1, 16, 30, 1, 16, 31, 1, 16, 32, 1, 16, 33, 1, 16, 34,
                    1, 16, 35, 1, 16, 36, 1, 16, 37, 1, 16, 38, 1, 16, 39, 1, 16, 40, 1,
                    16, 41, 1, 16, 42, 1, 16, 43, 1, 16, 44, 1, 16, 45, 1, 16, 46, 1, 16,
                    47, 1, 16, 48, 1, 16, 49, 1, 16, 50, 1, 16, 51, 1, 16, 52, 1, 16, 53,
                    1, 16, 54, 1, 16, 55, 1, 16, 1, 1, 17, 2, 1, 17, 11, 1, 17, 12, 1,
                    17, 14, 1, 17, 15, 1, 17, 16, 1, 17, 18, 1, 17, 19, 1, 17, 20, 1, 17,
                    21, 1, 17, 22, 1, 17, 23, 1, 17, 25, 1, 17, 28, 1, 17, 29, 1, 17, 30,
                    1, 17, 31, 1, 17, 32, 1, 17, 33, 1, 17, 34, 1, 17, 35, 1, 17, 36, 1,
                    17, 37, 1, 17, 38, 1, 17, 39, 1, 17, 40, 1, 17, 41, 1, 17, 42, 1, 17,
                    43, 1, 17, 44, 1, 17, 45, 1, 17, 46, 1, 17, 47, 1, 17, 48, 1, 17, 49,
                    1, 17, 50, 1, 17, 51, 1, 17, 52, 1, 17, 53, 1, 17, 54, 1, 17, 55, 1,
                    17, 2, 1, 22, 12, 1, 22, 14, 1, 22, 15, 1, 22, 16, 1, 22, 18, 1, 22,
                    19, 1, 22, 25, 1, 22, 28, 1, 22, 29, 1, 22, 30, 1, 22, 31, 1, 22, 32,
                    1, 22, 33, 1, 22, 34, 1, 22, 35, 1, 22, 36, 1, 22, 37, 1, 22, 38, 1,
                    22, 39, 1, 22, 40, 1, 22, 41, 1, 22, 42, 1, 22, 43, 1, 22, 44, 1, 22,
                    45, 1, 22, 46, 1, 22, 47, 1, 22, 48, 1, 22, 49, 1, 22, 50, 1, 22, 51,
                    1, 22, 52, 1, 22, 53, 1, 22, 54, 1, 22, 55, 1, 22, 2, 1, 23, 12, 1,
                    23, 14, 1, 23, 15, 1, 23, 16, 1, 23, 18, 1, 23, 19, 1, 23, 25, 1, 23,
                    28, 1, 23, 29, 1, 23, 30, 1, 23, 31, 1, 23, 32, 1, 23, 33, 1, 23, 34,
                    1, 23, 35, 1, 23, 36, 1, 23, 37, 1, 23, 38, 1, 23, 39, 1, 23, 40, 1,
                    23, 41, 1, 23, 42, 1, 23, 43, 1, 23, 44, 1, 23, 45, 1, 23, 46, 1, 23,
                    47, 1, 23, 48, 1, 23, 49, 1, 23, 50, 1, 23, 51, 1, 23, 52, 1, 23, 53,
                    1, 23, 54, 1, 23, 55, 1, 23, 2, 1, 24, 12, 1, 24, 14, 1, 24, 15, 1,
                    24, 16, 1, 24, 18, 1, 24, 19, 1, 24, 25, 1, 24, 28, 1, 24, 29, 1, 24,
                    30, 1, 24, 31, 1, 24, 32, 1, 24, 33, 1, 24, 34, 1, 24, 35, 1, 24, 36,
                    1, 24, 37, 1, 24, 38, 1, 24, 39, 1, 24, 40, 1, 24, 41, 1, 24, 42, 1,
                    24, 43, 1, 24, 44, 1, 24, 45, 1, 24, 46, 1, 24, 47, 1, 24, 48, 1, 24,
                    49, 1, 24, 50, 1, 24, 51, 1, 24, 52, 1, 24, 53, 1, 24, 54, 1, 24, 55,
                    1, 24, 2, 1, 25, 12, 1, 25, 14, 1, 25, 15, 1, 25, 16, 1, 25, 18, 1,
                    25, 19, 1, 25, 25, 1, 25, 28, 1, 25, 29, 1, 25, 30, 1, 25, 31, 1, 25,
                    32, 1, 25, 33, 1, 25, 34, 1, 25, 35, 1, 25, 36, 1, 25, 37, 1, 25, 38,
                    1, 25, 39, 1, 25, 40, 1, 25, 41, 1, 25, 42, 1, 25, 43, 1, 25, 44, 1,
                    25, 45, 1, 25, 46, 1, 25, 47, 1, 25, 48, 1, 25, 49, 1, 25, 50, 1, 25,
                    51, 1, 25, 52, 1, 25, 53, 1, 25, 54, 1, 25, 55, 1, 25, 2, 1, 26, 12,
                    1, 26, 14, 1, 26, 15, 1, 26, 16, 1, 26, 18, 1, 26, 19, 1, 26, 25, 1,
                    26, 28, 1, 26, 29, 1, 26, 30, 1, 26, 31, 1, 26, 32, 1, 26, 33, 1, 26,
                    34, 1, 26, 35, 1, 26, 36, 1, 26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 40,
                    1, 26, 41, 1, 26, 42, 1, 26, 43, 1, 26, 44, 1, 26, 45, 1, 26, 46, 1,
                    26, 47, 1, 26, 48, 1, 26, 49, 1, 26, 50, 1, 26, 51, 1, 26, 52, 1, 26,
                    53, 1, 26, 54, 1, 26, 55, 1, 26, 2, 1, 30, 12, 1, 30, 14, 1, 30, 15,
                    1, 30, 16, 1, 30, 18, 1, 30, 19, 1, 30, 25, 1, 30, 28, 1, 30, 29, 1,
                    30, 30, 1, 30, 31, 1, 30, 32, 1, 30, 33, 1, 30, 34, 1, 30, 35, 1, 30,
                    36, 1, 30, 37, 1, 30, 38, 1, 30, 39, 1, 30, 40, 1, 30, 41, 1, 30, 42,
                    1, 30, 43, 1, 30, 44, 1, 30, 45, 1, 30, 46, 1, 30, 47, 1, 30, 48, 1,
                    30, 49, 1, 30, 50, 1, 30, 51, 1, 30, 52, 1, 30, 53, 1, 30, 54, 1, 30,
                    55, 1, 30, 2, 1, 21, 12, 1, 21, 14, 1, 21, 15, 1, 21, 16, 1, 21, 18,
                    1, 21, 19, 1, 21, 25, 1, 21, 28, 1, 21, 29, 1, 21, 30, 1, 21, 31, 1,
                    21, 32, 1, 21, 33, 1, 21, 34, 1, 21, 35, 1, 21, 36, 1, 21, 37, 1, 21,
                    38, 1, 21, 39, 1, 21, 40, 1, 21, 41, 1, 21, 42, 1, 21, 43, 1, 21, 44,
                    1, 21, 45, 1, 21, 46, 1, 21, 47, 1, 21, 48, 1, 21, 49, 1, 21, 50, 1,
                    21, 51, 1, 21, 52, 1, 21, 53, 1, 21, 54, 1, 21, 55, 1, 21, 2, 1, 27,
                    12, 1, 27, 14, 1, 27, 15, 1, 27, 16, 1, 27, 18, 1, 27, 19, 1, 27, 25,
                    1, 27, 28, 1, 27, 29, 1, 27, 30, 1, 27, 31, 1, 27, 32, 1, 27, 33, 1,
                    27, 34, 1, 27, 35, 1, 27, 36, 1, 27, 37, 1, 27, 38, 1, 27, 39, 1, 27,
                    40, 1, 27, 41, 1, 27, 42, 1, 27, 43, 1, 27, 44, 1, 27, 45, 1, 27, 46,
                    1, 27, 47, 1, 27, 48, 1, 27, 49, 1, 27, 50, 1, 27, 51, 1, 27, 52, 1,
                    27, 53, 1, 27, 54, 1, 27, 55, 1, 27, 2, 1, 20, 12, 1, 20, 14, 1, 20,
                    15, 1, 20, 16, 1, 20, 18, 1, 20, 19, 1, 20, 25, 1, 20, 28, 1, 20, 29,
                    1, 20, 30, 1, 20, 31, 1, 20, 32, 1, 20, 33, 1, 20, 34, 1, 20, 35, 1,
                    20, 36, 1, 20, 37, 1, 20, 38, 1, 20, 39, 1, 20, 40, 1, 20, 41, 1, 20,
                    42, 1, 20, 43, 1, 20, 44, 1, 20, 45, 1, 20, 46, 1, 20, 47, 1, 20, 48,
                    1, 20, 49, 1, 20, 50, 1, 20, 51, 1, 20, 52, 1, 20, 53, 1, 20, 54, 1,
                    20, 55, 1, 20, 2, 1, 19, 12, 1, 19, 14, 1, 19, 15, 1, 19, 16, 1, 19,
                    18, 1, 19, 19, 1, 19, 25, 1, 19, 28, 1, 19, 29, 1, 19, 30, 1, 19, 31,
                    1, 19, 32, 1, 19, 33, 1, 19, 34, 1, 19, 35, 1, 19, 36, 1, 19, 37, 1,
                    19, 38, 1, 19, 39, 1, 19, 40, 1, 19, 41, 1, 19, 42, 1, 19, 43, 1, 19,
                    44, 1, 19, 45, 1, 19, 46, 1, 19, 47, 1, 19, 48, 1, 19, 49, 1, 19, 50,
                    1, 19, 51, 1, 19, 52, 1, 19, 53, 1, 19, 54, 1, 19, 55, 1, 19, 15, 1,
                    29, 18, 1, 29, 19, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29,
                    31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37,
                    1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1,
                    29, 44, 1, 29, 15, 1, 50, 19, 1, 50, 2, 1, 51, 12, 1, 51, 14, 1, 51,
                    15, 1, 51, 16, 1, 51, 19, 1, 51, 15, 1, 45, 18, 1, 45, 19, 1, 45, 25,
                    1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1, 45, 15, 1, 36, 18, 1,
                    36, 19, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36, 34, 1, 36,
                    35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41,
                    1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 2, 1, 32, 12, 1, 32, 14, 1,
                    32, 15, 1, 32, 16, 1, 32, 18, 1, 32, 19, 1, 32, 25, 1, 32, 28, 1, 32,
                    29, 1, 32, 30, 1, 32, 31, 1, 32, 32, 1, 32, 33, 1, 32, 34, 1, 32, 35,
                    1, 32, 36, 1, 32, 37, 1, 32, 38, 1, 32, 39, 1, 32, 40, 1, 32, 41, 1,
                    32, 42, 1, 32, 43, 1, 32, 44, 1, 32, 2, 1, 33, 12, 1, 33, 14, 1, 33,
                    15, 1, 33, 16, 1, 33, 18, 1, 33, 19, 1, 33, 25, 1, 33, 28, 1, 33, 29,
                    1, 33, 30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33, 34, 1, 33, 35, 1,
                    33, 36, 1, 33, 37, 1, 33, 38, 1, 33, 39, 1, 33, 40, 1, 33, 41, 1, 33,
                    42, 1, 33, 43, 1, 33, 44, 1, 33, 2, 1, 34, 12, 1, 34, 14, 1, 34, 15,
                    1, 34, 16, 1, 34, 18, 1, 34, 19, 1, 34, 25, 1, 34, 28, 1, 34, 29, 1,
                    34, 30, 1, 34, 31, 1, 34, 32, 1, 34, 33, 1, 34, 34, 1, 34, 35, 1, 34,
                    36, 1, 34, 37, 1, 34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 41, 1, 34, 42,
                    1, 34, 43, 1, 34, 44, 1, 34, 15, 1, 35, 18, 1, 35, 19, 1, 35, 25, 1,
                    35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35,
                    37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43,
                    1, 35, 44, 1, 35, 15, 1, 37, 18, 1, 37, 19, 1, 37, 25, 1, 37, 33, 1,
                    37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37,
                    40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 15, 1, 38, 18,
                    1, 38, 19, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1,
                    38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38,
                    43, 1, 38, 44, 1, 38, 15, 1, 39, 18, 1, 39, 19, 1, 39, 25, 1, 39, 35,
                    1, 39, 36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1,
                    39, 42, 1, 39, 43, 1, 39, 44, 1, 39, 15, 1, 40, 18, 1, 40, 19, 1, 40,
                    25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40,
                    1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40, 15, 1, 41, 18, 1,
                    41, 19, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41,
                    39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 15,
                    1, 42, 18, 1, 42, 19, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1,
                    42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42,
                    44, 1, 42, 15, 1, 43, 18, 1, 43, 19, 1, 43, 25, 1, 43, 37, 1, 43, 38,
                    1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 15, 1, 44, 18, 1,
                    44, 19, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44,
                    43, 1, 44, 44, 1, 44, 15, 1, 46, 18, 1, 46, 19, 1, 46, 37, 1, 46, 38,
                    1, 46, 43, 1, 46, 44, 1, 46, 15, 1, 47, 18, 1, 47, 19, 1, 47, 38, 1,
                    47, 43, 1, 47, 44, 1, 47, 15, 1, 48, 18, 1, 48, 19, 1, 48, 43, 1, 48,
                    44, 1, 48, 15, 1, 49, 18, 1, 49, 19, 1, 49, 44, 1, 49, 2, 1, 53, 12,
                    1, 53, 14, 1, 53, 15, 1, 53, 16, 1, 53, 19, 1, 53, 2, 1, 54, 12, 1,
                    54, 14, 1, 54, 15, 1, 54, 16, 1, 54, 19, 1, 54, 2, 1, 55, 12, 1, 55,
                    14, 1, 55, 15, 1, 55, 16, 1, 55, 19, 1, 55, 2, 1, 56, 12, 1, 56, 14,
                    1, 56, 15, 1, 56, 16, 1, 56, 19, 1, 56, 2, 1, 57, 12, 1, 57, 14, 1,
                    57, 15, 1, 57, 16, 1, 57, 19, 1, 57, 2, 1, 58, 12, 1, 58, 14, 1, 58,
                    15, 1, 58, 16, 1, 58, 19, 1, 58, 2, 1, 59, 12, 1, 59, 14, 1, 59, 15,
                    1, 59, 16, 1, 59, 19, 1, 59, 2, 1, 60, 12, 1, 60, 14, 1, 60, 15, 1,
                    60, 16, 1, 60, 19, 1, 60, 2, 1, 61, 12, 1, 61, 14, 1, 61, 15, 1, 61,
                    16, 1, 61, 19, 1, 61, 2, 1, 62, 12, 1, 62, 14, 1, 62, 15, 1, 62, 16,
                    1, 62, 19, 1, 62, 2, 1, 63, 12, 1, 63, 14, 1, 63, 15, 1, 63, 16, 1,
                    63, 19, 1, 63, 12, 1, 45, 15, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45,
                    38, 1, 45, 43, 1, 45, 44, 1, 45, 12, 1, 36, 15, 1, 36, 18, 1, 36, 25,
                    1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1,
                    36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36,
                    43, 1, 36, 44, 1, 36, 12, 1, 35, 15, 1, 35, 18, 1, 35, 25, 1, 35, 28,
                    1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1,
                    35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35,
                    44, 1, 35, 12, 1, 37, 15, 1, 37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34,
                    1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1,
                    37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 12, 1, 38, 15, 1, 38,
                    18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37,
                    1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1,
                    38, 44, 1, 38, 12, 1, 39, 15, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39,
                    36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42,
                    1, 39, 43, 1, 39, 44, 1, 39, 12, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1,
                    40, 35, 1, 40, 36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40,
                    41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40, 12, 1, 41, 15, 1, 41, 18,
                    1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1,
                    41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 12, 1, 42,
                    15, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38,
                    1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1,
                    42, 12, 1, 43, 15, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43,
                    41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 12, 1, 44, 15, 1, 44, 18,
                    1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1,
                    44, 44, 1, 44, 12, 1, 46, 15, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46,
                    43, 1, 46, 44, 1, 46, 12, 1, 47, 15, 1, 47, 18, 1, 47, 38, 1, 47, 43,
                    1, 47, 44, 1, 47, 12, 1, 48, 15, 1, 48, 18, 1, 48, 43, 1, 48, 44, 1,
                    48, 12, 1, 49, 15, 1, 49, 18, 1, 49, 44, 1, 49, 12, 1, 50, 12, 1, 45,
                    18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1, 45, 12,
                    1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36, 34, 1,
                    36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36,
                    41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 12, 1, 35, 18, 1, 35, 25,
                    1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1,
                    35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35,
                    43, 1, 35, 44, 1, 35, 12, 1, 37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34,
                    1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1,
                    37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44, 1, 37, 12, 1, 38, 18, 1, 38,
                    25, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1, 38, 38,
                    1, 38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1,
                    38, 12, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39,
                    38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44,
                    1, 39, 12, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1,
                    40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40,
                    44, 1, 40, 12, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41, 37,
                    1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43, 1,
                    41, 44, 1, 41, 12, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42,
                    37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43,
                    1, 42, 44, 1, 42, 12, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1,
                    43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1, 43, 12, 1, 44, 18, 1, 44,
                    25, 1, 44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44,
                    1, 44, 12, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1,
                    46, 12, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 12, 1, 48,
                    18, 1, 48, 43, 1, 48, 44, 1, 48, 12, 1, 49, 18, 1, 49, 44, 1, 49, 1,
                    1, 119, 2, 1, 119, 11, 1, 119, 15, 1, 119, 1, 1, 115, 2, 1, 115, 11,
                    1, 115, 15, 1, 115, 1, 1, 121, 2, 1, 121, 11, 1, 121, 15, 1, 121, 2,
                    1, 197, 2, 1, 126, 1, 1, 116, 2, 1, 116, 11, 1, 116, 15, 1, 116, 1,
                    1, 117, 2, 1, 117, 11, 1, 117, 15, 1, 117, 0, 1, 193, 1, 1, 193, 2,
                    1, 193, 11, 1, 193, 30, 1, 193, 2, 1, 113, 0, 1, 193, 1, 1, 193, 2,
                    1, 193, 11, 1, 193, 15, 1, 193, 30, 1, 193, 2, 1, 113, 15, 1, 113, 1,
                    1, 109, 2, 1, 109, 11, 1, 109, 13, 1, 109, 15, 1, 109, 16, 1, 109,
                    19, 1, 109, 45, 1, 109, 1, 1, 108, 2, 1, 108, 11, 1, 108, 13, 1, 108,
                    15, 1, 108, 16, 1, 108, 19, 1, 108, 45, 1, 108, 2, 1, 147, 15, 1,
                    147, 2, 1, 148, 15, 1, 148, 15, 1, 154, 16, 1, 154, 19, 1, 202, 15,
                    1, 204, 16, 1, 204, 15, 1, 50, 16, 1, 50, 15, 1, 45, 16, 1, 45, 18,
                    1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1, 45, 15, 1,
                    36, 16, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36, 33, 1, 36,
                    34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40,
                    1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 15, 1, 35, 16, 1,
                    35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35, 34, 1, 35,
                    35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40, 1, 35, 41,
                    1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 15, 1, 37, 16, 1, 37, 18, 1,
                    37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1, 37,
                    38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37, 44,
                    1, 37, 15, 1, 38, 16, 1, 38, 18, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1,
                    38, 35, 1, 38, 36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38,
                    41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 15, 1, 39, 16, 1, 39, 18,
                    1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1,
                    39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39, 15, 1, 40,
                    16, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37, 1, 40, 38,
                    1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1,
                    40, 15, 1, 41, 16, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41, 36, 1, 41,
                    37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42, 1, 41, 43,
                    1, 41, 44, 1, 41, 15, 1, 42, 16, 1, 42, 18, 1, 42, 25, 1, 42, 35, 1,
                    42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42, 41, 1, 42,
                    42, 1, 42, 43, 1, 42, 44, 1, 42, 15, 1, 43, 16, 1, 43, 18, 1, 43, 25,
                    1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43, 44, 1,
                    43, 15, 1, 44, 16, 1, 44, 18, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44,
                    41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 15, 1, 46, 16, 1, 46, 18,
                    1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 15, 1, 47, 16, 1,
                    47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 15, 1, 48, 16, 1, 48,
                    18, 1, 48, 43, 1, 48, 44, 1, 48, 15, 1, 49, 16, 1, 49, 18, 1, 49, 44,
                    1, 49, 15, 1, 155, 16, 1, 155, 16, 1, 206, 19, 1, 203, 15, 1, 205,
                    16, 1, 205, 0, 1, 156, 14, 1, 156, 73, 1, 156, 74, 1, 156, 75, 1,
                    156, 76, 1, 156, 77, 1, 156, 78, 1, 156, 79, 1, 156, 80, 1, 156, 81,
                    1, 156, 82, 1, 156, 83, 1, 156, 84, 1, 156, 85, 1, 156, 86, 1, 156,
                    2, 1, 45, 15, 1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43,
                    1, 45, 44, 1, 45, 2, 1, 36, 15, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1,
                    36, 29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36,
                    38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44,
                    1, 36, 2, 1, 35, 15, 1, 35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1,
                    35, 33, 1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35,
                    39, 1, 35, 40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 2,
                    1, 37, 15, 1, 37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1,
                    37, 36, 1, 37, 37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37,
                    42, 1, 37, 43, 1, 37, 44, 1, 37, 2, 1, 38, 15, 1, 38, 18, 1, 38, 25,
                    1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1, 38, 38, 1,
                    38, 39, 1, 38, 40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38,
                    2, 1, 39, 15, 1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37,
                    1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1,
                    39, 44, 1, 39, 2, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40,
                    36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42,
                    1, 40, 43, 1, 40, 44, 1, 40, 2, 1, 41, 15, 1, 41, 18, 1, 41, 25, 1,
                    41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41,
                    41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 2, 1, 42, 15, 1, 42, 18,
                    1, 42, 25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1,
                    42, 40, 1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 2, 1, 43,
                    15, 1, 43, 18, 1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42,
                    1, 43, 43, 1, 43, 44, 1, 43, 2, 1, 44, 15, 1, 44, 18, 1, 44, 25, 1,
                    44, 37, 1, 44, 38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44,
                    2, 1, 46, 15, 1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44,
                    1, 46, 2, 1, 47, 15, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1,
                    47, 2, 1, 48, 15, 1, 48, 18, 1, 48, 43, 1, 48, 44, 1, 48, 2, 1, 49,
                    15, 1, 49, 18, 1, 49, 44, 1, 49, 14, 1, 50, 15, 1, 50, 14, 1, 45, 15,
                    1, 45, 18, 1, 45, 25, 1, 45, 37, 1, 45, 38, 1, 45, 43, 1, 45, 44, 1,
                    45, 14, 1, 36, 15, 1, 36, 18, 1, 36, 25, 1, 36, 28, 1, 36, 29, 1, 36,
                    33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39,
                    1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44, 1, 36, 14, 1,
                    35, 15, 1, 35, 18, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1, 35,
                    34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35, 40,
                    1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 14, 1, 37, 15, 1,
                    37, 18, 1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37,
                    37, 1, 37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43,
                    1, 37, 44, 1, 37, 14, 1, 38, 15, 1, 38, 18, 1, 38, 25, 1, 38, 33, 1,
                    38, 34, 1, 38, 35, 1, 38, 36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38,
                    40, 1, 38, 41, 1, 38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 14, 1, 39, 15,
                    1, 39, 18, 1, 39, 25, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39, 38, 1,
                    39, 39, 1, 39, 40, 1, 39, 41, 1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39,
                    14, 1, 40, 15, 1, 40, 18, 1, 40, 25, 1, 40, 35, 1, 40, 36, 1, 40, 37,
                    1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 41, 1, 40, 42, 1, 40, 43, 1,
                    40, 44, 1, 40, 14, 1, 41, 15, 1, 41, 18, 1, 41, 25, 1, 41, 35, 1, 41,
                    36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1, 41, 41, 1, 41, 42,
                    1, 41, 43, 1, 41, 44, 1, 41, 14, 1, 42, 15, 1, 42, 18, 1, 42, 25, 1,
                    42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40, 1, 42,
                    41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 14, 1, 43, 15, 1, 43, 18,
                    1, 43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1,
                    43, 44, 1, 43, 14, 1, 44, 15, 1, 44, 18, 1, 44, 25, 1, 44, 37, 1, 44,
                    38, 1, 44, 41, 1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 14, 1, 46, 15,
                    1, 46, 18, 1, 46, 37, 1, 46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 14, 1,
                    47, 15, 1, 47, 18, 1, 47, 38, 1, 47, 43, 1, 47, 44, 1, 47, 14, 1, 48,
                    15, 1, 48, 18, 1, 48, 43, 1, 48, 44, 1, 48, 14, 1, 49, 15, 1, 49, 18,
                    1, 49, 44, 1, 49, 14, 1, 216, 15, 1, 216, 14, 1, 217, 15, 1, 217, 14,
                    1, 161, 15, 1, 161, 0, 1, 193, 1, 1, 193, 30, 1, 193, 0, 1, 186, 1,
                    1, 186, 30, 1, 186, 68, 1, 186, 69, 1, 186, 70, 1, 186, 71, 1, 186,
                    72, 1, 186, 73, 1, 186, 74, 1, 186, 75, 1, 186, 76, 1, 186, 77, 1,
                    186, 78, 1, 186, 79, 1, 186, 80, 1, 186, 81, 1, 186, 82, 1, 186, 83,
                    1, 186, 84, 1, 186, 85, 1, 186, 86, 1, 186, 89, 1, 186, 0, 1, 73, 1,
                    1, 73, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 8, 1, 73, 9,
                    1, 73, 10, 1, 73, 13, 1, 73, 14, 1, 73, 16, 1, 73, 22, 1, 73, 23, 1,
                    73, 24, 1, 73, 25, 1, 73, 26, 1, 73, 27, 1, 73, 28, 1, 73, 29, 1, 73,
                    30, 1, 73, 56, 1, 73, 57, 1, 73, 58, 1, 73, 60, 1, 73, 61, 1, 73, 62,
                    1, 73, 63, 1, 73, 64, 1, 73, 65, 1, 73, 66, 1, 73, 67, 1, 73, 68, 1,
                    73, 69, 1, 73, 70, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73,
                    75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 79, 1, 73, 80, 1, 73, 81,
                    1, 73, 82, 1, 73, 83, 1, 73, 84, 1, 73, 85, 1, 73, 86, 1, 73, 0, 1,
                    74, 1, 1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 8, 1,
                    74, 9, 1, 74, 10, 1, 74, 13, 1, 74, 14, 1, 74, 16, 1, 74, 22, 1, 74,
                    23, 1, 74, 24, 1, 74, 25, 1, 74, 26, 1, 74, 27, 1, 74, 28, 1, 74, 29,
                    1, 74, 30, 1, 74, 56, 1, 74, 57, 1, 74, 58, 1, 74, 60, 1, 74, 61, 1,
                    74, 62, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1, 74, 66, 1, 74, 67, 1, 74,
                    68, 1, 74, 69, 1, 74, 70, 1, 74, 71, 1, 74, 72, 1, 74, 73, 1, 74, 74,
                    1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74, 78, 1, 74, 79, 1, 74, 80, 1,
                    74, 81, 1, 74, 82, 1, 74, 83, 1, 74, 84, 1, 74, 85, 1, 74, 86, 1, 74,
                    14, 1, 175, 0, 1, 136, 1, 2, 7, 136, 11, 1, 7, 15, 1, 7, 16, 2, 7,
                    136, 18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28,
                    1, 7, 29, 1, 7, 30, 2, 7, 136, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1,
                    7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1,
                    7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1,
                    7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1,
                    7, 68, 1, 136, 69, 1, 136, 70, 1, 136, 71, 1, 136, 72, 1, 136, 73, 1,
                    136, 74, 1, 136, 75, 1, 136, 76, 1, 136, 77, 1, 136, 78, 1, 136, 79,
                    1, 136, 80, 1, 136, 81, 1, 136, 82, 1, 136, 83, 1, 136, 84, 1, 136,
                    85, 1, 136, 86, 1, 136, 1, 1, 7, 11, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1,
                    7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1,
                    7, 30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1,
                    7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1,
                    7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1,
                    7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 0, 1, 76, 1, 1,
                    76, 2, 1, 76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 8, 1,
                    76, 9, 1, 76, 10, 1, 76, 13, 1, 76, 14, 1, 76, 16, 1, 76, 22, 1, 76,
                    23, 1, 76, 24, 1, 76, 25, 1, 76, 26, 1, 76, 27, 1, 76, 28, 1, 76, 29,
                    1, 76, 30, 1, 76, 56, 1, 76, 57, 1, 76, 58, 1, 76, 59, 1, 76, 60, 1,
                    76, 61, 1, 76, 62, 1, 76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 66, 1, 76,
                    67, 1, 76, 68, 1, 76, 69, 1, 76, 70, 1, 76, 71, 1, 76, 72, 1, 76, 73,
                    1, 76, 74, 1, 76, 75, 1, 76, 76, 1, 76, 77, 1, 76, 78, 1, 76, 79, 1,
                    76, 80, 1, 76, 81, 1, 76, 82, 1, 76, 83, 1, 76, 84, 1, 76, 85, 1, 76,
                    86, 1, 76, 19, 1, 50, 18, 1, 45, 19, 1, 45, 25, 1, 45, 37, 1, 45, 38,
                    1, 45, 43, 1, 45, 44, 1, 45, 18, 1, 36, 19, 1, 36, 25, 1, 36, 28, 1,
                    36, 29, 1, 36, 33, 1, 36, 34, 1, 36, 35, 1, 36, 36, 1, 36, 37, 1, 36,
                    38, 1, 36, 39, 1, 36, 40, 1, 36, 41, 1, 36, 42, 1, 36, 43, 1, 36, 44,
                    1, 36, 18, 1, 35, 19, 1, 35, 25, 1, 35, 28, 1, 35, 29, 1, 35, 33, 1,
                    35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1, 35,
                    40, 1, 35, 41, 1, 35, 42, 1, 35, 43, 1, 35, 44, 1, 35, 18, 1, 37, 19,
                    1, 37, 25, 1, 37, 33, 1, 37, 34, 1, 37, 35, 1, 37, 36, 1, 37, 37, 1,
                    37, 38, 1, 37, 39, 1, 37, 40, 1, 37, 41, 1, 37, 42, 1, 37, 43, 1, 37,
                    44, 1, 37, 18, 1, 38, 19, 1, 38, 25, 1, 38, 33, 1, 38, 34, 1, 38, 35,
                    1, 38, 36, 1, 38, 37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 41, 1,
                    38, 42, 1, 38, 43, 1, 38, 44, 1, 38, 18, 1, 39, 19, 1, 39, 25, 1, 39,
                    35, 1, 39, 36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40, 1, 39, 41,
                    1, 39, 42, 1, 39, 43, 1, 39, 44, 1, 39, 18, 1, 40, 19, 1, 40, 25, 1,
                    40, 35, 1, 40, 36, 1, 40, 37, 1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40,
                    41, 1, 40, 42, 1, 40, 43, 1, 40, 44, 1, 40, 18, 1, 41, 19, 1, 41, 25,
                    1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1,
                    41, 41, 1, 41, 42, 1, 41, 43, 1, 41, 44, 1, 41, 18, 1, 42, 19, 1, 42,
                    25, 1, 42, 35, 1, 42, 36, 1, 42, 37, 1, 42, 38, 1, 42, 39, 1, 42, 40,
                    1, 42, 41, 1, 42, 42, 1, 42, 43, 1, 42, 44, 1, 42, 18, 1, 43, 19, 1,
                    43, 25, 1, 43, 37, 1, 43, 38, 1, 43, 41, 1, 43, 42, 1, 43, 43, 1, 43,
                    44, 1, 43, 18, 1, 44, 19, 1, 44, 25, 1, 44, 37, 1, 44, 38, 1, 44, 41,
                    1, 44, 42, 1, 44, 43, 1, 44, 44, 1, 44, 18, 1, 46, 19, 1, 46, 37, 1,
                    46, 38, 1, 46, 43, 1, 46, 44, 1, 46, 18, 1, 47, 19, 1, 47, 38, 1, 47,
                    43, 1, 47, 44, 1, 47, 18, 1, 48, 19, 1, 48, 43, 1, 48, 44, 1, 48, 18,
                    1, 49, 19, 1, 49, 44, 1, 49, 1, 1, 7, 11, 1, 7, 15, 1, 7, 16, 1, 7,
                    18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7,
                    29, 1, 7, 30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7,
                    36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7,
                    43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7,
                    50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 1, 1, 7,
                    11, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1, 7,
                    23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30, 1, 7, 31, 1, 7, 32, 1, 7,
                    33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38, 1, 7, 39, 1, 7,
                    40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 46, 1, 7,
                    47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52, 1, 7, 53, 1, 7,
                    54, 1, 7, 55, 1, 7, 1, 1, 7, 11, 1, 7, 15, 1, 7, 16, 1, 7, 18, 1, 7,
                    20, 1, 7, 21, 1, 7, 22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7,
                    30, 1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7,
                    37, 1, 7, 38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7,
                    44, 1, 7, 45, 1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7,
                    51, 1, 7, 52, 1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 0, 1, 136, 1, 2, 7,
                    136, 11, 1, 7, 15, 1, 7, 16, 2, 7, 136, 18, 1, 7, 20, 1, 7, 21, 1, 7,
                    22, 1, 7, 23, 1, 7, 25, 1, 7, 28, 1, 7, 29, 1, 7, 30, 2, 7, 136, 31,
                    1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7, 38,
                    1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 43, 1, 7, 44, 1, 7, 45,
                    1, 7, 46, 1, 7, 47, 1, 7, 48, 1, 7, 49, 1, 7, 50, 1, 7, 51, 1, 7, 52,
                    1, 7, 53, 1, 7, 54, 1, 7, 55, 1, 7, 68, 1, 136, 69, 1, 136, 70, 1,
                    136, 71, 1, 136, 72, 1, 136, 73, 1, 136, 74, 1, 136, 75, 1, 136, 76,
                    1, 136, 77, 1, 136, 78, 1, 136, 79, 1, 136, 80, 1, 136, 81, 1, 136,
                    82, 1, 136, 83, 1, 136, 84, 1, 136, 85, 1, 136, 86, 1, 136, 15, 1,
                    29, 16, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29,
                    31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37,
                    1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29, 43, 1,
                    29, 44, 1, 29, 0, 1, 77, 1, 1, 77, 2, 1, 77, 3, 1, 77, 4, 1, 77, 5,
                    1, 77, 6, 1, 77, 7, 1, 77, 8, 1, 77, 9, 1, 77, 10, 1, 77, 13, 1, 77,
                    14, 1, 77, 16, 1, 77, 22, 1, 77, 23, 1, 77, 24, 1, 77, 25, 1, 77, 26,
                    1, 77, 27, 1, 77, 28, 1, 77, 29, 1, 77, 30, 1, 77, 56, 1, 77, 57, 1,
                    77, 58, 1, 77, 59, 1, 77, 60, 1, 77, 61, 1, 77, 62, 1, 77, 63, 1, 77,
                    64, 1, 77, 65, 1, 77, 66, 1, 77, 67, 1, 77, 68, 1, 77, 69, 1, 77, 70,
                    1, 77, 71, 1, 77, 72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1,
                    77, 77, 1, 77, 78, 1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 82, 1, 77,
                    83, 1, 77, 84, 1, 77, 85, 1, 77, 86, 1, 77, 2, 1, 177, 2, 1, 176, 0,
                    1, 86, 1, 1, 86, 3, 1, 86, 4, 1, 86, 5, 1, 86, 6, 1, 86, 7, 1, 86, 8,
                    1, 86, 9, 1, 86, 10, 1, 86, 13, 1, 86, 14, 1, 86, 16, 1, 86, 22, 1,
                    86, 23, 1, 86, 24, 1, 86, 25, 1, 86, 26, 1, 86, 27, 1, 86, 28, 1, 86,
                    29, 1, 86, 30, 1, 86, 56, 1, 86, 57, 1, 86, 58, 1, 86, 59, 1, 86, 60,
                    1, 86, 61, 1, 86, 62, 1, 86, 63, 1, 86, 64, 1, 86, 65, 1, 86, 66, 1,
                    86, 67, 1, 86, 68, 1, 86, 69, 1, 86, 70, 1, 86, 71, 1, 86, 72, 1, 86,
                    73, 1, 86, 74, 1, 86, 75, 1, 86, 76, 1, 86, 77, 1, 86, 78, 1, 86, 79,
                    1, 86, 80, 1, 86, 81, 1, 86, 82, 1, 86, 83, 1, 86, 84, 1, 86, 85, 1,
                    86, 86, 1, 86, 0, 1, 87, 1, 1, 87, 3, 1, 87, 4, 1, 87, 5, 1, 87, 6,
                    1, 87, 7, 1, 87, 8, 1, 87, 9, 1, 87, 10, 1, 87, 13, 1, 87, 14, 1, 87,
                    16, 1, 87, 22, 1, 87, 23, 1, 87, 24, 1, 87, 25, 1, 87, 26, 1, 87, 27,
                    1, 87, 28, 1, 87, 29, 1, 87, 30, 1, 87, 56, 1, 87, 57, 1, 87, 58, 1,
                    87, 59, 1, 87, 60, 1, 87, 61, 1, 87, 62, 1, 87, 63, 1, 87, 64, 1, 87,
                    65, 1, 87, 66, 1, 87, 67, 1, 87, 68, 1, 87, 69, 1, 87, 70, 1, 87, 71,
                    1, 87, 72, 1, 87, 73, 1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1,
                    87, 78, 1, 87, 79, 1, 87, 80, 1, 87, 81, 1, 87, 82, 1, 87, 83, 1, 87,
                    84, 1, 87, 85, 1, 87, 86, 1, 87, 0, 1, 88, 1, 1, 88, 3, 1, 88, 4, 1,
                    88, 5, 1, 88, 6, 1, 88, 7, 1, 88, 8, 1, 88, 9, 1, 88, 10, 1, 88, 13,
                    1, 88, 14, 1, 88, 16, 1, 88, 22, 1, 88, 23, 1, 88, 24, 1, 88, 25, 1,
                    88, 26, 1, 88, 27, 1, 88, 28, 1, 88, 29, 1, 88, 30, 1, 88, 56, 1, 88,
                    57, 1, 88, 58, 1, 88, 59, 1, 88, 60, 1, 88, 61, 1, 88, 62, 1, 88, 63,
                    1, 88, 64, 1, 88, 65, 1, 88, 66, 1, 88, 67, 1, 88, 68, 1, 88, 69, 1,
                    88, 70, 1, 88, 71, 1, 88, 72, 1, 88, 73, 1, 88, 74, 1, 88, 75, 1, 88,
                    76, 1, 88, 77, 1, 88, 78, 1, 88, 79, 1, 88, 80, 1, 88, 81, 1, 88, 82,
                    1, 88, 83, 1, 88, 84, 1, 88, 85, 1, 88, 86, 1, 88, 16, 1, 177, 16, 1,
                    176, 0, 1, 89, 1, 1, 89, 3, 1, 89, 4, 1, 89, 5, 1, 89, 6, 1, 89, 7,
                    1, 89, 8, 1, 89, 9, 1, 89, 10, 1, 89, 13, 1, 89, 14, 1, 89, 16, 1,
                    89, 22, 1, 89, 23, 1, 89, 24, 1, 89, 25, 1, 89, 26, 1, 89, 27, 1, 89,
                    28, 1, 89, 29, 1, 89, 30, 1, 89, 56, 1, 89, 57, 1, 89, 58, 1, 89, 59,
                    1, 89, 60, 1, 89, 61, 1, 89, 62, 1, 89, 63, 1, 89, 64, 1, 89, 65, 1,
                    89, 66, 1, 89, 67, 1, 89, 68, 1, 89, 69, 1, 89, 70, 1, 89, 71, 1, 89,
                    72, 1, 89, 73, 1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78,
                    1, 89, 79, 1, 89, 80, 1, 89, 81, 1, 89, 82, 1, 89, 83, 1, 89, 84, 1,
                    89, 85, 1, 89, 86, 1, 89, 0, 1, 84, 1, 1, 84, 3, 1, 84, 4, 1, 84, 5,
                    1, 84, 6, 1, 84, 7, 1, 84, 8, 1, 84, 9, 1, 84, 10, 1, 84, 13, 1, 84,
                    14, 1, 84, 16, 1, 84, 22, 1, 84, 23, 1, 84, 24, 1, 84, 25, 1, 84, 26,
                    1, 84, 27, 1, 84, 28, 1, 84, 29, 1, 84, 30, 1, 84, 56, 1, 84, 57, 1,
                    84, 58, 1, 84, 59, 1, 84, 60, 1, 84, 61, 1, 84, 62, 1, 84, 63, 1, 84,
                    64, 1, 84, 65, 1, 84, 66, 1, 84, 67, 1, 84, 68, 1, 84, 69, 1, 84, 70,
                    1, 84, 71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1, 84, 75, 1, 84, 76, 1,
                    84, 77, 1, 84, 78, 1, 84, 79, 1, 84, 80, 1, 84, 81, 1, 84, 82, 1, 84,
                    83, 1, 84, 84, 1, 84, 85, 1, 84, 86, 1, 84, 2, 1, 177, 0, 1, 172, 1,
                    1, 172, 3, 1, 172, 4, 1, 172, 5, 1, 172, 6, 1, 172, 7, 1, 172, 8, 1,
                    172, 9, 1, 172, 10, 1, 172, 13, 1, 172, 14, 1, 172, 16, 1, 172, 22,
                    1, 172, 23, 1, 172, 24, 1, 172, 25, 1, 172, 26, 1, 172, 27, 1, 172,
                    28, 1, 172, 29, 1, 172, 30, 1, 172, 56, 1, 172, 57, 1, 172, 58, 1,
                    172, 60, 1, 172, 61, 1, 172, 62, 1, 172, 63, 1, 172, 64, 1, 172, 65,
                    1, 172, 66, 1, 172, 67, 1, 172, 68, 1, 172, 69, 1, 172, 70, 1, 172,
                    71, 1, 172, 72, 1, 172, 73, 1, 172, 74, 1, 172, 75, 1, 172, 76, 1,
                    172, 77, 1, 172, 78, 1, 172, 79, 1, 172, 80, 1, 172, 81, 1, 172, 82,
                    1, 172, 83, 1, 172, 84, 1, 172, 85, 1, 172, 86, 1, 172, 14, 1, 174,
                    0, 1, 173, 1, 1, 173, 3, 1, 173, 4, 1, 173, 5, 1, 173, 6, 1, 173, 7,
                    1, 173, 8, 1, 173, 9, 1, 173, 10, 1, 173, 13, 1, 173, 14, 1, 173, 16,
                    1, 173, 22, 1, 173, 23, 1, 173, 24, 1, 173, 25, 1, 173, 26, 1, 173,
                    27, 1, 173, 28, 1, 173, 29, 1, 173, 30, 1, 173, 56, 1, 173, 57, 1,
                    173, 58, 1, 173, 60, 1, 173, 61, 1, 173, 62, 1, 173, 63, 1, 173, 64,
                    1, 173, 65, 1, 173, 66, 1, 173, 67, 1, 173, 68, 1, 173, 69, 1, 173,
                    70, 1, 173, 71, 1, 173, 72, 1, 173, 73, 1, 173, 74, 1, 173, 75, 1,
                    173, 76, 1, 173, 77, 1, 173, 78, 1, 173, 79, 1, 173, 80, 1, 173, 81,
                    1, 173, 82, 1, 173, 83, 1, 173, 84, 1, 173, 85, 1, 173, 86, 1, 173,
                    16, 1, 185, 0, 1, 193, 1, 1, 193, 30, 1, 193, 15, 1, 221, 16, 1, 221,
                    14, 1, 29, 15, 1, 29, 18, 1, 29, 25, 1, 29, 28, 1, 29, 29, 1, 29, 30,
                    1, 29, 31, 1, 29, 32, 1, 29, 33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1,
                    29, 37, 1, 29, 38, 1, 29, 39, 1, 29, 40, 1, 29, 41, 1, 29, 42, 1, 29,
                    43, 1, 29, 44, 1, 29, 14, 1, 167, 15, 1, 167, 14, 1, 169, 2147483663,
                    1, 169, 14, 1, 168, 15, 1, 168, 14, 1, 171, 14, 1, 67, 15, 1, 67, 16,
                    1, 67, 15, 1, 219, 16, 1, 219, 15, 1, 220, 16, 1, 220, 15, 1, 162,
                    16, 1, 162, 15, 1, 181, 16, 1, 181, 16, 1, 183, 15, 1, 182, 16, 1,
                    182, 16, 1, 184, 0, 1, 90, 1, 1, 90, 3, 1, 90, 4, 1, 90, 5, 1, 90, 6,
                    1, 90, 7, 1, 90, 8, 1, 90, 9, 1, 90, 10, 1, 90, 13, 1, 90, 14, 1, 90,
                    16, 1, 90, 22, 1, 90, 23, 1, 90, 24, 1, 90, 25, 1, 90, 26, 1, 90, 27,
                    1, 90, 28, 1, 90, 29, 1, 90, 30, 1, 90, 56, 1, 90, 57, 1, 90, 58, 1,
                    90, 60, 1, 90, 61, 1, 90, 62, 1, 90, 63, 1, 90, 64, 1, 90, 65, 1, 90,
                    66, 1, 90, 67, 1, 90, 68, 1, 90, 69, 1, 90, 70, 1, 90, 71, 1, 90, 72,
                    1, 90, 73, 1, 90, 74, 1, 90, 75, 1, 90, 76, 1, 90, 77, 1, 90, 78, 1,
                    90, 79, 1, 90, 80, 1, 90, 81, 1, 90, 82, 1, 90, 83, 1, 90, 84, 1, 90,
                    85, 1, 90, 86, 1, 90, 89, 1, 90, 0, 1, 75, 1, 1, 75, 3, 1, 75, 4, 1,
                    75, 5, 1, 75, 6, 1, 75, 7, 1, 75, 8, 1, 75, 9, 1, 75, 10, 1, 75, 13,
                    1, 75, 14, 1, 75, 16, 1, 75, 22, 1, 75, 23, 1, 75, 24, 1, 75, 25, 1,
                    75, 26, 1, 75, 27, 1, 75, 28, 1, 75, 29, 1, 75, 30, 1, 75, 56, 1, 75,
                    57, 1, 75, 58, 1, 75, 59, 1, 75, 60, 1, 75, 61, 1, 75, 62, 1, 75, 63,
                    1, 75, 64, 1, 75, 65, 1, 75, 66, 1, 75, 67, 1, 75, 68, 1, 75, 69, 1,
                    75, 70, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75, 1, 75,
                    76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1, 75, 82,
                    1, 75, 83, 1, 75, 84, 1, 75, 85, 1, 75, 86, 1, 75, 89, 1, 75, 0, 1,
                    85, 1, 1, 85, 3, 1, 85, 4, 1, 85, 5, 1, 85, 6, 1, 85, 7, 1, 85, 8, 1,
                    85, 9, 1, 85, 10, 1, 85, 13, 1, 85, 14, 1, 85, 16, 1, 85, 22, 1, 85,
                    23, 1, 85, 24, 1, 85, 25, 1, 85, 26, 1, 85, 27, 1, 85, 28, 1, 85, 29,
                    1, 85, 30, 1, 85, 56, 1, 85, 57, 1, 85, 58, 1, 85, 59, 1, 85, 60, 1,
                    85, 61, 1, 85, 62, 1, 85, 63, 1, 85, 64, 1, 85, 65, 1, 85, 66, 1, 85,
                    67, 1, 85, 68, 1, 85, 69, 1, 85, 70, 1, 85, 71, 1, 85, 72, 1, 85, 73,
                    1, 85, 74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85, 79, 1,
                    85, 80, 1, 85, 81, 1, 85, 82, 1, 85, 83, 1, 85, 84, 1, 85, 85, 1, 85,
                    86, 1, 85, 0, 1, 83, 1, 1, 83, 3, 1, 83, 4, 1, 83, 5, 1, 83, 6, 1,
                    83, 7, 1, 83, 8, 1, 83, 9, 1, 83, 10, 1, 83, 13, 1, 83, 14, 1, 83,
                    16, 1, 83, 22, 1, 83, 23, 1, 83, 24, 1, 83, 25, 1, 83, 26, 1, 83, 27,
                    1, 83, 28, 1, 83, 29, 1, 83, 30, 1, 83, 56, 1, 83, 57, 1, 83, 58, 1,
                    83, 59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64, 1, 83,
                    65, 1, 83, 66, 1, 83, 67, 1, 83, 68, 1, 83, 69, 1, 83, 70, 1, 83, 71,
                    1, 83, 72, 1, 83, 73, 1, 83, 74, 1, 83, 75, 1, 83, 76, 1, 83, 77, 1,
                    83, 78, 1, 83, 79, 1, 83, 80, 1, 83, 81, 1, 83, 82, 1, 83, 83, 1, 83,
                    84, 1, 83, 85, 1, 83, 86, 1, 83, 0, 1, 80, 1, 1, 80, 3, 1, 80, 4, 1,
                    80, 5, 1, 80, 6, 1, 80, 7, 1, 80, 8, 1, 80, 9, 1, 80, 10, 1, 80, 13,
                    1, 80, 14, 1, 80, 16, 1, 80, 22, 1, 80, 23, 1, 80, 24, 1, 80, 25, 1,
                    80, 26, 1, 80, 27, 1, 80, 28, 1, 80, 29, 1, 80, 30, 1, 80, 56, 1, 80,
                    57, 1, 80, 58, 1, 80, 59, 1, 80, 60, 1, 80, 61, 1, 80, 62, 1, 80, 63,
                    1, 80, 64, 1, 80, 65, 1, 80, 66, 1, 80, 67, 1, 80, 68, 1, 80, 69, 1,
                    80, 70, 1, 80, 71, 1, 80, 72, 1, 80, 73, 1, 80, 74, 1, 80, 75, 1, 80,
                    76, 1, 80, 77, 1, 80, 78, 1, 80, 79, 1, 80, 80, 1, 80, 81, 1, 80, 82,
                    1, 80, 83, 1, 80, 84, 1, 80, 85, 1, 80, 86, 1, 80, 2, 1, 177, 61, 1,
                    78, 0, 1, 79, 1, 1, 79, 3, 1, 79, 4, 1, 79, 5, 1, 79, 6, 1, 79, 7, 1,
                    79, 8, 1, 79, 9, 1, 79, 10, 1, 79, 13, 1, 79, 14, 1, 79, 16, 1, 79,
                    22, 1, 79, 23, 1, 79, 24, 1, 79, 25, 1, 79, 26, 1, 79, 27, 1, 79, 28,
                    1, 79, 29, 1, 79, 30, 1, 79, 56, 1, 79, 57, 1, 79, 58, 1, 79, 59, 1,
                    79, 60, 1, 79, 61, 1, 79, 62, 1, 79, 63, 1, 79, 64, 1, 79, 65, 1, 79,
                    66, 1, 79, 67, 1, 79, 68, 1, 79, 69, 1, 79, 70, 1, 79, 71, 1, 79, 72,
                    1, 79, 73, 1, 79, 74, 1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1,
                    79, 79, 1, 79, 80, 1, 79, 81, 1, 79, 82, 1, 79, 83, 1, 79, 84, 1, 79,
                    85, 1, 79, 86, 1, 79, 0, 1, 70, 1, 1, 70, 3, 1, 70, 4, 1, 70, 5, 1,
                    70, 6, 1, 70, 7, 1, 70, 8, 1, 70, 9, 1, 70, 10, 1, 70, 13, 1, 70, 14,
                    1, 70, 16, 1, 70, 22, 1, 70, 23, 1, 70, 24, 1, 70, 25, 1, 70, 26, 1,
                    70, 27, 1, 70, 28, 1, 70, 29, 1, 70, 30, 1, 70, 56, 1, 70, 57, 1, 70,
                    58, 1, 70, 59, 1, 70, 60, 1, 70, 61, 1, 70, 62, 1, 70, 63, 1, 70, 64,
                    1, 70, 65, 1, 70, 66, 1, 70, 67, 1, 70, 68, 1, 70, 69, 1, 70, 70, 1,
                    70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
                    77, 1, 70, 78, 1, 70, 79, 1, 70, 80, 1, 70, 81, 1, 70, 82, 1, 70, 83,
                    1, 70, 84, 1, 70, 85, 1, 70, 86, 1, 70, 0, 1, 69, 1, 1, 69, 3, 1, 69,
                    4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 8, 1, 69, 9, 1, 69, 10, 1,
                    69, 13, 1, 69, 14, 1, 69, 16, 1, 69, 22, 1, 69, 23, 1, 69, 24, 1, 69,
                    25, 1, 69, 26, 1, 69, 27, 1, 69, 28, 1, 69, 29, 1, 69, 30, 1, 69, 56,
                    1, 69, 57, 1, 69, 58, 1, 69, 59, 1, 69, 60, 1, 69, 61, 1, 69, 62, 1,
                    69, 63, 1, 69, 64, 1, 69, 65, 1, 69, 66, 1, 69, 67, 1, 69, 68, 1, 69,
                    69, 1, 69, 70, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75,
                    1, 69, 76, 1, 69, 77, 1, 69, 78, 1, 69, 79, 1, 69, 80, 1, 69, 81, 1,
                    69, 82, 1, 69, 83, 1, 69, 84, 1, 69, 85, 1, 69, 86, 1, 69, 0, 1, 68,
                    1, 1, 68, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7, 1, 68, 8, 1, 68,
                    9, 1, 68, 10, 1, 68, 13, 1, 68, 14, 1, 68, 16, 1, 68, 22, 1, 68, 23,
                    1, 68, 24, 1, 68, 25, 1, 68, 26, 1, 68, 27, 1, 68, 28, 1, 68, 29, 1,
                    68, 30, 1, 68, 56, 1, 68, 57, 1, 68, 58, 1, 68, 59, 1, 68, 60, 1, 68,
                    61, 1, 68, 62, 1, 68, 63, 1, 68, 64, 1, 68, 65, 1, 68, 66, 1, 68, 67,
                    1, 68, 68, 1, 68, 69, 1, 68, 70, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 77, 1, 68, 78, 1, 68, 79, 1, 68,
                    80, 1, 68, 81, 1, 68, 82, 1, 68, 83, 1, 68, 84, 1, 68, 85, 1, 68, 86,
                    1, 68, 61, 1, 78, 2, 1, 177, 0, 1, 78, 1, 1, 78, 3, 1, 78, 4, 1, 78,
                    5, 1, 78, 6, 1, 78, 7, 1, 78, 8, 1, 78, 9, 1, 78, 10, 1, 78, 13, 1,
                    78, 14, 1, 78, 16, 1, 78, 22, 1, 78, 23, 1, 78, 24, 1, 78, 25, 1, 78,
                    26, 1, 78, 27, 1, 78, 28, 1, 78, 29, 1, 78, 30, 1, 78, 56, 1, 78, 57,
                    1, 78, 58, 1, 78, 60, 1, 78, 61, 1, 78, 62, 1, 78, 63, 1, 78, 64, 1,
                    78, 65, 1, 78, 66, 1, 78, 67, 1, 78, 68, 1, 78, 69, 1, 78, 70, 1, 78,
                    71, 1, 78, 72, 1, 78, 73, 1, 78, 74, 1, 78, 75, 1, 78, 76, 1, 78, 77,
                    1, 78, 78, 1, 78, 79, 1, 78, 80, 1, 78, 81, 1, 78, 82, 1, 78, 83, 1,
                    78, 84, 1, 78, 85, 1, 78, 86, 1, 78, 0, 1, 78, 1, 1, 78, 3, 1, 78, 4,
                    1, 78, 5, 1, 78, 6, 1, 78, 7, 1, 78, 8, 1, 78, 9, 1, 78, 10, 1, 78,
                    13, 1, 78, 14, 1, 78, 16, 1, 78, 22, 1, 78, 23, 1, 78, 24, 1, 78, 25,
                    1, 78, 26, 1, 78, 27, 1, 78, 28, 1, 78, 29, 1, 78, 30, 1, 78, 56, 1,
                    78, 57, 1, 78, 58, 1, 78, 60, 1, 78, 61, 1, 78, 62, 1, 78, 63, 1, 78,
                    64, 1, 78, 65, 1, 78, 66, 1, 78, 67, 1, 78, 68, 1, 78, 69, 1, 78, 70,
                    1, 78, 71, 1, 78, 72, 1, 78, 73, 1, 78, 74, 1, 78, 75, 1, 78, 76, 1,
                    78, 77, 1, 78, 78, 1, 78, 79, 1, 78, 80, 1, 78, 81, 1, 78, 82, 1, 78,
                    83, 1, 78, 84, 1, 78, 85, 1, 78, 86, 1, 78, 0, 1, 92, 1, 1, 92, 30,
                    1, 92, 68, 1, 92, 69, 1, 92, 70, 1, 92, 71, 1, 92, 72, 1, 92, 73, 1,
                    92, 74, 1, 92, 75, 1, 92, 76, 1, 92, 77, 1, 92, 78, 1, 92, 79, 1, 92,
                    80, 1, 92, 81, 1, 92, 82, 1, 92, 83, 1, 92, 84, 1, 92, 85, 1, 92, 86,
                    1, 92, 89, 1, 92, 16, 1, 185, 0, 1, 193, 1, 1, 193, 30, 1, 193, 15,
                    1, 221, 16, 1, 221, 0, 1, 91, 1, 1, 91, 30, 1, 91, 68, 1, 91, 69, 1,
                    91, 70, 1, 91, 71, 1, 91, 72, 1, 91, 73, 1, 91, 74, 1, 91, 75, 1, 91,
                    76, 1, 91, 77, 1, 91, 78, 1, 91, 79, 1, 91, 80, 1, 91, 81, 1, 91, 82,
                    1, 91, 83, 1, 91, 84, 1, 91, 85, 1, 91, 86, 1, 91, 89, 1, 91, 89, 1,
                    188, 0, 1, 187, 1, 1, 187, 30, 1, 187, 68, 1, 187, 69, 1, 187, 70, 1,
                    187, 71, 1, 187, 72, 1, 187, 73, 1, 187, 74, 1, 187, 75, 1, 187, 76,
                    1, 187, 77, 1, 187, 78, 1, 187, 79, 1, 187, 80, 1, 187, 81, 1, 187,
                    82, 1, 187, 83, 1, 187, 84, 1, 187, 85, 1, 187, 86, 1, 187, 89, 1,
                    187, 89, 1, 101,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 3, 79, 79, 103, 112, 193, 274, 298, 316, 340, 340, 358, 376,
                    376, 457, 481, 559, 637, 715, 793, 871, 952, 1033, 1114, 1195, 1276,
                    1357, 1438, 1519, 1600, 1606, 1612, 1615, 1699, 1699, 1699, 1705,
                    1705, 1831, 1831, 1994, 1994, 2120, 2246, 2372, 2498, 2624, 2750,
                    2876, 3002, 3002, 3002, 3002, 3002, 3002, 3002, 3002, 3002, 3002,
                    3002, 3002, 3002, 3110, 3113, 3176, 3176, 3182, 3182, 3182, 3188,
                    3194, 3194, 3200, 3203, 3203, 3284, 3284, 3410, 3410, 3425, 3485,
                    3545, 3545, 3545, 3605, 3608, 3692, 3692, 3695, 3743, 3824, 3905,
                    3923, 3983, 3986, 3986, 4010, 4019, 4019, 4097, 4175, 4253, 4331,
                    4337, 4337, 4361, 4364, 4412, 4412, 4493, 4514, 4592, 4598, 4598,
                    4676, 4688, 4688, 4688, 4688, 4688, 4688, 4688, 4688, 4688, 4796,
                    4799, 4799, 4811, 4814, 4820, 4826, 4826, 4838, 4838, 4850, 4856,
                    4856, 4862, 4865, 4865, 4868, 4868, 4880, 4880, 4880, 4880, 4880,
                    4880, 4880, 4886, 4889, 4889, 4895, 4895, 5021, 5021, 5021, 5021,
                    5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021,
                    5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021, 5021,
                    5084, 5084, 5090, 5090, 5090, 5090, 5090, 5090, 5090, 5090, 5090,
                    5090, 5090, 5090, 5090, 5090, 5090, 5216, 5216, 5216, 5342, 5342,
                    5468, 5594, 5720, 5828, 5936, 6044, 6152, 6260, 6368, 6476, 6584,
                    6692, 6800, 6863, 6863, 6869, 6869, 6869, 6869, 6869, 6869, 6869,
                    6869, 6869, 6869, 6869, 6869, 6869, 6869, 6887, 6887, 6911, 6911,
                    6965, 6965, 7040, 7040, 7115, 7115, 7190, 7190, 7244, 7244, 7292,
                    7292, 7340, 7340, 7382, 7382, 7424, 7424, 7466, 7466, 7508, 7508,
                    7538, 7538, 7568, 7568, 7589, 7589, 7607, 7607, 7622, 7622, 7634,
                    7652, 7652, 7670, 7670, 7688, 7688, 7706, 7706, 7724, 7724, 7742,
                    7742, 7760, 7760, 7778, 7778, 7796, 7796, 7814, 7814, 7832, 7832,
                    7832, 7832, 7856, 7856, 7910, 7910, 7910, 7910, 7910, 7964, 7964,
                    8012, 8012, 8060, 8060, 8102, 8102, 8144, 8144, 8186, 8186, 8228,
                    8228, 8258, 8258, 8288, 8288, 8309, 8309, 8327, 8327, 8342, 8342,
                    8354, 8354, 8354, 8354, 8354, 8354, 8354, 8354, 8354, 8354, 8354,
                    8357, 8357, 8357, 8357, 8357, 8378, 8378, 8429, 8429, 8429, 8429,
                    8429, 8480, 8480, 8525, 8525, 8570, 8570, 8609, 8609, 8648, 8648,
                    8687, 8687, 8726, 8726, 8753, 8753, 8780, 8780, 8798, 8798, 8813,
                    8813, 8825, 8825, 8834, 8834, 8846, 8846, 8858, 8858, 8870, 8873,
                    8876, 8888, 8888, 8900, 8915, 8918, 8936, 8942, 8942, 8966, 8966,
                    8990, 8996, 9002, 9011, 9017, 9017, 9017, 9017, 9017, 9017, 9017,
                    9017, 9017, 9017, 9017, 9017, 9017, 9017, 9017, 9023, 9023, 9023,
                    9023, 9023, 9047, 9047, 9101, 9101, 9101, 9101, 9101, 9155, 9155,
                    9203, 9203, 9251, 9251, 9293, 9293, 9335, 9335, 9377, 9377, 9419,
                    9419, 9449, 9449, 9479, 9479, 9500, 9500, 9518, 9518, 9533, 9533,
                    9545, 9551, 9554, 9557, 9563, 9563, 9611, 9611, 9611, 9611, 9611,
                    9611, 9611, 9611, 9611, 9611, 9611, 9611, 9611, 9611, 9611, 9635,
                    9635, 9689, 9689, 9689, 9689, 9689, 9743, 9743, 9791, 9791, 9839,
                    9839, 9881, 9881, 9923, 9923, 9965, 9965, 10007, 10007, 10037, 10037,
                    10067, 10067, 10088, 10088, 10106, 10106, 10121, 10121, 10133, 10133,
                    10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133,
                    10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133, 10133,
                    10133, 10133, 10139, 10139, 10139, 10139, 10139, 10163, 10163, 10217,
                    10217, 10217, 10217, 10217, 10271, 10271, 10319, 10319, 10367, 10367,
                    10409, 10409, 10451, 10451, 10493, 10493, 10535, 10535, 10565, 10565,
                    10595, 10595, 10616, 10616, 10634, 10634, 10649, 10649, 10661, 10667,
                    10673, 10679, 10688, 10688, 10757, 10757, 10757, 10757, 10913, 11069,
                    11072, 11249, 11249, 11363, 11525, 11525, 11525, 11525, 11525, 11525,
                    11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525,
                    11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525, 11525,
                    11528, 11528, 11528, 11528, 11528, 11549, 11549, 11600, 11600, 11600,
                    11600, 11600, 11651, 11651, 11696, 11696, 11741, 11741, 11780, 11780,
                    11819, 11819, 11858, 11858, 11897, 11897, 11924, 11924, 11951, 11951,
                    11969, 11969, 11984, 11984, 11996, 11996, 12005, 12005, 12005, 12005,
                    12005, 12005, 12005, 12005, 12005, 12119, 12119, 12119, 12119, 12119,
                    12119, 12119, 12119, 12119, 12119, 12119, 12119, 12119, 12119, 12119,
                    12119, 12119, 12119, 12119, 12119, 12233, 12233, 12233, 12233, 12233,
                    12233, 12233, 12233, 12233, 12233, 12233, 12347, 12347, 12347, 12347,
                    12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347,
                    12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347, 12347,
                    12347, 12347, 12347, 12347, 12347, 12524, 12587, 12587, 12587, 12587,
                    12587, 12587, 12587, 12587, 12587, 12587, 12587, 12587, 12587, 12587,
                    12749, 12749, 12752, 12755, 12755, 12755, 12755, 12914, 12914, 13073,
                    13073, 13232, 13235, 13238, 13238, 13397, 13397, 13397, 13397, 13397,
                    13397, 13397, 13397, 13397, 13397, 13397, 13397, 13397, 13556, 13556,
                    13556, 13556, 13559, 13559, 13559, 13715, 13718, 13874, 13877, 13886,
                    13886, 13892, 13892, 13892, 13892, 13892, 13892, 13892, 13892, 13892,
                    13892, 13892, 13892, 13892, 13892, 13892, 13955, 13955, 13955, 13955,
                    13955, 13955, 13955, 13955, 13955, 13955, 13955, 13955, 13961, 13967,
                    13967, 13973, 13976, 13976, 13985, 13991, 13997, 14003, 14009, 14012,
                    14012, 14018, 14021, 14021, 14180, 14180, 14342, 14501, 14660, 14819,
                    14819, 14819, 14819, 14822, 14822, 14822, 14825, 14825, 14984, 15143,
                    15302, 15461, 15464, 15464, 15464, 15464, 15464, 15467, 15467, 15467,
                    15623, 15623, 15779, 15779, 15848, 15851, 15860, 15860, 15866, 15935,
                    15938, 16007, 16010,
                ];
                let num_rules = 223usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 842usize;
                let mut state_rows = Vec::with_capacity(num_states);
                for i in 0..num_states {
                    let term_start = SHIFT_TERM_OFFSETS[i] as usize;
                    let term_end = SHIFT_TERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_term = Vec::with_capacity(
                        term_end - term_start,
                    );
                    for idx in term_start..term_end {
                        let val = SHIFT_TERM_DATA[idx];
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
                    let nonterm_start = SHIFT_NONTERM_OFFSETS[i] as usize;
                    let nonterm_end = SHIFT_NONTERM_OFFSETS[i + 1] as usize;
                    let mut shift_goto_map_nonterm = Vec::with_capacity(
                        nonterm_end - nonterm_start,
                    );
                    for idx in nonterm_start..nonterm_end {
                        let val = SHIFT_NONTERM_DATA[idx];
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
                    let reduce_start = REDUCE_OFFSETS[i] as usize;
                    let reduce_end = REDUCE_OFFSETS[i + 1] as usize;
                    let mut reduce_map = Vec::new();
                    let mut shift_first_terms = Vec::new();
                    let mut idx = reduce_start;
                    while idx < reduce_end {
                        let term_val = REDUCE_DATA[idx];
                        let term_class = TerminalClasses::from_usize(
                            (term_val & 0x7fff) as usize,
                        );
                        if (term_val >> 31) != 0 {
                            shift_first_terms.push(term_class);
                        }
                        let len = REDUCE_DATA[idx + 1] as usize;
                        let mut rules = Vec::with_capacity(len);
                        for r_idx in 0..len {
                            rules.push(REDUCE_DATA[idx + 2 + r_idx] as usize);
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
                static CHAIN_STATE_META: &[u16] = &[725, 726, 2, 743, 744, 2];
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
        (4, 9, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (1, 40, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (4, 9, 0)
    }
}

// ==============================Generated Codes End===============================
        