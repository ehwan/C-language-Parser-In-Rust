
// ================================User Codes Begin================================
#![allow(non_camel_case_types, dead_code)]
use super::expression::*;
use super::preprocessor::*;
use crate::token::Token;
fn discard_layout_tokens(tokens: Vec<Token>) -> Vec<Token> {
    tokens.into_iter().filter(|token| token != &Token::Whitespace).collect()
}
fn build_function_like_macro(
    name: String,
    parameters: Vec<String>,
    mut replacement: Vec<Token>,
) -> Box<dyn PreprocessedTokenLine> {
    for (parameter_index, parameter_name) in parameters.iter().enumerate() {
        for token in replacement.iter_mut() {
            if let Token::Identifier(identifier) = token {
                if identifier == parameter_name {
                    *token = Token::PreprocessorPlaceholder(parameter_index);
                }
            }
        }
    }
    Box::new(DefineFunction {
        name,
        param_count: parameters.len(),
        replacement,
    })
}
fn reject_floating_constant() -> Box<dyn PreprocessorExpression> {
    panic!("Float constant is not supported in preprocessing stage");
}
fn unary_expr(
    op: UnaryOperator,
    src: Box<dyn PreprocessorExpression>,
) -> Box<dyn PreprocessorExpression> {
    Box::new(UnaryExpression { op, src })
}
fn binary_expr(
    op: BinaryOperator,
    lhs: Box<dyn PreprocessorExpression>,
    rhs: Box<dyn PreprocessorExpression>,
) -> Box<dyn PreprocessorExpression> {
    Box::new(BinaryExpression { op, lhs, rhs })
}
fn materialize_parenthesized_argument_list(
    mut arguments: Vec<Vec<Token>>,
) -> Vec<Token> {
    let mut tokens = Vec::new();
    tokens.push(Token::LeftParen);
    for (argument_index, argument) in arguments.iter_mut().enumerate() {
        if argument_index > 0 {
            tokens.push(Token::Comma);
        }
        tokens.append(argument);
    }
    tokens.push(Token::RightParen);
    tokens
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 44
# of states: 235

0: PreprocessingFile -> LogicalLine*
1: LogicalLine -> whitespace* DirectiveLine
2: LogicalLine -> whitespace* RawLine
3: DirectiveLine -> DefineLine
4: DirectiveLine -> UndefLine
5: DirectiveLine -> IfDefLine
6: DirectiveLine -> IfNDefLine
7: DirectiveLine -> IfLine
8: DirectiveLine -> ElIfLine
9: DirectiveLine -> ElseLine
10: DirectiveLine -> EndIfLine
11: MacroParam -> ident whitespace*
12: MacroParamList -> whitespace*
13: MacroParamList -> whitespace* $sep(MacroParam, (comma, whitespace*), +)
14: DefineLine -> pp_define whitespace+ ident lparen MacroParamList rparen ReplacementList
15: DefineLine -> pp_define whitespace+ ident ReplacementList
16: UndefLine -> pp_undef whitespace+ ident whitespace* newline
17: IfDefLine -> pp_ifdef whitespace+ ident whitespace* newline
18: IfNDefLine -> pp_ifndef whitespace+ ident whitespace* newline
19: IfLine -> pp_if whitespace [^newline]* newline
20: ElIfLine -> pp_elif whitespace [^newline]* newline
21: ElseLine -> pp_else whitespace* newline
22: EndIfLine -> pp_endif whitespace* newline
23: RawLine -> newline
24: RawLine -> [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] [^newline]* newline
25: ReplacementList -> whitespace [^newline]* newline
26: ReplacementList -> newline
27: PreprocessingExpression -> conditional_expression
28: primary_expression -> constant_character
29: primary_expression -> constant_integer
30: primary_expression -> constant_long
31: primary_expression -> constant_unsigned_integer
32: primary_expression -> constant_unsigned_long
33: primary_expression -> constant_float
34: primary_expression -> constant_double
35: primary_expression -> ident lparen ident rparen
36: primary_expression -> lparen PreprocessingExpression rparen
37: unary_expression -> primary_expression
38: unary_expression -> plus unary_expression
39: unary_expression -> minus unary_expression
40: unary_expression -> tilde unary_expression
41: unary_expression -> exclamation unary_expression
42: binary_expression -> unary_expression
43: binary_expression -> binary_expression star binary_expression
44: binary_expression -> binary_expression slash binary_expression
45: binary_expression -> binary_expression percent binary_expression
46: binary_expression -> binary_expression plus binary_expression
47: binary_expression -> binary_expression minus binary_expression
48: binary_expression -> binary_expression left_op binary_expression
49: binary_expression -> binary_expression right_op binary_expression
50: binary_expression -> binary_expression less binary_expression
51: binary_expression -> binary_expression greater binary_expression
52: binary_expression -> binary_expression le binary_expression
53: binary_expression -> binary_expression ge binary_expression
54: binary_expression -> binary_expression eq binary_expression
55: binary_expression -> binary_expression ne binary_expression
56: binary_expression -> binary_expression ampersand binary_expression
57: binary_expression -> binary_expression caret binary_expression
58: binary_expression -> binary_expression pipe binary_expression
59: binary_expression -> binary_expression and_op binary_expression
60: binary_expression -> binary_expression or_op binary_expression
61: conditional_expression -> binary_expression
62: conditional_expression -> binary_expression question PreprocessingExpression colon conditional_expression
63: MacroInvocationTail -> lparen rparen [^]*
64: MacroInvocationTail -> lparen NonEmptyMacroArgumentList rparen [^]*
65: NonEmptyMacroArgumentList -> MacroArgumentLexeme+ (comma, MacroArgument)*
66: NonEmptyMacroArgumentList -> comma $sep(MacroArgument, comma, +)
67: MacroArgumentLexeme -> lparen rparen
68: MacroArgumentLexeme -> lparen NonEmptyMacroArgumentList rparen
69: MacroArgumentLexeme -> [^comma, lparen, rparen]
70: LogicalLine+ -> LogicalLine
71: LogicalLine+ -> LogicalLine+ LogicalLine
72: LogicalLine* -> LogicalLine+
73: LogicalLine* -> 
74: whitespace+ -> whitespace
75: whitespace+ -> whitespace+ whitespace
76: whitespace* -> whitespace+
77: whitespace* -> 
78: (comma, whitespace*) -> comma whitespace*
79: $sep(MacroParam, (comma, whitespace*), +) -> MacroParam
80: $sep(MacroParam, (comma, whitespace*), +) -> $sep(MacroParam, (comma, whitespace*), +) (comma, whitespace*) MacroParam
81: [^newline] -> [other, string_literal, ..., <Others>]
82: [^newline] -> ident
83: [^newline] -> constant_character
84: [^newline] -> constant_integer
85: [^newline] -> constant_long
86: [^newline] -> constant_unsigned_integer
87: [^newline] -> constant_unsigned_long
88: [^newline] -> constant_float
89: [^newline] -> constant_double
90: [^newline] -> pp_define
91: [^newline] -> pp_ifdef
92: [^newline] -> pp_ifndef
93: [^newline] -> pp_endif
94: [^newline] -> pp_elif
95: [^newline] -> pp_undef
96: [^newline] -> pp_else
97: [^newline] -> pp_if
98: [^newline] -> right_op
99: [^newline] -> left_op
100: [^newline] -> and_op
101: [^newline] -> or_op
102: [^newline] -> le
103: [^newline] -> ge
104: [^newline] -> eq
105: [^newline] -> ne
106: [^newline] -> comma
107: [^newline] -> colon
108: [^newline] -> lparen
109: [^newline] -> rparen
110: [^newline] -> ampersand
111: [^newline] -> exclamation
112: [^newline] -> tilde
113: [^newline] -> minus
114: [^newline] -> plus
115: [^newline] -> star
116: [^newline] -> slash
117: [^newline] -> percent
118: [^newline] -> less
119: [^newline] -> greater
120: [^newline] -> caret
121: [^newline] -> pipe
122: [^newline] -> question
123: [^newline] -> whitespace
124: [^newline]+ -> [^newline]
125: [^newline]+ -> [^newline]+ [^newline]
126: [^newline]* -> [^newline]+
127: [^newline]* -> 
128: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> [other, string_literal, ..., <Others>]
129: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ident
130: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_character
131: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_integer
132: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_long
133: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_unsigned_integer
134: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_unsigned_long
135: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_float
136: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_double
137: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> right_op
138: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> left_op
139: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> and_op
140: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> or_op
141: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> le
142: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ge
143: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> eq
144: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ne
145: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> comma
146: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> colon
147: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> lparen
148: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> rparen
149: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ampersand
150: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> exclamation
151: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> tilde
152: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> minus
153: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> plus
154: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> star
155: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> slash
156: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> percent
157: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> less
158: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> greater
159: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> caret
160: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> pipe
161: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> question
162: [^] -> [other, string_literal, ..., <Others>]
163: [^] -> ident
164: [^] -> constant_character
165: [^] -> constant_integer
166: [^] -> constant_long
167: [^] -> constant_unsigned_integer
168: [^] -> constant_unsigned_long
169: [^] -> constant_float
170: [^] -> constant_double
171: [^] -> pp_define
172: [^] -> pp_ifdef
173: [^] -> pp_ifndef
174: [^] -> pp_endif
175: [^] -> pp_elif
176: [^] -> pp_undef
177: [^] -> pp_else
178: [^] -> pp_if
179: [^] -> newline
180: [^] -> right_op
181: [^] -> left_op
182: [^] -> and_op
183: [^] -> or_op
184: [^] -> le
185: [^] -> ge
186: [^] -> eq
187: [^] -> ne
188: [^] -> comma
189: [^] -> colon
190: [^] -> lparen
191: [^] -> rparen
192: [^] -> ampersand
193: [^] -> exclamation
194: [^] -> tilde
195: [^] -> minus
196: [^] -> plus
197: [^] -> star
198: [^] -> slash
199: [^] -> percent
200: [^] -> less
201: [^] -> greater
202: [^] -> caret
203: [^] -> pipe
204: [^] -> question
205: [^] -> whitespace
206: [^]+ -> [^]
207: [^]+ -> [^]+ [^]
208: [^]* -> [^]+
209: [^]* -> 
210: (comma, MacroArgument) -> comma MacroArgumentLexeme*
211: (comma, MacroArgument)+ -> (comma, MacroArgument)
212: (comma, MacroArgument)+ -> (comma, MacroArgument)+ (comma, MacroArgument)
213: (comma, MacroArgument)* -> (comma, MacroArgument)+
214: (comma, MacroArgument)* -> 
215: $sep(MacroArgument, comma, +) -> MacroArgumentLexeme*
216: $sep(MacroArgument, comma, +) -> $sep(MacroArgument, comma, +) comma MacroArgumentLexeme*
217: MacroArgumentLexeme+ -> MacroArgumentLexeme
218: MacroArgumentLexeme+ -> MacroArgumentLexeme+ MacroArgumentLexeme
219: MacroArgumentLexeme* -> MacroArgumentLexeme+
220: MacroArgumentLexeme* -> 
221: [^comma, lparen, rparen] -> [other, string_literal, ..., <Others>]
222: [^comma, lparen, rparen] -> ident
223: [^comma, lparen, rparen] -> constant_character
224: [^comma, lparen, rparen] -> constant_integer
225: [^comma, lparen, rparen] -> constant_long
226: [^comma, lparen, rparen] -> constant_unsigned_integer
227: [^comma, lparen, rparen] -> constant_unsigned_long
228: [^comma, lparen, rparen] -> constant_float
229: [^comma, lparen, rparen] -> constant_double
230: [^comma, lparen, rparen] -> pp_define
231: [^comma, lparen, rparen] -> pp_ifdef
232: [^comma, lparen, rparen] -> pp_ifndef
233: [^comma, lparen, rparen] -> pp_endif
234: [^comma, lparen, rparen] -> pp_elif
235: [^comma, lparen, rparen] -> pp_undef
236: [^comma, lparen, rparen] -> pp_else
237: [^comma, lparen, rparen] -> pp_if
238: [^comma, lparen, rparen] -> newline
239: [^comma, lparen, rparen] -> right_op
240: [^comma, lparen, rparen] -> left_op
241: [^comma, lparen, rparen] -> and_op
242: [^comma, lparen, rparen] -> or_op
243: [^comma, lparen, rparen] -> le
244: [^comma, lparen, rparen] -> ge
245: [^comma, lparen, rparen] -> eq
246: [^comma, lparen, rparen] -> ne
247: [^comma, lparen, rparen] -> colon
248: [^comma, lparen, rparen] -> ampersand
249: [^comma, lparen, rparen] -> exclamation
250: [^comma, lparen, rparen] -> tilde
251: [^comma, lparen, rparen] -> minus
252: [^comma, lparen, rparen] -> plus
253: [^comma, lparen, rparen] -> star
254: [^comma, lparen, rparen] -> slash
255: [^comma, lparen, rparen] -> percent
256: [^comma, lparen, rparen] -> less
257: [^comma, lparen, rparen] -> greater
258: [^comma, lparen, rparen] -> caret
259: [^comma, lparen, rparen] -> pipe
260: [^comma, lparen, rparen] -> question
261: [^comma, lparen, rparen] -> whitespace
262: Augmented -> VirtualStart(0) PreprocessingFile eof
263: Augmented -> VirtualStart(1) PreprocessingExpression eof
264: Augmented -> VirtualStart(2) MacroInvocationTail eof

*/
// =============================Generated Codes Begin==============================
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingFileContext = ::rusty_lr::parser::deterministic::Context<
    Parser,
    Data,
    PreprocessingFileExtracter,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingExpressionContext = ::rusty_lr::parser::deterministic::Context<
    Parser,
    Data,
    PreprocessingExpressionExtracter,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type MacroInvocationTailContext = ::rusty_lr::parser::deterministic::Context<
    Parser,
    Data,
    MacroInvocationTailExtracter,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::DenseFlatTables<
    TerminalClasses,
    NonTerminals,
    u16,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::deterministic::ParseError<
    Token,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    (),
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
    TermClass0,
    ident,
    constant_character,
    constant_integer,
    constant_long,
    constant_unsigned_integer,
    constant_unsigned_long,
    constant_float,
    constant_double,
    colon,
    exclamation,
    tilde,
    question,
    pp_define,
    pp_ifdef,
    pp_ifndef,
    pp_endif,
    pp_elif,
    pp_undef,
    pp_else,
    pp_if,
    whitespace,
    newline,
    right_op,
    left_op,
    and_op,
    or_op,
    le,
    ge,
    less,
    greater,
    eq,
    ne,
    ampersand,
    minus,
    plus,
    star,
    slash,
    percent,
    caret,
    pipe,
    comma,
    lparen,
    rparen,
    error,
    eof,
    VirtualStart0,
    VirtualStart1,
    VirtualStart2,
}
impl TerminalClasses {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 49usize, "Terminal class index {} is out of bounds (max {})", value,
            49usize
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
            TerminalClasses::TermClass0 => "[other, string_literal, ..., <Others>]",
            TerminalClasses::ident => "ident",
            TerminalClasses::constant_character => "constant_character",
            TerminalClasses::constant_integer => "constant_integer",
            TerminalClasses::constant_long => "constant_long",
            TerminalClasses::constant_unsigned_integer => "constant_unsigned_integer",
            TerminalClasses::constant_unsigned_long => "constant_unsigned_long",
            TerminalClasses::constant_float => "constant_float",
            TerminalClasses::constant_double => "constant_double",
            TerminalClasses::colon => "colon",
            TerminalClasses::exclamation => "exclamation",
            TerminalClasses::tilde => "tilde",
            TerminalClasses::question => "question",
            TerminalClasses::pp_define => "pp_define",
            TerminalClasses::pp_ifdef => "pp_ifdef",
            TerminalClasses::pp_ifndef => "pp_ifndef",
            TerminalClasses::pp_endif => "pp_endif",
            TerminalClasses::pp_elif => "pp_elif",
            TerminalClasses::pp_undef => "pp_undef",
            TerminalClasses::pp_else => "pp_else",
            TerminalClasses::pp_if => "pp_if",
            TerminalClasses::whitespace => "whitespace",
            TerminalClasses::newline => "newline",
            TerminalClasses::right_op => "right_op",
            TerminalClasses::left_op => "left_op",
            TerminalClasses::and_op => "and_op",
            TerminalClasses::or_op => "or_op",
            TerminalClasses::le => "le",
            TerminalClasses::ge => "ge",
            TerminalClasses::less => "less",
            TerminalClasses::greater => "greater",
            TerminalClasses::eq => "eq",
            TerminalClasses::ne => "ne",
            TerminalClasses::ampersand => "ampersand",
            TerminalClasses::minus => "minus",
            TerminalClasses::plus => "plus",
            TerminalClasses::star => "star",
            TerminalClasses::slash => "slash",
            TerminalClasses::percent => "percent",
            TerminalClasses::caret => "caret",
            TerminalClasses::pipe => "pipe",
            TerminalClasses::comma => "comma",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::error => "error",
            TerminalClasses::eof => "eof",
            TerminalClasses::VirtualStart0 => "virtual_start",
            TerminalClasses::VirtualStart1 => "virtual_start",
            TerminalClasses::VirtualStart2 => "virtual_start",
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
            Token::ConstantFloat(_) => TerminalClasses::constant_float,
            Token::ConstantDouble(_) => TerminalClasses::constant_double,
            Token::Colon => TerminalClasses::colon,
            Token::Exclamation => TerminalClasses::exclamation,
            Token::Tilde => TerminalClasses::tilde,
            Token::Question => TerminalClasses::question,
            Token::PreprocessorDefine => TerminalClasses::pp_define,
            Token::PreprocessorIfDef => TerminalClasses::pp_ifdef,
            Token::PreprocessorIfNDef => TerminalClasses::pp_ifndef,
            Token::PreprocessorEndIf => TerminalClasses::pp_endif,
            Token::PreprocessorElIf => TerminalClasses::pp_elif,
            Token::PreprocessorUndef => TerminalClasses::pp_undef,
            Token::PreprocessorElse => TerminalClasses::pp_else,
            Token::PreprocessorIf => TerminalClasses::pp_if,
            Token::Whitespace => TerminalClasses::whitespace,
            Token::NewLine => TerminalClasses::newline,
            Token::RightOp => TerminalClasses::right_op,
            Token::LeftOp => TerminalClasses::left_op,
            Token::AndOp => TerminalClasses::and_op,
            Token::OrOp => TerminalClasses::or_op,
            Token::LeOp => TerminalClasses::le,
            Token::GeOp => TerminalClasses::ge,
            Token::LessThan => TerminalClasses::less,
            Token::GreaterThan => TerminalClasses::greater,
            Token::EqOp => TerminalClasses::eq,
            Token::NeOp => TerminalClasses::ne,
            Token::Ampersand => TerminalClasses::ampersand,
            Token::Minus => TerminalClasses::minus,
            Token::Plus => TerminalClasses::plus,
            Token::Star => TerminalClasses::star,
            Token::Slash => TerminalClasses::slash,
            Token::Percent => TerminalClasses::percent,
            Token::Caret => TerminalClasses::caret,
            Token::Pipe => TerminalClasses::pipe,
            Token::Comma => TerminalClasses::comma,
            Token::LeftParen => TerminalClasses::lparen,
            Token::RightParen => TerminalClasses::rparen,
            _ => TerminalClasses::TermClass0,
        }
    }
    fn from_virtual_start(branch_idx: u32) -> Self {
        match branch_idx {
            0u32 => Self::VirtualStart0,
            1u32 => Self::VirtualStart1,
            2u32 => Self::VirtualStart2,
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
    PreprocessingFile,
    LogicalLine,
    DirectiveLine,
    MacroParam,
    MacroParamList,
    DefineLine,
    UndefLine,
    IfDefLine,
    IfNDefLine,
    IfLine,
    ElIfLine,
    ElseLine,
    EndIfLine,
    RawLine,
    ReplacementList,
    PreprocessingExpression,
    primary_expression,
    unary_expression,
    binary_expression,
    conditional_expression,
    MacroInvocationTail,
    NonEmptyMacroArgumentList,
    MacroArgumentLexeme,
    _LogicalLinePlus26,
    _LogicalLineStar27,
    _whitespacePlus28,
    _whitespaceStar29,
    _Group30,
    _MacroParamSepPlus31,
    _TermSet32,
    __TermSet32Plus33,
    __TermSet32Star34,
    _TermSet35,
    _TermSet36,
    __TermSet36Plus37,
    __TermSet36Star38,
    _Group39,
    __Group39Plus40,
    __Group39Star41,
    _MacroArgumentSepPlus42,
    _MacroArgumentLexemePlus43,
    _MacroArgumentLexemeStar44,
    _TermSet45,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 44usize, "Non-terminal index {} is out of bounds (max {})", value,
            44usize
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
            NonTerminals::PreprocessingFile => "PreprocessingFile",
            NonTerminals::LogicalLine => "LogicalLine",
            NonTerminals::DirectiveLine => "DirectiveLine",
            NonTerminals::MacroParam => "MacroParam",
            NonTerminals::MacroParamList => "MacroParamList",
            NonTerminals::DefineLine => "DefineLine",
            NonTerminals::UndefLine => "UndefLine",
            NonTerminals::IfDefLine => "IfDefLine",
            NonTerminals::IfNDefLine => "IfNDefLine",
            NonTerminals::IfLine => "IfLine",
            NonTerminals::ElIfLine => "ElIfLine",
            NonTerminals::ElseLine => "ElseLine",
            NonTerminals::EndIfLine => "EndIfLine",
            NonTerminals::RawLine => "RawLine",
            NonTerminals::ReplacementList => "ReplacementList",
            NonTerminals::PreprocessingExpression => "PreprocessingExpression",
            NonTerminals::primary_expression => "primary_expression",
            NonTerminals::unary_expression => "unary_expression",
            NonTerminals::binary_expression => "binary_expression",
            NonTerminals::conditional_expression => "conditional_expression",
            NonTerminals::MacroInvocationTail => "MacroInvocationTail",
            NonTerminals::NonEmptyMacroArgumentList => "NonEmptyMacroArgumentList",
            NonTerminals::MacroArgumentLexeme => "MacroArgumentLexeme",
            NonTerminals::_LogicalLinePlus26 => "LogicalLine+",
            NonTerminals::_LogicalLineStar27 => "LogicalLine*",
            NonTerminals::_whitespacePlus28 => "whitespace+",
            NonTerminals::_whitespaceStar29 => "whitespace*",
            NonTerminals::_Group30 => "(comma, whitespace*)",
            NonTerminals::_MacroParamSepPlus31 => {
                "$sep(MacroParam, (comma, whitespace*), +)"
            }
            NonTerminals::_TermSet32 => "[^newline]",
            NonTerminals::__TermSet32Plus33 => "[^newline]+",
            NonTerminals::__TermSet32Star34 => "[^newline]*",
            NonTerminals::_TermSet35 => {
                "[^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif]"
            }
            NonTerminals::_TermSet36 => "[^]",
            NonTerminals::__TermSet36Plus37 => "[^]+",
            NonTerminals::__TermSet36Star38 => "[^]*",
            NonTerminals::_Group39 => "(comma, MacroArgument)",
            NonTerminals::__Group39Plus40 => "(comma, MacroArgument)+",
            NonTerminals::__Group39Star41 => "(comma, MacroArgument)*",
            NonTerminals::_MacroArgumentSepPlus42 => "$sep(MacroArgument, comma, +)",
            NonTerminals::_MacroArgumentLexemePlus43 => "MacroArgumentLexeme+",
            NonTerminals::_MacroArgumentLexemeStar44 => "MacroArgumentLexeme*",
            NonTerminals::_TermSet45 => "[^comma, lparen, rparen]",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::PreprocessingFile => None,
            NonTerminals::LogicalLine => None,
            NonTerminals::DirectiveLine => None,
            NonTerminals::MacroParam => None,
            NonTerminals::MacroParamList => None,
            NonTerminals::DefineLine => None,
            NonTerminals::UndefLine => None,
            NonTerminals::IfDefLine => None,
            NonTerminals::IfNDefLine => None,
            NonTerminals::IfLine => None,
            NonTerminals::ElIfLine => None,
            NonTerminals::ElseLine => None,
            NonTerminals::EndIfLine => None,
            NonTerminals::RawLine => None,
            NonTerminals::ReplacementList => None,
            NonTerminals::PreprocessingExpression => None,
            NonTerminals::primary_expression => None,
            NonTerminals::unary_expression => None,
            NonTerminals::binary_expression => None,
            NonTerminals::conditional_expression => None,
            NonTerminals::MacroInvocationTail => None,
            NonTerminals::NonEmptyMacroArgumentList => None,
            NonTerminals::MacroArgumentLexeme => None,
            NonTerminals::_LogicalLinePlus26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_LogicalLineStar27 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_whitespacePlus28 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_whitespaceStar29 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group30 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::_MacroParamSepPlus31 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TermSet32 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet32Plus33 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet32Star34 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet35 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_TermSet36 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet36Plus37 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet36Star38 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group39 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group39Plus40 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__Group39Star41 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_MacroArgumentSepPlus42 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MacroArgumentLexemePlus43 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MacroArgumentLexemeStar44 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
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
    Empty,
}
pub type Data = __RustyLRData<
    Token,
    Vec<Box<dyn PreprocessedTokenLine>>,
    Box<dyn PreprocessedTokenLine>,
    String,
    Vec<String>,
    Vec<Token>,
    Box<dyn PreprocessorExpression>,
    (Vec<Vec<Token>>, Vec<Token>),
    Vec<Vec<Token>>,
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
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct PreprocessingFileExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data>
for PreprocessingFileExtracter {
    type StartType = Vec<Box<dyn PreprocessedTokenLine>>;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant1(val) => Some(val),
            _ => None,
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct PreprocessingExpressionExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data>
for PreprocessingExpressionExtracter {
    type StartType = Box<dyn PreprocessorExpression>;
    const BRANCH_INDEX: u32 = 1u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant6(val) => Some(val),
            _ => None,
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct MacroInvocationTailExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data>
for MacroInvocationTailExtracter {
    type StartType = (Vec<Vec<Token>>, Vec<Token>);
    const BRANCH_INDEX: u32 = 2u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant7(val) => Some(val),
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<String, ::rusty_lr::DefaultReduceActionError> {
        Ok({
            let Token::Identifier(ident) = ident else { unreachable!() };
            ident
        })
    }
    fn custom_reduce_action_1(
        mut lexemes: Vec<Vec<Token>>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<Vec<Token>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ lexemes.into_iter().flatten().collect() })
    }
    fn custom_reduce_action_2(
        mut lexemes: Vec<Vec<Token>>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<Vec<Token>, ::rusty_lr::DefaultReduceActionError> {
        Ok({ lexemes.into_iter().flatten().collect() })
    }
    ///PreprocessingFile -> LogicalLine*
    #[inline]
    fn reduce_PreprocessingFile_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut lines = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            lines.into_iter().filter(|line| line.is_empty() == false).collect()
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LogicalLine -> whitespace* DirectiveLine
    #[inline]
    fn reduce_LogicalLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut DirectiveLine = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = DirectiveLine;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LogicalLine -> whitespace* RawLine
    #[inline]
    fn reduce_LogicalLine_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut RawLine = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = RawLine;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroParam -> ident whitespace*
    #[inline]
    fn reduce_MacroParam_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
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
        let mut name = __rustylr_data_0;
        let __res = name;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroParamList -> whitespace*
    #[inline]
    fn reduce_MacroParamList_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let __res = { Vec::new() };
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroParamList -> whitespace* $sep(MacroParam, (comma, whitespace*), +)
    #[inline]
    fn reduce_MacroParamList_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = params;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///DefineLine -> pp_define whitespace+ ident lparen MacroParamList rparen ReplacementList
    #[inline]
    fn reduce_DefineLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut replacement = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        let __res = { build_function_like_macro(name, params, replacement) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///DefineLine -> pp_define whitespace+ ident ReplacementList
    #[inline]
    fn reduce_DefineLine_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut replacement = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        let __res = { Box::new(Define { name, replacement }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///UndefLine -> pp_undef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_UndefLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        let __res = { Box::new(Undef { name }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IfDefLine -> pp_ifdef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_IfDefLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        let __res = { Box::new(IfDef { name }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IfNDefLine -> pp_ifndef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_IfNDefLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        let __res = { Box::new(IfNDef { name }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///IfLine -> pp_if whitespace [^newline]* newline
    #[inline]
    fn reduce_IfLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut expression_tokens = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { Box::new(If { expression_tokens }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ElIfLine -> pp_elif whitespace [^newline]* newline
    #[inline]
    fn reduce_ElIfLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut expression_tokens = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { Box::new(ElIf { expression_tokens }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ElseLine -> pp_else whitespace* newline
    #[inline]
    fn reduce_ElseLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { Box::new(Else {}) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///EndIfLine -> pp_endif whitespace* newline
    #[inline]
    fn reduce_EndIfLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { Box::new(EndIf {}) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RawLine -> newline
    #[inline]
    fn reduce_RawLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { Box::new(RawTokens { tokens: Vec::new() }) };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///RawLine -> [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] [^newline]* newline
    #[inline]
    fn reduce_RawLine_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut rest = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let mut first = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let mut tokens = Vec::with_capacity(rest.len() + 1);
            tokens.push(first);
            tokens.extend(rest);
            Box::new(RawTokens {
                tokens: discard_layout_tokens(tokens),
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ReplacementList -> whitespace [^newline]* newline
    #[inline]
    fn reduce_ReplacementList_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut replacement_tokens = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { discard_layout_tokens(replacement_tokens) };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ReplacementList -> newline
    #[inline]
    fn reduce_ReplacementList_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { Vec::new() };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_character
    #[inline]
    fn reduce_primary_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Box::new(Constant {
                value: constant_character as i64,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_integer
    #[inline]
    fn reduce_primary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Box::new(Constant {
                value: constant_integer as i64,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_long
    #[inline]
    fn reduce_primary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Box::new(Constant { value: constant_long })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_unsigned_integer
    #[inline]
    fn reduce_primary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Box::new(Constant {
                value: constant_unsigned_integer as i64,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_unsigned_long
    #[inline]
    fn reduce_primary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Box::new(Constant {
                value: constant_unsigned_long as i64,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_float
    #[inline]
    fn reduce_primary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { reject_floating_constant() };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> constant_double
    #[inline]
    fn reduce_primary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        __data_stack.pop();
        let __res = { reject_floating_constant() };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> ident lparen ident rparen
    #[inline]
    fn reduce_primary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.pop();
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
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
        let mut operator_name = __rustylr_data_0;
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut macro_name = __rustylr_data_2;
        let __res = {
            if operator_name != "defined" {
                panic!(
                    "Only defined(NAME) is supported as an identifier expression in preprocessing"
                );
            }
            Box::new(Defined { name: macro_name })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///primary_expression -> lparen PreprocessingExpression rparen
    #[inline]
    fn reduce_primary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut PreprocessingExpression = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = PreprocessingExpression;
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> plus unary_expression
    #[inline]
    fn reduce_unary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { unary_expr(UnaryOperator::Plus, src) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> minus unary_expression
    #[inline]
    fn reduce_unary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { unary_expr(UnaryOperator::Minus, src) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> tilde unary_expression
    #[inline]
    fn reduce_unary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { unary_expr(UnaryOperator::BitwiseNot, src) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///unary_expression -> exclamation unary_expression
    #[inline]
    fn reduce_unary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { unary_expr(UnaryOperator::LogicalNot, src) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Mul, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Div, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Mod, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Add, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Sub, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::ShiftLeft, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::ShiftRight, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::LessThan, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::GreaterThan, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::LessThanOrEqual, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::GreaterThanOrEqual, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::Equal, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::NotEqual, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::BitwiseAnd, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::BitwiseXor, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::BitwiseOr, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::LogicalAnd, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut rhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut lhs = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = { binary_expr(BinaryOperator::LogicalOr, lhs, rhs) };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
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
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut binary_expression = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = binary_expression;
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///conditional_expression -> binary_expression question PreprocessingExpression colon conditional_expression
    #[inline]
    fn reduce_conditional_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant6(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut else_expr = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut then_expr = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            Box::new(ConditionalExpression {
                cond,
                then_expr,
                else_expr,
            })
        };
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroInvocationTail -> lparen rparen [^]*
    #[inline]
    fn reduce_MacroInvocationTail_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut tail = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { (Vec::new(), tail) };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroInvocationTail -> lparen NonEmptyMacroArgumentList rparen [^]*
    #[inline]
    fn reduce_MacroInvocationTail_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut tail = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut arguments = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { (arguments, tail) };
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///NonEmptyMacroArgumentList -> MacroArgumentLexeme+ (comma, MacroArgument)*
    #[inline]
    fn reduce_NonEmptyMacroArgumentList_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant8(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut rest = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let mut __rustylr_data_0 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_0 = Self::custom_reduce_action_2(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut argument = __rustylr_data_0;
        let __res = {
            let mut arguments = vec![argument];
            arguments.extend(rest);
            arguments
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///NonEmptyMacroArgumentList -> comma $sep(MacroArgument, comma, +)
    #[inline]
    fn reduce_NonEmptyMacroArgumentList_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut rest = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let mut arguments = vec![Vec::new()];
            arguments.extend(rest);
            arguments
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroArgumentLexeme -> lparen rparen
    #[inline]
    fn reduce_MacroArgumentLexeme_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { vec![Token::LeftParen, Token::RightParen] };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroArgumentLexeme -> lparen NonEmptyMacroArgumentList rparen
    #[inline]
    fn reduce_MacroArgumentLexeme_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.pop();
        let mut arguments = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { materialize_parenthesized_argument_list(arguments) };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroArgumentLexeme -> [^comma, lparen, rparen]
    #[inline]
    fn reduce_MacroArgumentLexeme_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut token = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = { vec![token] };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LogicalLine* -> LogicalLine+
    #[inline]
    fn reduce__LogicalLineStar27_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LogicalLine* ->
    #[inline]
    fn reduce__LogicalLineStar27_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^newline]* -> [^newline]+
    #[inline]
    fn reduce___TermSet32Star34_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^newline]* ->
    #[inline]
    fn reduce___TermSet32Star34_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^]* -> [^]+
    #[inline]
    fn reduce___TermSet36Star38_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///[^]* ->
    #[inline]
    fn reduce___TermSet36Star38_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(comma, MacroArgument) -> comma MacroArgumentLexeme*
    #[inline]
    fn reduce__Group39_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_data_1 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_data_1 = Self::custom_reduce_action_1(
            __rustylr_data_1,
            data,
            __rustylr_location0,
        )?;
        let mut __token1 = __rustylr_data_1;
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(comma, MacroArgument)* -> (comma, MacroArgument)+
    #[inline]
    fn reduce___Group39Star41_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(comma, MacroArgument)* ->
    #[inline]
    fn reduce___Group39Star41_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(MacroArgument, comma, +) -> MacroArgumentLexeme*
    #[inline]
    fn reduce__MacroArgumentSepPlus42_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut __rustylr_data_0 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_0 = Self::custom_reduce_action_1(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut __token0 = __rustylr_data_0;
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(MacroArgument, comma, +) -> $sep(MacroArgument, comma, +) comma MacroArgumentLexeme*
    #[inline]
    fn reduce__MacroArgumentSepPlus42_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant8(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant8(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_data_2 = Self::custom_reduce_action_1(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut __token1 = __rustylr_data_2;
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroArgumentLexeme* -> MacroArgumentLexeme+
    #[inline]
    fn reduce__MacroArgumentLexemeStar44_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant8(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MacroArgumentLexeme* ->
    #[inline]
    fn reduce__MacroArgumentLexemeStar44_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant8(__res));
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
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type UserData = ();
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
                Self::reduce_PreprocessingFile_0(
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
                Self::reduce_LogicalLine_0(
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
                Self::reduce_LogicalLine_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_MacroParam_0(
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
                Self::reduce_MacroParamList_0(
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
                Self::reduce_MacroParamList_1(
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
                Self::reduce_DefineLine_0(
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
                Self::reduce_DefineLine_1(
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
                Self::reduce_UndefLine_0(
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
                Self::reduce_IfDefLine_0(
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
                Self::reduce_IfNDefLine_0(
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
                Self::reduce_IfLine_0(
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
                Self::reduce_ElIfLine_0(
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
                Self::reduce_ElseLine_0(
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
                Self::reduce_EndIfLine_0(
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
                Self::reduce_RawLine_0(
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
                Self::reduce_RawLine_1(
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
                Self::reduce_ReplacementList_0(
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
                Self::reduce_ReplacementList_1(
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
            29usize => {
                Self::reduce_primary_expression_1(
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
            31usize => {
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
            32usize => {
                Self::reduce_primary_expression_4(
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
                Self::reduce_primary_expression_5(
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
                Self::reduce_primary_expression_6(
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
                Self::reduce_primary_expression_7(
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
                Self::reduce_primary_expression_8(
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
            39usize => {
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
            40usize => {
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
            41usize => {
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
            43usize => {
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
            44usize => {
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
            45usize => {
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
            46usize => {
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
            47usize => {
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
            48usize => {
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
            49usize => {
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
            50usize => {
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
            51usize => {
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
            52usize => {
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
            53usize => {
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
            54usize => {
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
            55usize => {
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
            56usize => {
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
            57usize => {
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
            58usize => {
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
            59usize => {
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
            60usize => {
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
            61usize => {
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
            62usize => {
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
            63usize => {
                Self::reduce_MacroInvocationTail_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_MacroInvocationTail_1(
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
                Self::reduce_NonEmptyMacroArgumentList_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_NonEmptyMacroArgumentList_1(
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
                Self::reduce_MacroArgumentLexeme_0(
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
                Self::reduce_MacroArgumentLexeme_1(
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
                Self::reduce_MacroArgumentLexeme_2(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce__LogicalLineStar27_0(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce__LogicalLineStar27_1(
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
                Self::reduce___TermSet32Star34_0(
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
                Self::reduce___TermSet32Star34_1(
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
                Self::reduce___TermSet36Star38_0(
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
                Self::reduce___TermSet36Star38_1(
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
                Self::reduce__Group39_0(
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
                Self::reduce___Group39Star41_0(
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
                Self::reduce___Group39Star41_1(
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
                Self::reduce__MacroArgumentSepPlus42_0(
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
                Self::reduce__MacroArgumentSepPlus42_1(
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
                Self::reduce__MacroArgumentLexemeStar44_0(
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
                Self::reduce__MacroArgumentLexemeStar44_1(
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
                data_stack.push(Self::Empty);
                Ok(())
            }
            76usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            78usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                data_stack[new_len] = Self::Empty;
                Ok(())
            }
            _ => {
                unreachable!("Invalid Rule: {}", rule_index);
            }
        }
    }
    #[inline]
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            70usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant1(__res));
            }
            79usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant3(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant4(__res));
            }
            124usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant5(__res));
            }
            206usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant5(__res));
            }
            211usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant8(__res));
            }
            217usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant8(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
        match rule_index {
            71usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            80usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant3(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant4(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            125usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant5(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            207usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant5(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            212usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant8(__vec) => __vec.push(__elem),
                    _ => unreachable!(),
                }
            }
            218usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = data_stack.len() - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant8(__vec) => __vec.push(__elem),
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
impl ::rusty_lr::parser::Parser for Parser {
    type Term = Token;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u16;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_FOLDS: bool = true;
    const HAS_EMPTY_LOOP_FOLDS: bool = true;
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 1, 1, 2, 2, 2, 2, 2, 2, 2, 2, 3, 4, 4, 5, 5, 6, 7, 8, 9, 10, 11,
                    12, 13, 13, 14, 14, 15, 16, 16, 16, 16, 16, 16, 16, 16, 16, 17, 17,
                    17, 17, 17, 18, 18, 18, 18, 18, 18, 18, 18, 18, 18, 18, 18, 18, 18,
                    18, 18, 18, 18, 18, 19, 19, 20, 20, 21, 21, 22, 22, 22, 23, 23, 24,
                    24, 25, 25, 26, 26, 27, 28, 28, 29, 29, 29, 29, 29, 29, 29, 29, 29,
                    29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29,
                    29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29,
                    30, 30, 31, 31, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32,
                    32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32,
                    32, 32, 32, 32, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33,
                    33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33,
                    33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 33, 34, 34, 35,
                    35, 36, 37, 37, 38, 38, 39, 39, 40, 40, 41, 41, 42, 42, 42, 42, 42,
                    42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42,
                    42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42, 42,
                    42, 42, 43, 43, 43,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 2, 2, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 2, 7, 4, 5, 5, 5, 4, 4, 3, 3,
                    1, 3, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 4, 3, 1, 2, 2, 2, 2, 1, 3, 3, 3,
                    3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 1, 5, 3, 4, 2, 2, 2, 3,
                    1, 1, 2, 1, 0, 1, 2, 1, 0, 2, 1, 3, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    2, 1, 0, 2, 1, 2, 1, 0, 1, 3, 1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
                    1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 3, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516462, 2149548079, 2154332208, 163861, 2147581997, 163861,
                    163861, 2149416960, 2149416961, 2149416962, 2149416963, 2149416964,
                    2149416965, 2149416966, 2149416967, 2149416968, 2149416969,
                    2149416970, 2149416971, 2149416972, 229389, 884750, 1048591, 1212432,
                    1310737, 1441810, 1605651, 1703956, 1835030, 2149416983, 2149416984,
                    2149416985, 2149416986, 2149416987, 2149416988, 2149416989,
                    2149416990, 2149416991, 2149416992, 2149416993, 2149416994,
                    2149416995, 2149416996, 2149416997, 2149416998, 2149416999,
                    2149417000, 2149417001, 2149417002, 2149417003, 262165, 2147778561,
                    262165, 327701, 458774, 491562, 2147844096, 2147844097, 2147844098,
                    2147844099, 2147844100, 2147844101, 2147844102, 2147844103,
                    2147844104, 2147844105, 2147844106, 2147844107, 2147844108,
                    2147844109, 2147844110, 2147844111, 2147844112, 2147844113,
                    2147844114, 2147844115, 2147844116, 2147844117, 2147844119,
                    2147844120, 2147844121, 2147844122, 2147844123, 2147844124,
                    2147844125, 2147844126, 2147844127, 2147844128, 2147844129,
                    2147844130, 2147844131, 2147844132, 2147844133, 2147844134,
                    2147844135, 2147844136, 2147844137, 2147844138, 2147844139,
                    2147844096, 2147844097, 2147844098, 2147844099, 2147844100,
                    2147844101, 2147844102, 2147844103, 2147844104, 2147844105,
                    2147844106, 2147844107, 2147844108, 2147844109, 2147844110,
                    2147844111, 2147844112, 2147844113, 2147844114, 2147844115,
                    2147844116, 2147844117, 2147844119, 2147844120, 2147844121,
                    2147844122, 2147844123, 2147844124, 2147844125, 2147844126,
                    2147844127, 2147844128, 2147844129, 2147844130, 2147844131,
                    2147844132, 2147844133, 2147844134, 2147844135, 2147844136,
                    2147844137, 2147844138, 2147844139, 426006, 163861, 557099, 327701,
                    458774, 2148139009, 163861, 753705, 163861, 2148139009, 917525,
                    2148433921, 917525, 163861, 1015830, 1081365, 2148597761, 1081365,
                    163861, 1179670, 163861, 1277974, 1343509, 2147844096, 2147844097,
                    2147844098, 2147844099, 2147844100, 2147844101, 2147844102,
                    2147844103, 2147844104, 2147844105, 2147844106, 2147844107,
                    2147844108, 2147844109, 2147844110, 2147844111, 2147844112,
                    2147844113, 2147844114, 2147844115, 2147844116, 2147844117,
                    2147844119, 2147844120, 2147844121, 2147844122, 2147844123,
                    2147844124, 2147844125, 2147844126, 2147844127, 2147844128,
                    2147844129, 2147844130, 2147844131, 2147844132, 2147844133,
                    2147844134, 2147844135, 2147844136, 2147844137, 2147844138,
                    2147844139, 1409046, 1474581, 2148990977, 1474581, 163861, 1572886,
                    163861, 1671190, 1736725, 2147844096, 2147844097, 2147844098,
                    2147844099, 2147844100, 2147844101, 2147844102, 2147844103,
                    2147844104, 2147844105, 2147844106, 2147844107, 2147844108,
                    2147844109, 2147844110, 2147844111, 2147844112, 2147844113,
                    2147844114, 2147844115, 2147844116, 2147844117, 2147844119,
                    2147844120, 2147844121, 2147844122, 2147844123, 2147844124,
                    2147844125, 2147844126, 2147844127, 2147844128, 2147844129,
                    2147844130, 2147844131, 2147844132, 2147844133, 2147844134,
                    2147844135, 2147844136, 2147844137, 2147844138, 2147844139, 1802262,
                    2147844096, 2147844097, 2147844098, 2147844099, 2147844100,
                    2147844101, 2147844102, 2147844103, 2147844104, 2147844105,
                    2147844106, 2147844107, 2147844108, 2147844109, 2147844110,
                    2147844111, 2147844112, 2147844113, 2147844114, 2147844115,
                    2147844116, 2147844117, 2147844119, 2147844120, 2147844121,
                    2147844122, 2147844123, 2147844124, 2147844125, 2147844126,
                    2147844127, 2147844128, 2147844129, 2147844130, 2147844131,
                    2147844132, 2147844133, 2147844134, 2147844135, 2147844136,
                    2147844137, 2147844138, 2147844139, 1998870, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 2719787, 2785292,
                    4489239, 4784152, 4849689, 5505050, 4915227, 4980764, 5046301,
                    5111838, 5177375, 5242912, 5308449, 4554786, 4718627, 4620324,
                    4653093, 4685862, 5373991, 5439528, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 3112969, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 3211276,
                    3309591, 3702808, 3768345, 4423706, 3833883, 3899420, 3964957,
                    4030494, 4096031, 4161568, 4227105, 3375138, 3637283, 3440676,
                    3506213, 3571750, 4292647, 4358184, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 3276809, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3375138,
                    3637283, 3440676, 3506213, 3571750, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 3440676, 3506213,
                    3571750, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 3440676, 3506213, 3571750, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 3375138, 3637283,
                    3440676, 3506213, 3571750, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2818058,
                    2850827, 2883618, 2916387, 2523178, 3309591, 3702808, 3833883,
                    3899420, 3964957, 4030494, 4096031, 4161568, 4227105, 3375138,
                    3637283, 3440676, 3506213, 3571750, 4292647, 4358184, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3309591,
                    3702808, 3375138, 3637283, 3440676, 3506213, 3571750, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3309591,
                    3702808, 3375138, 3637283, 3440676, 3506213, 3571750, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3309591,
                    3702808, 3375138, 3637283, 3440676, 3506213, 3571750, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3309591,
                    3702808, 3375138, 3637283, 3440676, 3506213, 3571750, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2818058, 2850827, 2883618, 2916387, 2523178, 3309591,
                    3702808, 3833883, 3899420, 3964957, 4030494, 3375138, 3637283,
                    3440676, 3506213, 3571750, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2818058,
                    2850827, 2883618, 2916387, 2523178, 3309591, 3702808, 3833883,
                    3899420, 3964957, 4030494, 3375138, 3637283, 3440676, 3506213,
                    3571750, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 3309591, 3702808, 3833883, 3899420, 3964957, 4030494,
                    4096031, 4161568, 3375138, 3637283, 3440676, 3506213, 3571750,
                    2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 3309591, 3702808, 3833883, 3899420, 3964957, 4030494,
                    4096031, 4161568, 4227105, 3375138, 3637283, 3440676, 3506213,
                    3571750, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2818058, 2850827, 2883618, 2916387,
                    2523178, 3309591, 3702808, 3833883, 3899420, 3964957, 4030494,
                    4096031, 4161568, 4227105, 3375138, 3637283, 3440676, 3506213,
                    3571750, 4292647, 2149580801, 2149646338, 2149679107, 2149711876,
                    2149744645, 2149777414, 2326535, 2359304, 2818058, 2850827, 2883618,
                    2916387, 2523178, 3309591, 3702808, 3768345, 3833883, 3899420,
                    3964957, 4030494, 4096031, 4161568, 4227105, 3375138, 3637283,
                    3440676, 3506213, 3571750, 4292647, 4358184, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 4554786, 4718627,
                    4620324, 4653093, 4685862, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2555914,
                    2588683, 2621474, 2654243, 2523178, 4620324, 4653093, 4685862,
                    2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 4620324, 4653093, 4685862, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2555914, 2588683, 2621474, 2654243, 2523178, 4554786, 4718627,
                    4620324, 4653093, 4685862, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2555914,
                    2588683, 2621474, 2654243, 2523178, 4489239, 4784152, 4915227,
                    4980764, 5046301, 5111838, 5177375, 5242912, 5308449, 4554786,
                    4718627, 4620324, 4653093, 4685862, 5373991, 5439528, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 4489239,
                    4784152, 4554786, 4718627, 4620324, 4653093, 4685862, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 4489239,
                    4784152, 4554786, 4718627, 4620324, 4653093, 4685862, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 4489239,
                    4784152, 4554786, 4718627, 4620324, 4653093, 4685862, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 4489239,
                    4784152, 4554786, 4718627, 4620324, 4653093, 4685862, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2555914, 2588683, 2621474, 2654243, 2523178, 4489239,
                    4784152, 4915227, 4980764, 5046301, 5111838, 4554786, 4718627,
                    4620324, 4653093, 4685862, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2555914,
                    2588683, 2621474, 2654243, 2523178, 4489239, 4784152, 4915227,
                    4980764, 5046301, 5111838, 4554786, 4718627, 4620324, 4653093,
                    4685862, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 4489239, 4784152, 4915227, 4980764, 5046301, 5111838,
                    5177375, 5242912, 4554786, 4718627, 4620324, 4653093, 4685862,
                    2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 4489239, 4784152, 4915227, 4980764, 5046301, 5111838,
                    5177375, 5242912, 5308449, 4554786, 4718627, 4620324, 4653093,
                    4685862, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2555914, 2588683, 2621474, 2654243,
                    2523178, 4489239, 4784152, 4915227, 4980764, 5046301, 5111838,
                    5177375, 5242912, 5308449, 4554786, 4718627, 4620324, 4653093,
                    4685862, 5373991, 2149580801, 2149646338, 2149679107, 2149711876,
                    2149744645, 2149777414, 2326535, 2359304, 2555914, 2588683, 2621474,
                    2654243, 2523178, 4489239, 4784152, 4849689, 4915227, 4980764,
                    5046301, 5111838, 5177375, 5242912, 5308449, 4554786, 4718627,
                    4620324, 4653093, 4685862, 5373991, 5439528, 2153087021, 5668876,
                    5767191, 6062104, 6127641, 6783002, 6193179, 6258716, 6324253,
                    6389790, 6455327, 6520864, 6586401, 5832738, 5996579, 5898276,
                    5931045, 5963814, 6651943, 6717480, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2818058, 2850827, 2883618, 2916387, 2523178, 5734409, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5832738,
                    5996579, 5898276, 5931045, 5963814, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 5898276, 5931045,
                    5963814, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 5898276, 5931045, 5963814, 2149580801, 2149646338,
                    2149679107, 2149711876, 2149744645, 2149777414, 2326535, 2359304,
                    2392074, 2424843, 2457634, 2490403, 2523178, 5832738, 5996579,
                    5898276, 5931045, 5963814, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2392074,
                    2424843, 2457634, 2490403, 2523178, 5767191, 6062104, 6193179,
                    6258716, 6324253, 6389790, 6455327, 6520864, 6586401, 5832738,
                    5996579, 5898276, 5931045, 5963814, 6651943, 6717480, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5767191,
                    6062104, 5832738, 5996579, 5898276, 5931045, 5963814, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5767191,
                    6062104, 5832738, 5996579, 5898276, 5931045, 5963814, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5767191,
                    6062104, 5832738, 5996579, 5898276, 5931045, 5963814, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5767191,
                    6062104, 5832738, 5996579, 5898276, 5931045, 5963814, 2149580801,
                    2149646338, 2149679107, 2149711876, 2149744645, 2149777414, 2326535,
                    2359304, 2392074, 2424843, 2457634, 2490403, 2523178, 5767191,
                    6062104, 6193179, 6258716, 6324253, 6389790, 5832738, 5996579,
                    5898276, 5931045, 5963814, 2149580801, 2149646338, 2149679107,
                    2149711876, 2149744645, 2149777414, 2326535, 2359304, 2392074,
                    2424843, 2457634, 2490403, 2523178, 5767191, 6062104, 6193179,
                    6258716, 6324253, 6389790, 5832738, 5996579, 5898276, 5931045,
                    5963814, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 5767191, 6062104, 6193179, 6258716, 6324253, 6389790,
                    6455327, 6520864, 5832738, 5996579, 5898276, 5931045, 5963814,
                    2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 5767191, 6062104, 6193179, 6258716, 6324253, 6389790,
                    6455327, 6520864, 6586401, 5832738, 5996579, 5898276, 5931045,
                    5963814, 2149580801, 2149646338, 2149679107, 2149711876, 2149744645,
                    2149777414, 2326535, 2359304, 2392074, 2424843, 2457634, 2490403,
                    2523178, 5767191, 6062104, 6193179, 6258716, 6324253, 6389790,
                    6455327, 6520864, 6586401, 5832738, 5996579, 5898276, 5931045,
                    5963814, 6651943, 2149580801, 2149646338, 2149679107, 2149711876,
                    2149744645, 2149777414, 2326535, 2359304, 2392074, 2424843, 2457634,
                    2490403, 2523178, 5767191, 6062104, 6127641, 6193179, 6258716,
                    6324253, 6389790, 6455327, 6520864, 6586401, 5832738, 5996579,
                    5898276, 5931045, 5963814, 6651943, 6717480, 6881322, 2154659840,
                    2154659841, 2154659842, 2154659843, 2154659844, 2154659845,
                    2154659846, 2154659847, 2154659848, 2154659849, 2154659850,
                    2154659851, 2154659852, 2154659853, 2154659854, 2154659855,
                    2154659856, 2154659857, 2154659858, 2154659859, 2154659860,
                    2154659861, 2154659862, 2154659863, 2154659864, 2154659865,
                    2154659866, 2154659867, 2154659868, 2154659869, 2154659870,
                    2154659871, 2154659872, 2154659873, 2154659874, 2154659875,
                    2154659876, 2154659877, 2154659878, 2154659879, 2154659880, 6914089,
                    6946858, 7438379, 2154659840, 2154659841, 2154659842, 2154659843,
                    2154659844, 2154659845, 2154659846, 2154659847, 2154659848,
                    2154659849, 2154659850, 2154659851, 2154659852, 2154659853,
                    2154659854, 2154659855, 2154659856, 2154659857, 2154659858,
                    2154659859, 2154659860, 2154659861, 2154659862, 2154659863,
                    2154659864, 2154659865, 2154659866, 2154659867, 2154659868,
                    2154659869, 2154659870, 2154659871, 2154659872, 2154659873,
                    2154659874, 2154659875, 2154659876, 2154659877, 2154659878,
                    2154659879, 2154659880, 6946858, 2154659840, 2154659841, 2154659842,
                    2154659843, 2154659844, 2154659845, 2154659846, 2154659847,
                    2154659848, 2154659849, 2154659850, 2154659851, 2154659852,
                    2154659853, 2154659854, 2154659855, 2154659856, 2154659857,
                    2154659858, 2154659859, 2154659860, 2154659861, 2154659862,
                    2154659863, 2154659864, 2154659865, 2154659866, 2154659867,
                    2154659868, 2154659869, 2154659870, 2154659871, 2154659872,
                    2154659873, 2154659874, 2154659875, 2154659876, 2154659877,
                    2154659878, 2154659879, 2154659880, 6914089, 6946858, 6979627,
                    7045163, 2154659840, 2154659841, 2154659842, 2154659843, 2154659844,
                    2154659845, 2154659846, 2154659847, 2154659848, 2154659849,
                    2154659850, 2154659851, 2154659852, 2154659853, 2154659854,
                    2154659855, 2154659856, 2154659857, 2154659858, 2154659859,
                    2154659860, 2154659861, 2154659862, 2154659863, 2154659864,
                    2154659865, 2154659866, 2154659867, 2154659868, 2154659869,
                    2154659870, 2154659871, 2154659872, 2154659873, 2154659874,
                    2154659875, 2154659876, 2154659877, 2154659878, 2154659879,
                    2154659880, 7110697, 6946858, 2154659840, 2154659841, 2154659842,
                    2154659843, 2154659844, 2154659845, 2154659846, 2154659847,
                    2154659848, 2154659849, 2154659850, 2154659851, 2154659852,
                    2154659853, 2154659854, 2154659855, 2154659856, 2154659857,
                    2154659858, 2154659859, 2154659860, 2154659861, 2154659862,
                    2154659863, 2154659864, 2154659865, 2154659866, 2154659867,
                    2154659868, 2154659869, 2154659870, 2154659871, 2154659872,
                    2154659873, 2154659874, 2154659875, 2154659876, 2154659877,
                    2154659878, 2154659879, 2154659880, 6946858, 2154659840, 2154659841,
                    2154659842, 2154659843, 2154659844, 2154659845, 2154659846,
                    2154659847, 2154659848, 2154659849, 2154659850, 2154659851,
                    2154659852, 2154659853, 2154659854, 2154659855, 2154659856,
                    2154659857, 2154659858, 2154659859, 2154659860, 2154659861,
                    2154659862, 2154659863, 2154659864, 2154659865, 2154659866,
                    2154659867, 2154659868, 2154659869, 2154659870, 2154659871,
                    2154659872, 2154659873, 2154659874, 2154659875, 2154659876,
                    2154659877, 2154659878, 2154659879, 2154659880, 6946858, 7110697,
                    7340073, 2154659840, 2154659841, 2154659842, 2154659843, 2154659844,
                    2154659845, 2154659846, 2154659847, 2154659848, 2154659849,
                    2154659850, 2154659851, 2154659852, 2154659853, 2154659854,
                    2154659855, 2154659856, 2154659857, 2154659858, 2154659859,
                    2154659860, 2154659861, 2154659862, 2154659863, 2154659864,
                    2154659865, 2154659866, 2154659867, 2154659868, 2154659869,
                    2154659870, 2154659871, 2154659872, 2154659873, 2154659874,
                    2154659875, 2154659876, 2154659877, 2154659878, 2154659879,
                    2154659880, 6946858, 2154954752, 2154954753, 2154954754, 2154954755,
                    2154954756, 2154954757, 2154954758, 2154954759, 2154954760,
                    2154954761, 2154954762, 2154954763, 2154954764, 2154954765,
                    2154954766, 2154954767, 2154954768, 2154954769, 2154954770,
                    2154954771, 2154954772, 2154954773, 2154954774, 2154954775,
                    2154954776, 2154954777, 2154954778, 2154954779, 2154954780,
                    2154954781, 2154954782, 2154954783, 2154954784, 2154954785,
                    2154954786, 2154954787, 2154954788, 2154954789, 2154954790,
                    2154954791, 2154954792, 2154954793, 2154954794, 2154954795,
                    2154954752, 2154954753, 2154954754, 2154954755, 2154954756,
                    2154954757, 2154954758, 2154954759, 2154954760, 2154954761,
                    2154954762, 2154954763, 2154954764, 2154954765, 2154954766,
                    2154954767, 2154954768, 2154954769, 2154954770, 2154954771,
                    2154954772, 2154954773, 2154954774, 2154954775, 2154954776,
                    2154954777, 2154954778, 2154954779, 2154954780, 2154954781,
                    2154954782, 2154954783, 2154954784, 2154954785, 2154954786,
                    2154954787, 2154954788, 2154954789, 2154954790, 2154954791,
                    2154954792, 2154954793, 2154954794, 2154954795, 7569451, 2154954752,
                    2154954753, 2154954754, 2154954755, 2154954756, 2154954757,
                    2154954758, 2154954759, 2154954760, 2154954761, 2154954762,
                    2154954763, 2154954764, 2154954765, 2154954766, 2154954767,
                    2154954768, 2154954769, 2154954770, 2154954771, 2154954772,
                    2154954773, 2154954774, 2154954775, 2154954776, 2154954777,
                    2154954778, 2154954779, 2154954780, 2154954781, 2154954782,
                    2154954783, 2154954784, 2154954785, 2154954786, 2154954787,
                    2154954788, 2154954789, 2154954790, 2154954791, 2154954792,
                    2154954793, 2154954794, 2154954795, 2155151405,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 3, 4, 5, 5, 6, 7, 50, 51, 53, 56, 99, 142, 143, 143, 143, 144,
                    145, 147, 147, 148, 149, 149, 150, 151, 151, 152, 152, 153, 155, 156,
                    157, 157, 158, 160, 161, 162, 162, 163, 164, 164, 165, 208, 209, 209,
                    210, 212, 213, 214, 214, 215, 216, 216, 217, 260, 261, 261, 261, 261,
                    261, 304, 305, 305, 305, 318, 318, 318, 318, 318, 318, 318, 318, 318,
                    318, 331, 344, 357, 370, 383, 396, 409, 422, 435, 436, 436, 455, 468,
                    481, 494, 507, 520, 520, 520, 520, 520, 521, 534, 534, 553, 566, 567,
                    580, 593, 598, 611, 614, 627, 627, 640, 640, 653, 653, 666, 669, 682,
                    687, 700, 716, 729, 736, 749, 756, 769, 776, 789, 796, 809, 820, 833,
                    844, 857, 870, 883, 897, 910, 925, 938, 955, 968, 973, 986, 989,
                    1002, 1015, 1028, 1041, 1044, 1057, 1062, 1075, 1091, 1104, 1111,
                    1124, 1131, 1144, 1151, 1164, 1171, 1184, 1195, 1208, 1219, 1232,
                    1245, 1258, 1272, 1285, 1300, 1313, 1330, 1331, 1331, 1350, 1363,
                    1364, 1377, 1390, 1395, 1408, 1411, 1424, 1437, 1450, 1463, 1466,
                    1479, 1484, 1497, 1513, 1526, 1533, 1546, 1553, 1566, 1573, 1586,
                    1593, 1606, 1617, 1630, 1641, 1654, 1667, 1680, 1694, 1707, 1722,
                    1735, 1752, 1753, 1797, 1839, 1883, 1883, 1884, 1884, 1927, 1969,
                    2011, 2011, 2011, 2012, 2012, 2013, 2055, 2055, 2055, 2099, 2143,
                    2143, 2144, 2188, 2188, 2189, 2189,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2147549184, 2147614721, 2147614743, 2149515288, 2147647513,
                    2147680282, 2147614721, 2147647513, 2147680282, 2149351426,
                    2149351429, 2149351430, 2149351431, 2149351432, 2149351433,
                    2149351434, 2149351435, 2149351436, 2149384205, 2149416992,
                    2147745817, 2148335630, 2147844125, 2147844126, 2147876895,
                    2147844125, 2148007940, 2147647513, 2148106266, 2148073486,
                    2148204547, 2148204572, 2147647513, 2148171802, 2148302875,
                    2147647513, 2148270106, 2148204547, 2148401177, 2147647513,
                    2148466714, 2148565017, 2147647513, 2148630554, 2147647513,
                    2148728858, 2147844125, 2147844126, 2148859935, 2148958233,
                    2147647513, 2149023770, 2147647513, 2149122074, 2147844125,
                    2147844126, 2149253151, 2147844125, 2147844126, 2149449759,
                    2153054223, 2153119760, 2153119761, 2153119762, 2153054227,
                    2150531088, 2150531089, 2150498320, 2150498321, 2150465552,
                    2150465553, 2150432784, 2150432785, 2150170639, 2150236176,
                    2150236177, 2150236178, 2150170643, 2150531088, 2150531089,
                    2150498320, 2150498321, 2150465552, 2150465553, 2150432784,
                    2150432785, 2150563855, 2150662160, 2150662161, 2150662162,
                    2150563859, 2150531088, 2150531089, 2150498320, 2150498321,
                    2150465552, 2150465553, 2150432784, 2150432785, 2150236176,
                    2150236177, 2150236178, 2150629395, 2150727695, 2150662160,
                    2150662161, 2150662162, 2150727699, 2150662160, 2150662161,
                    2150662162, 2150629395, 2150826000, 2150826001, 2150826002,
                    2150891536, 2150891537, 2150891538, 2150957072, 2150957073,
                    2150957074, 2151022608, 2151022609, 2151022610, 2151088144,
                    2151088145, 2151088146, 2151153680, 2151153681, 2151153682,
                    2151219216, 2151219217, 2151219218, 2151284752, 2151284753,
                    2151284754, 2151350288, 2151350289, 2151350290, 2151415824,
                    2151415825, 2151415826, 2151481360, 2151481361, 2151481362,
                    2151546896, 2151546897, 2151546898, 2151612432, 2151612433,
                    2151612434, 2151677968, 2151677969, 2151677970, 2151743504,
                    2151743505, 2151743506, 2151809040, 2151809041, 2151809042,
                    2151874576, 2151874577, 2151874578, 2151940112, 2151940113,
                    2151940114, 2152005648, 2152005649, 2152005650, 2152071184,
                    2152071185, 2152071186, 2150957072, 2150957073, 2150957074,
                    2151022608, 2151022609, 2151022610, 2151088144, 2151088145,
                    2151088146, 2152235024, 2152235025, 2152235026, 2152300560,
                    2152300561, 2152300562, 2152366096, 2152366097, 2152366098,
                    2152431632, 2152431633, 2152431634, 2152497168, 2152497169,
                    2152497170, 2152562704, 2152562705, 2152562706, 2152628240,
                    2152628241, 2152628242, 2152693776, 2152693777, 2152693778,
                    2152759312, 2152759313, 2152759314, 2152824848, 2152824849,
                    2152824850, 2152890384, 2152890385, 2152890386, 2152955920,
                    2152955921, 2152955922, 2153021456, 2153021457, 2153021458,
                    2153185295, 2150662160, 2150662161, 2150662162, 2153185299,
                    2153119760, 2153119761, 2153119762, 2150629395, 2153283600,
                    2153283601, 2153283602, 2153349136, 2153349137, 2153349138,
                    2150957072, 2150957073, 2150957074, 2151022608, 2151022609,
                    2151022610, 2151088144, 2151088145, 2151088146, 2153512976,
                    2153512977, 2153512978, 2153578512, 2153578513, 2153578514,
                    2153644048, 2153644049, 2153644050, 2153709584, 2153709585,
                    2153709586, 2153775120, 2153775121, 2153775122, 2153840656,
                    2153840657, 2153840658, 2153906192, 2153906193, 2153906194,
                    2153971728, 2153971729, 2153971730, 2154037264, 2154037265,
                    2154037266, 2154102800, 2154102801, 2154102802, 2154168336,
                    2154168337, 2154168338, 2154233872, 2154233873, 2154233874,
                    2154299408, 2154299409, 2154299410, 2155118612, 2155020309,
                    2154561558, 2154561576, 2154659882, 2154627094, 2154790951,
                    2154627112, 2154889257, 2154659882, 2154496021, 2154561558,
                    2154561576, 2154659882, 2154561558, 2154725412, 2154725413,
                    2154758182, 2154659882, 2154627094, 2154627112, 2154692649,
                    2154659882, 2154627094, 2154659882, 2154725412, 2154627094,
                    2154627112, 2154856489, 2154659882, 2154954785, 2154954786,
                    2154987555, 2154954785, 2154954785, 2154954786, 2155085859,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 6, 6, 6, 9, 9, 20, 21, 21, 22, 25, 26, 26, 26, 26, 29, 29, 30,
                    30, 32, 34, 34, 35, 37, 37, 38, 38, 39, 39, 41, 41, 41, 42, 42, 44,
                    44, 44, 46, 46, 46, 46, 49, 49, 49, 50, 50, 52, 52, 52, 54, 54, 54,
                    54, 57, 57, 57, 57, 57, 57, 60, 60, 60, 60, 65, 65, 65, 65, 65, 65,
                    65, 65, 65, 65, 67, 69, 71, 73, 78, 80, 82, 84, 86, 86, 86, 86, 91,
                    93, 95, 97, 99, 99, 99, 99, 99, 99, 103, 103, 103, 108, 108, 112,
                    115, 115, 118, 118, 121, 121, 124, 124, 127, 127, 130, 130, 133, 133,
                    136, 136, 139, 139, 142, 142, 145, 145, 148, 148, 151, 151, 154, 154,
                    157, 157, 160, 160, 163, 163, 166, 166, 169, 169, 172, 172, 175, 178,
                    181, 184, 184, 187, 187, 190, 190, 193, 193, 196, 196, 199, 199, 202,
                    202, 205, 205, 208, 208, 211, 211, 214, 214, 217, 217, 220, 220, 220,
                    220, 220, 225, 225, 229, 232, 232, 235, 235, 238, 241, 244, 247, 247,
                    250, 250, 253, 253, 256, 256, 259, 259, 262, 262, 265, 265, 268, 268,
                    271, 271, 274, 274, 277, 277, 280, 280, 283, 283, 284, 288, 293, 297,
                    297, 297, 297, 302, 306, 308, 308, 308, 309, 309, 309, 313, 313, 313,
                    316, 317, 317, 317, 320, 320, 320, 320,
                ];
                static REDUCE_DATA: &[u32] = &[
                    0, 1, 77, 1, 1, 77, 2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77,
                    7, 1, 77, 8, 1, 77, 9, 1, 77, 10, 1, 77, 11, 1, 77, 12, 1, 77, 13, 1,
                    77, 14, 1, 77, 15, 1, 77, 16, 1, 77, 17, 1, 77, 18, 1, 77, 19, 1, 77,
                    20, 1, 77, 22, 1, 77, 23, 1, 77, 24, 1, 77, 25, 1, 77, 26, 1, 77, 27,
                    1, 77, 28, 1, 77, 29, 1, 77, 30, 1, 77, 31, 1, 77, 32, 1, 77, 33, 1,
                    77, 34, 1, 77, 35, 1, 77, 36, 1, 77, 37, 1, 77, 38, 1, 77, 39, 1, 77,
                    40, 1, 77, 41, 1, 77, 42, 1, 77, 43, 1, 77, 45, 1, 73, 0, 1, 77, 1,
                    1, 77, 2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 8,
                    1, 77, 9, 1, 77, 10, 1, 77, 11, 1, 77, 12, 1, 77, 13, 1, 77, 14, 1,
                    77, 15, 1, 77, 16, 1, 77, 17, 1, 77, 18, 1, 77, 19, 1, 77, 20, 1, 77,
                    22, 1, 77, 23, 1, 77, 24, 1, 77, 25, 1, 77, 26, 1, 77, 27, 1, 77, 28,
                    1, 77, 29, 1, 77, 30, 1, 77, 31, 1, 77, 32, 1, 77, 33, 1, 77, 34, 1,
                    77, 35, 1, 77, 36, 1, 77, 37, 1, 77, 38, 1, 77, 39, 1, 77, 40, 1, 77,
                    41, 1, 77, 42, 1, 77, 43, 1, 77, 45, 1, 72, 0, 1, 76, 1, 1, 76, 2, 1,
                    76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 8, 1, 76, 9, 1,
                    76, 10, 1, 76, 11, 1, 76, 12, 1, 76, 13, 1, 76, 14, 1, 76, 15, 1, 76,
                    16, 1, 76, 17, 1, 76, 18, 1, 76, 19, 1, 76, 20, 1, 76, 22, 1, 76, 23,
                    1, 76, 24, 1, 76, 25, 1, 76, 26, 1, 76, 27, 1, 76, 28, 1, 76, 29, 1,
                    76, 30, 1, 76, 31, 1, 76, 32, 1, 76, 33, 1, 76, 34, 1, 76, 35, 1, 76,
                    36, 1, 76, 37, 1, 76, 38, 1, 76, 39, 1, 76, 40, 1, 76, 41, 1, 76, 42,
                    1, 76, 43, 1, 76, 22, 1, 127, 22, 1, 126, 0, 1, 25, 1, 1, 25, 2, 1,
                    25, 3, 1, 25, 4, 1, 25, 5, 1, 25, 6, 1, 25, 7, 1, 25, 8, 1, 25, 9, 1,
                    25, 10, 1, 25, 11, 1, 25, 12, 1, 25, 13, 1, 25, 14, 1, 25, 15, 1, 25,
                    16, 1, 25, 17, 1, 25, 18, 1, 25, 19, 1, 25, 20, 1, 25, 21, 1, 25, 22,
                    1, 25, 23, 1, 25, 24, 1, 25, 25, 1, 25, 26, 1, 25, 27, 1, 25, 28, 1,
                    25, 29, 1, 25, 30, 1, 25, 31, 1, 25, 32, 1, 25, 33, 1, 25, 34, 1, 25,
                    35, 1, 25, 36, 1, 25, 37, 1, 25, 38, 1, 25, 39, 1, 25, 40, 1, 25, 41,
                    1, 25, 42, 1, 25, 43, 1, 25, 45, 1, 25, 0, 1, 26, 1, 1, 26, 2, 1, 26,
                    3, 1, 26, 4, 1, 26, 5, 1, 26, 6, 1, 26, 7, 1, 26, 8, 1, 26, 9, 1, 26,
                    10, 1, 26, 11, 1, 26, 12, 1, 26, 13, 1, 26, 14, 1, 26, 15, 1, 26, 16,
                    1, 26, 17, 1, 26, 18, 1, 26, 19, 1, 26, 20, 1, 26, 21, 1, 26, 22, 1,
                    26, 23, 1, 26, 24, 1, 26, 25, 1, 26, 26, 1, 26, 27, 1, 26, 28, 1, 26,
                    29, 1, 26, 30, 1, 26, 31, 1, 26, 32, 1, 26, 33, 1, 26, 34, 1, 26, 35,
                    1, 26, 36, 1, 26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 40, 1, 26, 41, 1,
                    26, 42, 1, 26, 43, 1, 26, 45, 1, 26, 1, 1, 77, 43, 1, 77, 0, 1, 14,
                    1, 1, 14, 2, 1, 14, 3, 1, 14, 4, 1, 14, 5, 1, 14, 6, 1, 14, 7, 1, 14,
                    8, 1, 14, 9, 1, 14, 10, 1, 14, 11, 1, 14, 12, 1, 14, 13, 1, 14, 14,
                    1, 14, 15, 1, 14, 16, 1, 14, 17, 1, 14, 18, 1, 14, 19, 1, 14, 20, 1,
                    14, 21, 1, 14, 22, 1, 14, 23, 1, 14, 24, 1, 14, 25, 1, 14, 26, 1, 14,
                    27, 1, 14, 28, 1, 14, 29, 1, 14, 30, 1, 14, 31, 1, 14, 32, 1, 14, 33,
                    1, 14, 34, 1, 14, 35, 1, 14, 36, 1, 14, 37, 1, 14, 38, 1, 14, 39, 1,
                    14, 40, 1, 14, 41, 1, 14, 42, 1, 14, 43, 1, 14, 45, 1, 14, 43, 1, 12,
                    41, 1, 77, 43, 1, 77, 41, 1, 11, 43, 1, 11, 43, 1, 13, 1, 1, 77, 1,
                    1, 78, 0, 1, 15, 1, 1, 15, 2, 1, 15, 3, 1, 15, 4, 1, 15, 5, 1, 15, 6,
                    1, 15, 7, 1, 15, 8, 1, 15, 9, 1, 15, 10, 1, 15, 11, 1, 15, 12, 1, 15,
                    13, 1, 15, 14, 1, 15, 15, 1, 15, 16, 1, 15, 17, 1, 15, 18, 1, 15, 19,
                    1, 15, 20, 1, 15, 21, 1, 15, 22, 1, 15, 23, 1, 15, 24, 1, 15, 25, 1,
                    15, 26, 1, 15, 27, 1, 15, 28, 1, 15, 29, 1, 15, 30, 1, 15, 31, 1, 15,
                    32, 1, 15, 33, 1, 15, 34, 1, 15, 35, 1, 15, 36, 1, 15, 37, 1, 15, 38,
                    1, 15, 39, 1, 15, 40, 1, 15, 41, 1, 15, 42, 1, 15, 43, 1, 15, 45, 1,
                    15, 22, 1, 77, 0, 1, 17, 1, 1, 17, 2, 1, 17, 3, 1, 17, 4, 1, 17, 5,
                    1, 17, 6, 1, 17, 7, 1, 17, 8, 1, 17, 9, 1, 17, 10, 1, 17, 11, 1, 17,
                    12, 1, 17, 13, 1, 17, 14, 1, 17, 15, 1, 17, 16, 1, 17, 17, 1, 17, 18,
                    1, 17, 19, 1, 17, 20, 1, 17, 21, 1, 17, 22, 1, 17, 23, 1, 17, 24, 1,
                    17, 25, 1, 17, 26, 1, 17, 27, 1, 17, 28, 1, 17, 29, 1, 17, 30, 1, 17,
                    31, 1, 17, 32, 1, 17, 33, 1, 17, 34, 1, 17, 35, 1, 17, 36, 1, 17, 37,
                    1, 17, 38, 1, 17, 39, 1, 17, 40, 1, 17, 41, 1, 17, 42, 1, 17, 43, 1,
                    17, 45, 1, 17, 22, 1, 77, 0, 1, 18, 1, 1, 18, 2, 1, 18, 3, 1, 18, 4,
                    1, 18, 5, 1, 18, 6, 1, 18, 7, 1, 18, 8, 1, 18, 9, 1, 18, 10, 1, 18,
                    11, 1, 18, 12, 1, 18, 13, 1, 18, 14, 1, 18, 15, 1, 18, 16, 1, 18, 17,
                    1, 18, 18, 1, 18, 19, 1, 18, 20, 1, 18, 21, 1, 18, 22, 1, 18, 23, 1,
                    18, 24, 1, 18, 25, 1, 18, 26, 1, 18, 27, 1, 18, 28, 1, 18, 29, 1, 18,
                    30, 1, 18, 31, 1, 18, 32, 1, 18, 33, 1, 18, 34, 1, 18, 35, 1, 18, 36,
                    1, 18, 37, 1, 18, 38, 1, 18, 39, 1, 18, 40, 1, 18, 41, 1, 18, 42, 1,
                    18, 43, 1, 18, 45, 1, 18, 22, 1, 77, 0, 1, 22, 1, 1, 22, 2, 1, 22, 3,
                    1, 22, 4, 1, 22, 5, 1, 22, 6, 1, 22, 7, 1, 22, 8, 1, 22, 9, 1, 22,
                    10, 1, 22, 11, 1, 22, 12, 1, 22, 13, 1, 22, 14, 1, 22, 15, 1, 22, 16,
                    1, 22, 17, 1, 22, 18, 1, 22, 19, 1, 22, 20, 1, 22, 21, 1, 22, 22, 1,
                    22, 23, 1, 22, 24, 1, 22, 25, 1, 22, 26, 1, 22, 27, 1, 22, 28, 1, 22,
                    29, 1, 22, 30, 1, 22, 31, 1, 22, 32, 1, 22, 33, 1, 22, 34, 1, 22, 35,
                    1, 22, 36, 1, 22, 37, 1, 22, 38, 1, 22, 39, 1, 22, 40, 1, 22, 41, 1,
                    22, 42, 1, 22, 43, 1, 22, 45, 1, 22, 22, 1, 127, 0, 1, 20, 1, 1, 20,
                    2, 1, 20, 3, 1, 20, 4, 1, 20, 5, 1, 20, 6, 1, 20, 7, 1, 20, 8, 1, 20,
                    9, 1, 20, 10, 1, 20, 11, 1, 20, 12, 1, 20, 13, 1, 20, 14, 1, 20, 15,
                    1, 20, 16, 1, 20, 17, 1, 20, 18, 1, 20, 19, 1, 20, 20, 1, 20, 21, 1,
                    20, 22, 1, 20, 23, 1, 20, 24, 1, 20, 25, 1, 20, 26, 1, 20, 27, 1, 20,
                    28, 1, 20, 29, 1, 20, 30, 1, 20, 31, 1, 20, 32, 1, 20, 33, 1, 20, 34,
                    1, 20, 35, 1, 20, 36, 1, 20, 37, 1, 20, 38, 1, 20, 39, 1, 20, 40, 1,
                    20, 41, 1, 20, 42, 1, 20, 43, 1, 20, 45, 1, 20, 22, 1, 77, 0, 1, 16,
                    1, 1, 16, 2, 1, 16, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16,
                    8, 1, 16, 9, 1, 16, 10, 1, 16, 11, 1, 16, 12, 1, 16, 13, 1, 16, 14,
                    1, 16, 15, 1, 16, 16, 1, 16, 17, 1, 16, 18, 1, 16, 19, 1, 16, 20, 1,
                    16, 21, 1, 16, 22, 1, 16, 23, 1, 16, 24, 1, 16, 25, 1, 16, 26, 1, 16,
                    27, 1, 16, 28, 1, 16, 29, 1, 16, 30, 1, 16, 31, 1, 16, 32, 1, 16, 33,
                    1, 16, 34, 1, 16, 35, 1, 16, 36, 1, 16, 37, 1, 16, 38, 1, 16, 39, 1,
                    16, 40, 1, 16, 41, 1, 16, 42, 1, 16, 43, 1, 16, 45, 1, 16, 22, 1, 77,
                    0, 1, 21, 1, 1, 21, 2, 1, 21, 3, 1, 21, 4, 1, 21, 5, 1, 21, 6, 1, 21,
                    7, 1, 21, 8, 1, 21, 9, 1, 21, 10, 1, 21, 11, 1, 21, 12, 1, 21, 13, 1,
                    21, 14, 1, 21, 15, 1, 21, 16, 1, 21, 17, 1, 21, 18, 1, 21, 19, 1, 21,
                    20, 1, 21, 21, 1, 21, 22, 1, 21, 23, 1, 21, 24, 1, 21, 25, 1, 21, 26,
                    1, 21, 27, 1, 21, 28, 1, 21, 29, 1, 21, 30, 1, 21, 31, 1, 21, 32, 1,
                    21, 33, 1, 21, 34, 1, 21, 35, 1, 21, 36, 1, 21, 37, 1, 21, 38, 1, 21,
                    39, 1, 21, 40, 1, 21, 41, 1, 21, 42, 1, 21, 43, 1, 21, 45, 1, 21, 22,
                    1, 127, 0, 1, 19, 1, 1, 19, 2, 1, 19, 3, 1, 19, 4, 1, 19, 5, 1, 19,
                    6, 1, 19, 7, 1, 19, 8, 1, 19, 9, 1, 19, 10, 1, 19, 11, 1, 19, 12, 1,
                    19, 13, 1, 19, 14, 1, 19, 15, 1, 19, 16, 1, 19, 17, 1, 19, 18, 1, 19,
                    19, 1, 19, 20, 1, 19, 21, 1, 19, 22, 1, 19, 23, 1, 19, 24, 1, 19, 25,
                    1, 19, 26, 1, 19, 27, 1, 19, 28, 1, 19, 29, 1, 19, 30, 1, 19, 31, 1,
                    19, 32, 1, 19, 33, 1, 19, 34, 1, 19, 35, 1, 19, 36, 1, 19, 37, 1, 19,
                    38, 1, 19, 39, 1, 19, 40, 1, 19, 41, 1, 19, 42, 1, 19, 43, 1, 19, 45,
                    1, 19, 0, 1, 23, 1, 1, 23, 2, 1, 23, 3, 1, 23, 4, 1, 23, 5, 1, 23, 6,
                    1, 23, 7, 1, 23, 8, 1, 23, 9, 1, 23, 10, 1, 23, 11, 1, 23, 12, 1, 23,
                    13, 1, 23, 14, 1, 23, 15, 1, 23, 16, 1, 23, 17, 1, 23, 18, 1, 23, 19,
                    1, 23, 20, 1, 23, 21, 1, 23, 22, 1, 23, 23, 1, 23, 24, 1, 23, 25, 1,
                    23, 26, 1, 23, 27, 1, 23, 28, 1, 23, 29, 1, 23, 30, 1, 23, 31, 1, 23,
                    32, 1, 23, 33, 1, 23, 34, 1, 23, 35, 1, 23, 36, 1, 23, 37, 1, 23, 38,
                    1, 23, 39, 1, 23, 40, 1, 23, 41, 1, 23, 42, 1, 23, 43, 1, 23, 45, 1,
                    23, 0, 1, 1, 1, 1, 1, 2, 1, 1, 3, 1, 1, 4, 1, 1, 5, 1, 1, 6, 1, 1, 7,
                    1, 1, 8, 1, 1, 9, 1, 1, 10, 1, 1, 11, 1, 1, 12, 1, 1, 13, 1, 1, 14,
                    1, 1, 15, 1, 1, 16, 1, 1, 17, 1, 1, 18, 1, 1, 19, 1, 1, 20, 1, 1, 21,
                    1, 1, 22, 1, 1, 23, 1, 1, 24, 1, 1, 25, 1, 1, 26, 1, 1, 27, 1, 1, 28,
                    1, 1, 29, 1, 1, 30, 1, 1, 31, 1, 1, 32, 1, 1, 33, 1, 1, 34, 1, 1, 35,
                    1, 1, 36, 1, 1, 37, 1, 1, 38, 1, 1, 39, 1, 1, 40, 1, 1, 41, 1, 1, 42,
                    1, 1, 43, 1, 1, 45, 1, 1, 0, 1, 2, 1, 1, 2, 2, 1, 2, 3, 1, 2, 4, 1,
                    2, 5, 1, 2, 6, 1, 2, 7, 1, 2, 8, 1, 2, 9, 1, 2, 10, 1, 2, 11, 1, 2,
                    12, 1, 2, 13, 1, 2, 14, 1, 2, 15, 1, 2, 16, 1, 2, 17, 1, 2, 18, 1, 2,
                    19, 1, 2, 20, 1, 2, 21, 1, 2, 22, 1, 2, 23, 1, 2, 24, 1, 2, 25, 1, 2,
                    26, 1, 2, 27, 1, 2, 28, 1, 2, 29, 1, 2, 30, 1, 2, 31, 1, 2, 32, 1, 2,
                    33, 1, 2, 34, 1, 2, 35, 1, 2, 36, 1, 2, 37, 1, 2, 38, 1, 2, 39, 1, 2,
                    40, 1, 2, 41, 1, 2, 42, 1, 2, 43, 1, 2, 45, 1, 2, 22, 1, 127, 0, 1,
                    24, 1, 1, 24, 2, 1, 24, 3, 1, 24, 4, 1, 24, 5, 1, 24, 6, 1, 24, 7, 1,
                    24, 8, 1, 24, 9, 1, 24, 10, 1, 24, 11, 1, 24, 12, 1, 24, 13, 1, 24,
                    14, 1, 24, 15, 1, 24, 16, 1, 24, 17, 1, 24, 18, 1, 24, 19, 1, 24, 20,
                    1, 24, 21, 1, 24, 22, 1, 24, 23, 1, 24, 24, 1, 24, 25, 1, 24, 26, 1,
                    24, 27, 1, 24, 28, 1, 24, 29, 1, 24, 30, 1, 24, 31, 1, 24, 32, 1, 24,
                    33, 1, 24, 34, 1, 24, 35, 1, 24, 36, 1, 24, 37, 1, 24, 38, 1, 24, 39,
                    1, 24, 40, 1, 24, 41, 1, 24, 42, 1, 24, 43, 1, 24, 45, 1, 24, 45, 1,
                    0, 9, 1, 35, 12, 1, 35, 23, 1, 35, 24, 1, 35, 25, 1, 35, 26, 1, 35,
                    27, 1, 35, 28, 1, 35, 29, 1, 35, 30, 1, 35, 31, 1, 35, 32, 1, 35, 33,
                    1, 35, 34, 1, 35, 35, 1, 35, 36, 1, 35, 37, 1, 35, 38, 1, 35, 39, 1,
                    35, 40, 1, 35, 43, 1, 35, 45, 1, 35, 9, 1, 28, 12, 1, 28, 23, 1, 28,
                    24, 1, 28, 25, 1, 28, 26, 1, 28, 27, 1, 28, 28, 1, 28, 29, 1, 28, 30,
                    1, 28, 31, 1, 28, 32, 1, 28, 33, 1, 28, 34, 1, 28, 35, 1, 28, 36, 1,
                    28, 37, 1, 28, 38, 1, 28, 39, 1, 28, 40, 1, 28, 43, 1, 28, 45, 1, 28,
                    9, 1, 29, 12, 1, 29, 23, 1, 29, 24, 1, 29, 25, 1, 29, 26, 1, 29, 27,
                    1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29, 31, 1, 29, 32, 1, 29, 33, 1,
                    29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29,
                    40, 1, 29, 43, 1, 29, 45, 1, 29, 9, 1, 30, 12, 1, 30, 23, 1, 30, 24,
                    1, 30, 25, 1, 30, 26, 1, 30, 27, 1, 30, 28, 1, 30, 29, 1, 30, 30, 1,
                    30, 31, 1, 30, 32, 1, 30, 33, 1, 30, 34, 1, 30, 35, 1, 30, 36, 1, 30,
                    37, 1, 30, 38, 1, 30, 39, 1, 30, 40, 1, 30, 43, 1, 30, 45, 1, 30, 9,
                    1, 31, 12, 1, 31, 23, 1, 31, 24, 1, 31, 25, 1, 31, 26, 1, 31, 27, 1,
                    31, 28, 1, 31, 29, 1, 31, 30, 1, 31, 31, 1, 31, 32, 1, 31, 33, 1, 31,
                    34, 1, 31, 35, 1, 31, 36, 1, 31, 37, 1, 31, 38, 1, 31, 39, 1, 31, 40,
                    1, 31, 43, 1, 31, 45, 1, 31, 9, 1, 32, 12, 1, 32, 23, 1, 32, 24, 1,
                    32, 25, 1, 32, 26, 1, 32, 27, 1, 32, 28, 1, 32, 29, 1, 32, 30, 1, 32,
                    31, 1, 32, 32, 1, 32, 33, 1, 32, 34, 1, 32, 35, 1, 32, 36, 1, 32, 37,
                    1, 32, 38, 1, 32, 39, 1, 32, 40, 1, 32, 43, 1, 32, 45, 1, 32, 9, 1,
                    33, 12, 1, 33, 23, 1, 33, 24, 1, 33, 25, 1, 33, 26, 1, 33, 27, 1, 33,
                    28, 1, 33, 29, 1, 33, 30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33, 34,
                    1, 33, 35, 1, 33, 36, 1, 33, 37, 1, 33, 38, 1, 33, 39, 1, 33, 40, 1,
                    33, 43, 1, 33, 45, 1, 33, 9, 1, 34, 12, 1, 34, 23, 1, 34, 24, 1, 34,
                    25, 1, 34, 26, 1, 34, 27, 1, 34, 28, 1, 34, 29, 1, 34, 30, 1, 34, 31,
                    1, 34, 32, 1, 34, 33, 1, 34, 34, 1, 34, 35, 1, 34, 36, 1, 34, 37, 1,
                    34, 38, 1, 34, 39, 1, 34, 40, 1, 34, 43, 1, 34, 45, 1, 34, 9, 1, 36,
                    12, 1, 36, 23, 1, 36, 24, 1, 36, 25, 1, 36, 26, 1, 36, 27, 1, 36, 28,
                    1, 36, 29, 1, 36, 30, 1, 36, 31, 1, 36, 32, 1, 36, 33, 1, 36, 34, 1,
                    36, 35, 1, 36, 36, 1, 36, 37, 1, 36, 38, 1, 36, 39, 1, 36, 40, 1, 36,
                    43, 1, 36, 45, 1, 36, 43, 1, 61, 9, 1, 38, 12, 1, 38, 23, 1, 38, 24,
                    1, 38, 25, 1, 38, 26, 1, 38, 27, 1, 38, 28, 1, 38, 29, 1, 38, 30, 1,
                    38, 31, 1, 38, 32, 1, 38, 33, 1, 38, 34, 1, 38, 35, 1, 38, 36, 1, 38,
                    37, 1, 38, 38, 1, 38, 39, 1, 38, 40, 1, 38, 43, 1, 38, 45, 1, 38, 9,
                    1, 39, 12, 1, 39, 23, 1, 39, 24, 1, 39, 25, 1, 39, 26, 1, 39, 27, 1,
                    39, 28, 1, 39, 29, 1, 39, 30, 1, 39, 31, 1, 39, 32, 1, 39, 33, 1, 39,
                    34, 1, 39, 35, 1, 39, 36, 1, 39, 37, 1, 39, 38, 1, 39, 39, 1, 39, 40,
                    1, 39, 43, 1, 39, 45, 1, 39, 9, 1, 40, 12, 1, 40, 23, 1, 40, 24, 1,
                    40, 25, 1, 40, 26, 1, 40, 27, 1, 40, 28, 1, 40, 29, 1, 40, 30, 1, 40,
                    31, 1, 40, 32, 1, 40, 33, 1, 40, 34, 1, 40, 35, 1, 40, 36, 1, 40, 37,
                    1, 40, 38, 1, 40, 39, 1, 40, 40, 1, 40, 43, 1, 40, 45, 1, 40, 9, 1,
                    41, 12, 1, 41, 23, 1, 41, 24, 1, 41, 25, 1, 41, 26, 1, 41, 27, 1, 41,
                    28, 1, 41, 29, 1, 41, 30, 1, 41, 31, 1, 41, 32, 1, 41, 33, 1, 41, 34,
                    1, 41, 35, 1, 41, 36, 1, 41, 37, 1, 41, 38, 1, 41, 39, 1, 41, 40, 1,
                    41, 43, 1, 41, 45, 1, 41, 9, 1, 62, 43, 1, 62, 45, 1, 62, 9, 1, 61,
                    9, 1, 49, 12, 1, 49, 23, 1, 49, 24, 1, 49, 25, 1, 49, 26, 1, 49, 27,
                    1, 49, 28, 1, 49, 29, 1, 49, 30, 1, 49, 31, 1, 49, 32, 1, 49, 33, 1,
                    49, 39, 1, 49, 40, 1, 49, 9, 1, 47, 12, 1, 47, 23, 1, 47, 24, 1, 47,
                    25, 1, 47, 26, 1, 47, 27, 1, 47, 28, 1, 47, 29, 1, 47, 30, 1, 47, 31,
                    1, 47, 32, 1, 47, 33, 1, 47, 34, 1, 47, 35, 1, 47, 39, 1, 47, 40, 1,
                    47, 9, 1, 43, 12, 1, 43, 23, 1, 43, 24, 1, 43, 25, 1, 43, 26, 1, 43,
                    27, 1, 43, 28, 1, 43, 29, 1, 43, 30, 1, 43, 31, 1, 43, 32, 1, 43, 33,
                    1, 43, 34, 1, 43, 35, 1, 43, 36, 1, 43, 37, 1, 43, 38, 1, 43, 39, 1,
                    43, 40, 1, 43, 43, 1, 43, 45, 1, 43, 9, 1, 44, 12, 1, 44, 23, 1, 44,
                    24, 1, 44, 25, 1, 44, 26, 1, 44, 27, 1, 44, 28, 1, 44, 29, 1, 44, 30,
                    1, 44, 31, 1, 44, 32, 1, 44, 33, 1, 44, 34, 1, 44, 35, 1, 44, 36, 1,
                    44, 37, 1, 44, 38, 1, 44, 39, 1, 44, 40, 1, 44, 43, 1, 44, 45, 1, 44,
                    9, 1, 45, 12, 1, 45, 23, 1, 45, 24, 1, 45, 25, 1, 45, 26, 1, 45, 27,
                    1, 45, 28, 1, 45, 29, 1, 45, 30, 1, 45, 31, 1, 45, 32, 1, 45, 33, 1,
                    45, 34, 1, 45, 35, 1, 45, 36, 1, 45, 37, 1, 45, 38, 1, 45, 39, 1, 45,
                    40, 1, 45, 43, 1, 45, 45, 1, 45, 9, 1, 46, 12, 1, 46, 23, 1, 46, 24,
                    1, 46, 25, 1, 46, 26, 1, 46, 27, 1, 46, 28, 1, 46, 29, 1, 46, 30, 1,
                    46, 31, 1, 46, 32, 1, 46, 33, 1, 46, 34, 1, 46, 35, 1, 46, 39, 1, 46,
                    40, 1, 46, 9, 1, 48, 12, 1, 48, 23, 1, 48, 24, 1, 48, 25, 1, 48, 26,
                    1, 48, 27, 1, 48, 28, 1, 48, 29, 1, 48, 30, 1, 48, 31, 1, 48, 32, 1,
                    48, 33, 1, 48, 39, 1, 48, 40, 1, 48, 9, 1, 59, 12, 1, 59, 25, 1, 59,
                    26, 1, 59, 9, 1, 52, 12, 1, 52, 25, 1, 52, 26, 1, 52, 27, 1, 52, 28,
                    1, 52, 29, 1, 52, 30, 1, 52, 31, 1, 52, 32, 1, 52, 33, 1, 52, 39, 1,
                    52, 40, 1, 52, 9, 1, 53, 12, 1, 53, 25, 1, 53, 26, 1, 53, 27, 1, 53,
                    28, 1, 53, 29, 1, 53, 30, 1, 53, 31, 1, 53, 32, 1, 53, 33, 1, 53, 39,
                    1, 53, 40, 1, 53, 9, 1, 50, 12, 1, 50, 25, 1, 50, 26, 1, 50, 27, 1,
                    50, 28, 1, 50, 29, 1, 50, 30, 1, 50, 31, 1, 50, 32, 1, 50, 33, 1, 50,
                    39, 1, 50, 40, 1, 50, 9, 1, 51, 12, 1, 51, 25, 1, 51, 26, 1, 51, 27,
                    1, 51, 28, 1, 51, 29, 1, 51, 30, 1, 51, 31, 1, 51, 32, 1, 51, 33, 1,
                    51, 39, 1, 51, 40, 1, 51, 9, 1, 54, 12, 1, 54, 25, 1, 54, 26, 1, 54,
                    31, 1, 54, 32, 1, 54, 33, 1, 54, 39, 1, 54, 40, 1, 54, 9, 1, 55, 12,
                    1, 55, 25, 1, 55, 26, 1, 55, 31, 1, 55, 32, 1, 55, 33, 1, 55, 39, 1,
                    55, 40, 1, 55, 9, 1, 56, 12, 1, 56, 25, 1, 56, 26, 1, 56, 33, 1, 56,
                    39, 1, 56, 40, 1, 56, 9, 1, 57, 12, 1, 57, 25, 1, 57, 26, 1, 57, 39,
                    1, 57, 40, 1, 57, 9, 1, 58, 12, 1, 58, 25, 1, 58, 26, 1, 58, 40, 1,
                    58, 9, 1, 60, 12, 1, 60, 26, 1, 60, 12, 1, 49, 23, 1, 49, 24, 1, 49,
                    25, 1, 49, 26, 1, 49, 27, 1, 49, 28, 1, 49, 29, 1, 49, 30, 1, 49, 31,
                    1, 49, 32, 1, 49, 33, 1, 49, 39, 1, 49, 40, 1, 49, 43, 1, 49, 12, 1,
                    47, 23, 1, 47, 24, 1, 47, 25, 1, 47, 26, 1, 47, 27, 1, 47, 28, 1, 47,
                    29, 1, 47, 30, 1, 47, 31, 1, 47, 32, 1, 47, 33, 1, 47, 34, 1, 47, 35,
                    1, 47, 39, 1, 47, 40, 1, 47, 43, 1, 47, 12, 1, 46, 23, 1, 46, 24, 1,
                    46, 25, 1, 46, 26, 1, 46, 27, 1, 46, 28, 1, 46, 29, 1, 46, 30, 1, 46,
                    31, 1, 46, 32, 1, 46, 33, 1, 46, 34, 1, 46, 35, 1, 46, 39, 1, 46, 40,
                    1, 46, 43, 1, 46, 12, 1, 48, 23, 1, 48, 24, 1, 48, 25, 1, 48, 26, 1,
                    48, 27, 1, 48, 28, 1, 48, 29, 1, 48, 30, 1, 48, 31, 1, 48, 32, 1, 48,
                    33, 1, 48, 39, 1, 48, 40, 1, 48, 43, 1, 48, 12, 1, 59, 25, 1, 59, 26,
                    1, 59, 43, 1, 59, 12, 1, 52, 25, 1, 52, 26, 1, 52, 27, 1, 52, 28, 1,
                    52, 29, 1, 52, 30, 1, 52, 31, 1, 52, 32, 1, 52, 33, 1, 52, 39, 1, 52,
                    40, 1, 52, 43, 1, 52, 12, 1, 53, 25, 1, 53, 26, 1, 53, 27, 1, 53, 28,
                    1, 53, 29, 1, 53, 30, 1, 53, 31, 1, 53, 32, 1, 53, 33, 1, 53, 39, 1,
                    53, 40, 1, 53, 43, 1, 53, 12, 1, 50, 25, 1, 50, 26, 1, 50, 27, 1, 50,
                    28, 1, 50, 29, 1, 50, 30, 1, 50, 31, 1, 50, 32, 1, 50, 33, 1, 50, 39,
                    1, 50, 40, 1, 50, 43, 1, 50, 12, 1, 51, 25, 1, 51, 26, 1, 51, 27, 1,
                    51, 28, 1, 51, 29, 1, 51, 30, 1, 51, 31, 1, 51, 32, 1, 51, 33, 1, 51,
                    39, 1, 51, 40, 1, 51, 43, 1, 51, 12, 1, 54, 25, 1, 54, 26, 1, 54, 31,
                    1, 54, 32, 1, 54, 33, 1, 54, 39, 1, 54, 40, 1, 54, 43, 1, 54, 12, 1,
                    55, 25, 1, 55, 26, 1, 55, 31, 1, 55, 32, 1, 55, 33, 1, 55, 39, 1, 55,
                    40, 1, 55, 43, 1, 55, 12, 1, 56, 25, 1, 56, 26, 1, 56, 33, 1, 56, 39,
                    1, 56, 40, 1, 56, 43, 1, 56, 12, 1, 57, 25, 1, 57, 26, 1, 57, 39, 1,
                    57, 40, 1, 57, 43, 1, 57, 12, 1, 58, 25, 1, 58, 26, 1, 58, 40, 1, 58,
                    43, 1, 58, 12, 1, 60, 26, 1, 60, 43, 1, 60, 45, 1, 61, 12, 1, 49, 23,
                    1, 49, 24, 1, 49, 25, 1, 49, 26, 1, 49, 27, 1, 49, 28, 1, 49, 29, 1,
                    49, 30, 1, 49, 31, 1, 49, 32, 1, 49, 33, 1, 49, 39, 1, 49, 40, 1, 49,
                    45, 1, 49, 12, 1, 47, 23, 1, 47, 24, 1, 47, 25, 1, 47, 26, 1, 47, 27,
                    1, 47, 28, 1, 47, 29, 1, 47, 30, 1, 47, 31, 1, 47, 32, 1, 47, 33, 1,
                    47, 34, 1, 47, 35, 1, 47, 39, 1, 47, 40, 1, 47, 45, 1, 47, 12, 1, 46,
                    23, 1, 46, 24, 1, 46, 25, 1, 46, 26, 1, 46, 27, 1, 46, 28, 1, 46, 29,
                    1, 46, 30, 1, 46, 31, 1, 46, 32, 1, 46, 33, 1, 46, 34, 1, 46, 35, 1,
                    46, 39, 1, 46, 40, 1, 46, 45, 1, 46, 12, 1, 48, 23, 1, 48, 24, 1, 48,
                    25, 1, 48, 26, 1, 48, 27, 1, 48, 28, 1, 48, 29, 1, 48, 30, 1, 48, 31,
                    1, 48, 32, 1, 48, 33, 1, 48, 39, 1, 48, 40, 1, 48, 45, 1, 48, 12, 1,
                    59, 25, 1, 59, 26, 1, 59, 45, 1, 59, 12, 1, 52, 25, 1, 52, 26, 1, 52,
                    27, 1, 52, 28, 1, 52, 29, 1, 52, 30, 1, 52, 31, 1, 52, 32, 1, 52, 33,
                    1, 52, 39, 1, 52, 40, 1, 52, 45, 1, 52, 12, 1, 53, 25, 1, 53, 26, 1,
                    53, 27, 1, 53, 28, 1, 53, 29, 1, 53, 30, 1, 53, 31, 1, 53, 32, 1, 53,
                    33, 1, 53, 39, 1, 53, 40, 1, 53, 45, 1, 53, 12, 1, 50, 25, 1, 50, 26,
                    1, 50, 27, 1, 50, 28, 1, 50, 29, 1, 50, 30, 1, 50, 31, 1, 50, 32, 1,
                    50, 33, 1, 50, 39, 1, 50, 40, 1, 50, 45, 1, 50, 12, 1, 51, 25, 1, 51,
                    26, 1, 51, 27, 1, 51, 28, 1, 51, 29, 1, 51, 30, 1, 51, 31, 1, 51, 32,
                    1, 51, 33, 1, 51, 39, 1, 51, 40, 1, 51, 45, 1, 51, 12, 1, 54, 25, 1,
                    54, 26, 1, 54, 31, 1, 54, 32, 1, 54, 33, 1, 54, 39, 1, 54, 40, 1, 54,
                    45, 1, 54, 12, 1, 55, 25, 1, 55, 26, 1, 55, 31, 1, 55, 32, 1, 55, 33,
                    1, 55, 39, 1, 55, 40, 1, 55, 45, 1, 55, 12, 1, 56, 25, 1, 56, 26, 1,
                    56, 33, 1, 56, 39, 1, 56, 40, 1, 56, 45, 1, 56, 12, 1, 57, 25, 1, 57,
                    26, 1, 57, 39, 1, 57, 40, 1, 57, 45, 1, 57, 12, 1, 58, 25, 1, 58, 26,
                    1, 58, 40, 1, 58, 45, 1, 58, 12, 1, 60, 26, 1, 60, 45, 1, 60, 41, 1,
                    220, 43, 1, 220, 0, 1, 67, 1, 1, 67, 2, 1, 67, 3, 1, 67, 4, 1, 67, 5,
                    1, 67, 6, 1, 67, 7, 1, 67, 8, 1, 67, 9, 1, 67, 10, 1, 67, 11, 1, 67,
                    12, 1, 67, 13, 1, 67, 14, 1, 67, 15, 1, 67, 16, 1, 67, 17, 1, 67, 18,
                    1, 67, 19, 1, 67, 20, 1, 67, 21, 1, 67, 22, 1, 67, 23, 1, 67, 24, 1,
                    67, 25, 1, 67, 26, 1, 67, 27, 1, 67, 28, 1, 67, 29, 1, 67, 30, 1, 67,
                    31, 1, 67, 32, 1, 67, 33, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 38, 1, 67, 39, 1, 67, 40, 1, 67, 41, 1, 67, 42, 1, 67, 43, 1,
                    67, 0, 1, 68, 1, 1, 68, 2, 1, 68, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1,
                    68, 7, 1, 68, 8, 1, 68, 9, 1, 68, 10, 1, 68, 11, 1, 68, 12, 1, 68,
                    13, 1, 68, 14, 1, 68, 15, 1, 68, 16, 1, 68, 17, 1, 68, 18, 1, 68, 19,
                    1, 68, 20, 1, 68, 21, 1, 68, 22, 1, 68, 23, 1, 68, 24, 1, 68, 25, 1,
                    68, 26, 1, 68, 27, 1, 68, 28, 1, 68, 29, 1, 68, 30, 1, 68, 31, 1, 68,
                    32, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 38,
                    1, 68, 39, 1, 68, 40, 1, 68, 41, 1, 68, 42, 1, 68, 43, 1, 68, 43, 1,
                    214, 41, 1, 220, 43, 1, 220, 41, 1, 219, 43, 1, 219, 0, 1, 69, 1, 1,
                    69, 2, 1, 69, 3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 8, 1,
                    69, 9, 1, 69, 10, 1, 69, 11, 1, 69, 12, 1, 69, 13, 1, 69, 14, 1, 69,
                    15, 1, 69, 16, 1, 69, 17, 1, 69, 18, 1, 69, 19, 1, 69, 20, 1, 69, 21,
                    1, 69, 22, 1, 69, 23, 1, 69, 24, 1, 69, 25, 1, 69, 26, 1, 69, 27, 1,
                    69, 28, 1, 69, 29, 1, 69, 30, 1, 69, 31, 1, 69, 32, 1, 69, 33, 1, 69,
                    34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 38, 1, 69, 39, 1, 69, 40,
                    1, 69, 41, 1, 69, 42, 1, 69, 43, 1, 69, 41, 1, 210, 43, 1, 210, 43,
                    1, 213, 43, 1, 65, 43, 1, 66, 41, 1, 220, 43, 1, 220, 41, 1, 216, 43,
                    1, 216, 41, 1, 215, 43, 1, 215, 45, 1, 209, 45, 1, 208, 45, 1, 63,
                    45, 1, 209, 45, 1, 64,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 132, 132, 132, 264, 393, 393, 393, 393, 393, 396, 399, 399,
                    534, 669, 675, 675, 675, 810, 813, 819, 825, 828, 831, 834, 834, 969,
                    969, 969, 972, 972, 1107, 1107, 1107, 1110, 1110, 1245, 1248, 1248,
                    1383, 1383, 1386, 1386, 1521, 1521, 1521, 1524, 1524, 1659, 1662,
                    1662, 1797, 1797, 1800, 1800, 1935, 2070, 2205, 2340, 2343, 2343,
                    2478, 2481, 2481, 2481, 2547, 2613, 2679, 2745, 2811, 2877, 2943,
                    3009, 3009, 3009, 3009, 3009, 3009, 3009, 3009, 3009, 3009, 3009,
                    3075, 3078, 3078, 3078, 3078, 3078, 3078, 3144, 3210, 3276, 3342,
                    3342, 3342, 3351, 3354, 3354, 3354, 3354, 3354, 3399, 3399, 3450,
                    3450, 3516, 3516, 3582, 3582, 3648, 3648, 3699, 3699, 3744, 3744,
                    3756, 3756, 3795, 3795, 3834, 3834, 3873, 3873, 3912, 3912, 3939,
                    3939, 3966, 3966, 3987, 3987, 4005, 4005, 4020, 4020, 4029, 4029,
                    4074, 4074, 4125, 4125, 4125, 4125, 4125, 4176, 4176, 4221, 4221,
                    4233, 4233, 4272, 4272, 4311, 4311, 4350, 4350, 4389, 4389, 4416,
                    4416, 4443, 4443, 4464, 4464, 4482, 4482, 4497, 4497, 4506, 4506,
                    4506, 4509, 4509, 4509, 4509, 4509, 4554, 4554, 4605, 4605, 4605,
                    4605, 4605, 4656, 4656, 4701, 4701, 4713, 4713, 4752, 4752, 4791,
                    4791, 4830, 4830, 4869, 4869, 4896, 4896, 4923, 4923, 4944, 4944,
                    4962, 4962, 4977, 4977, 4986, 4986, 4986, 4992, 4992, 5124, 5124,
                    5256, 5259, 5265, 5271, 5403, 5409, 5412, 5415, 5418, 5424, 5430,
                    5436, 5439, 5442, 5445, 5445, 5448, 5451, 5451, 5451,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    3, 67108938, 5, 67108938, 6, 50331723, 50, 67108938, 52, 50331723,
                    56, 16777340, 57, 16777340, 58, 16777340, 59, 16777340, 60, 16777340,
                    61, 16777340, 62, 16777340, 63, 16777340, 64, 16777340, 65, 16777340,
                    66, 16777340, 67, 16777340, 68, 16777340, 69, 16777340, 70, 16777340,
                    71, 16777340, 72, 16777340, 73, 16777340, 74, 16777340, 75, 16777340,
                    76, 16777340, 77, 16777340, 78, 16777340, 79, 16777340, 80, 16777340,
                    81, 16777340, 82, 16777340, 83, 16777340, 84, 16777340, 85, 16777340,
                    86, 16777340, 87, 16777340, 88, 16777340, 89, 16777340, 90, 16777340,
                    91, 16777340, 92, 16777340, 93, 16777340, 94, 16777340, 95, 16777340,
                    96, 16777340, 97, 16777340, 98, 16777340, 99, 33554557, 100,
                    33554557, 101, 33554557, 102, 33554557, 103, 33554557, 104, 33554557,
                    105, 33554557, 106, 33554557, 107, 33554557, 108, 33554557, 109,
                    33554557, 110, 33554557, 111, 33554557, 112, 33554557, 113, 33554557,
                    114, 33554557, 115, 33554557, 116, 33554557, 117, 33554557, 118,
                    33554557, 119, 33554557, 120, 33554557, 121, 33554557, 122, 33554557,
                    123, 33554557, 124, 33554557, 125, 33554557, 126, 33554557, 127,
                    33554557, 128, 33554557, 129, 33554557, 130, 33554557, 131, 33554557,
                    132, 33554557, 133, 33554557, 134, 33554557, 135, 33554557, 136,
                    33554557, 137, 33554557, 138, 33554557, 139, 33554557, 140, 33554557,
                    141, 33554557, 143, 67108938, 148, 67108938, 150, 67108938, 152,
                    67108938, 154, 50331723, 155, 67108938, 157, 67108938, 159, 50331723,
                    160, 67108938, 162, 67108938, 165, 16777340, 166, 16777340, 167,
                    16777340, 168, 16777340, 169, 16777340, 170, 16777340, 171, 16777340,
                    172, 16777340, 173, 16777340, 174, 16777340, 175, 16777340, 176,
                    16777340, 177, 16777340, 178, 16777340, 179, 16777340, 180, 16777340,
                    181, 16777340, 182, 16777340, 183, 16777340, 184, 16777340, 185,
                    16777340, 186, 16777340, 187, 16777340, 188, 16777340, 189, 16777340,
                    190, 16777340, 191, 16777340, 192, 16777340, 193, 16777340, 194,
                    16777340, 195, 16777340, 196, 16777340, 197, 16777340, 198, 16777340,
                    199, 16777340, 200, 16777340, 201, 16777340, 202, 16777340, 203,
                    16777340, 204, 16777340, 205, 16777340, 206, 16777340, 207, 16777340,
                    209, 67108938, 211, 50331723, 212, 67108938, 214, 67108938, 217,
                    16777340, 218, 16777340, 219, 16777340, 220, 16777340, 221, 16777340,
                    222, 16777340, 223, 16777340, 224, 16777340, 225, 16777340, 226,
                    16777340, 227, 16777340, 228, 16777340, 229, 16777340, 230, 16777340,
                    231, 16777340, 232, 16777340, 233, 16777340, 234, 16777340, 235,
                    16777340, 236, 16777340, 237, 16777340, 238, 16777340, 239, 16777340,
                    240, 16777340, 241, 16777340, 242, 16777340, 243, 16777340, 244,
                    16777340, 245, 16777340, 246, 16777340, 247, 16777340, 248, 16777340,
                    249, 16777340, 250, 16777340, 251, 16777340, 252, 16777340, 253,
                    16777340, 254, 16777340, 255, 16777340, 256, 16777340, 257, 16777340,
                    258, 16777340, 259, 16777340, 261, 16777340, 262, 16777340, 263,
                    16777340, 264, 16777340, 265, 16777340, 266, 16777340, 267, 16777340,
                    268, 16777340, 269, 16777340, 270, 16777340, 271, 16777340, 272,
                    16777340, 273, 16777340, 274, 16777340, 275, 16777340, 276, 16777340,
                    277, 16777340, 278, 16777340, 279, 16777340, 280, 16777340, 281,
                    16777340, 282, 16777340, 283, 16777340, 284, 16777340, 285, 16777340,
                    286, 16777340, 287, 16777340, 288, 16777340, 289, 16777340, 290,
                    16777340, 291, 16777340, 292, 16777340, 293, 16777340, 294, 16777340,
                    295, 16777340, 296, 16777340, 297, 16777340, 298, 16777340, 299,
                    16777340, 300, 16777340, 301, 16777340, 302, 16777340, 303, 16777340,
                    2055, 16777422, 2056, 16777422, 2057, 16777422, 2058, 16777422, 2059,
                    16777422, 2060, 16777422, 2061, 16777422, 2062, 16777422, 2063,
                    16777422, 2064, 16777422, 2065, 16777422, 2066, 16777422, 2067,
                    16777422, 2068, 16777422, 2069, 16777422, 2070, 16777422, 2071,
                    16777422, 2072, 16777422, 2073, 16777422, 2074, 16777422, 2075,
                    16777422, 2076, 16777422, 2077, 16777422, 2078, 16777422, 2079,
                    16777422, 2080, 16777422, 2081, 16777422, 2082, 16777422, 2083,
                    16777422, 2084, 16777422, 2085, 16777422, 2086, 16777422, 2087,
                    16777422, 2088, 16777422, 2089, 16777422, 2090, 16777422, 2091,
                    16777422, 2092, 16777422, 2093, 16777422, 2094, 16777422, 2095,
                    16777422, 2096, 16777422, 2097, 16777422, 2098, 16777422, 2099,
                    33554639, 2100, 33554639, 2101, 33554639, 2102, 33554639, 2103,
                    33554639, 2104, 33554639, 2105, 33554639, 2106, 33554639, 2107,
                    33554639, 2108, 33554639, 2109, 33554639, 2110, 33554639, 2111,
                    33554639, 2112, 33554639, 2113, 33554639, 2114, 33554639, 2115,
                    33554639, 2116, 33554639, 2117, 33554639, 2118, 33554639, 2119,
                    33554639, 2120, 33554639, 2121, 33554639, 2122, 33554639, 2123,
                    33554639, 2124, 33554639, 2125, 33554639, 2126, 33554639, 2127,
                    33554639, 2128, 33554639, 2129, 33554639, 2130, 33554639, 2131,
                    33554639, 2132, 33554639, 2133, 33554639, 2134, 33554639, 2135,
                    33554639, 2136, 33554639, 2137, 33554639, 2138, 33554639, 2139,
                    33554639, 2140, 33554639, 2141, 33554639, 2142, 33554639, 2144,
                    16777422, 2145, 16777422, 2146, 16777422, 2147, 16777422, 2148,
                    16777422, 2149, 16777422, 2150, 16777422, 2151, 16777422, 2152,
                    16777422, 2153, 16777422, 2154, 16777422, 2155, 16777422, 2156,
                    16777422, 2157, 16777422, 2158, 16777422, 2159, 16777422, 2160,
                    16777422, 2161, 16777422, 2162, 16777422, 2163, 16777422, 2164,
                    16777422, 2165, 16777422, 2166, 16777422, 2167, 16777422, 2168,
                    16777422, 2169, 16777422, 2170, 16777422, 2171, 16777422, 2172,
                    16777422, 2173, 16777422, 2174, 16777422, 2175, 16777422, 2176,
                    16777422, 2177, 16777422, 2178, 16777422, 2179, 16777422, 2180,
                    16777422, 2181, 16777422, 2182, 16777422, 2183, 16777422, 2184,
                    16777422, 2185, 16777422, 2186, 16777422, 2187, 16777422,
                ];
                let mut shift_term_fold_cursor = 0usize;
                static SHIFT_NONTERM_FOLDS: &[u32] = &[
                    1, 16777286, 6, 33554503, 22, 16777340, 25, 33554557, 30, 16777295,
                    37, 33620048, 46, 16777340, 54, 16777340, 57, 16777340, 285,
                    16777433, 288, 16777433, 294, 16777433, 297, 33554650, 298, 16777427,
                    302, 16777433, 306, 33554650, 308, 33554644, 309, 16777433, 313,
                    16777422, 316, 33554639, 317, 16777422,
                ];
                let mut shift_nonterm_fold_cursor = 0usize;
                let num_rules = 265usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 235usize;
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
                        let fold = if shift_term_fold_cursor < SHIFT_TERM_FOLDS.len()
                            && SHIFT_TERM_FOLDS[shift_term_fold_cursor] as usize == idx
                        {
                            let packed = SHIFT_TERM_FOLDS[shift_term_fold_cursor + 1];
                            shift_term_fold_cursor += 2;
                            ::rusty_lr::parser::table::FoldAction::from_packed(packed)
                        } else {
                            ::rusty_lr::parser::table::FoldAction::None
                        };
                        shift_goto_map_term
                            .push((
                                term_class,
                                ::rusty_lr::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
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
                        let fold = if shift_nonterm_fold_cursor
                            < SHIFT_NONTERM_FOLDS.len()
                            && SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor] as usize
                                == idx
                        {
                            let packed = SHIFT_NONTERM_FOLDS[shift_nonterm_fold_cursor
                                + 1];
                            shift_nonterm_fold_cursor += 2;
                            ::rusty_lr::parser::table::FoldAction::from_packed(packed)
                        } else {
                            ::rusty_lr::parser::table::FoldAction::None
                        };
                        shift_goto_map_nonterm
                            .push((
                                nonterm,
                                ::rusty_lr::parser::table::IntermediateShift::with_fold(
                                    state,
                                    push,
                                    fold,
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                debug_assert_eq!(shift_nonterm_fold_cursor, SHIFT_NONTERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[64, 65, 3];
                static CHAIN_STEPS: &[u16] = &[42, 32769, 43];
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
        