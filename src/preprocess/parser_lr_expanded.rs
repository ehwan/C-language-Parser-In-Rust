
// ================================User Codes Begin================================
#![allow(non_camel_case_types, dead_code)]
use std::rc::Rc;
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
) -> Line {
    for (parameter_index, parameter_name) in parameters.iter().enumerate() {
        for token in replacement.iter_mut() {
            if let Token::Identifier(identifier) = token {
                if identifier == parameter_name {
                    *token = Token::PreprocessorPlaceholder(parameter_index);
                }
            }
        }
    }
    Rc::new(DefineFunction {
        name,
        param_count: parameters.len(),
        replacement,
    })
}
fn reject_floating_constant() -> Expr {
    panic!("Float constant is not supported in preprocessing stage");
}
fn unary_expr(op: UnaryOperator, src: Expr) -> Expr {
    Rc::new(UnaryExpression { op, src })
}
fn binary_expr(op: BinaryOperator, lhs: Expr, rhs: Expr) -> Expr {
    Rc::new(BinaryExpression { op, lhs, rhs })
}

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 43
# of states: 215

0: PreprocessingFile -> LogicalLine*
1: LogicalLine -> whitespace* (DirectiveLine | RawLine)
2: DirectiveLine -> pp_define whitespace+ ident (lparen, MacroParams, rparen)? ReplacementList
3: DirectiveLine -> pp_undef whitespace+ ident whitespace* newline
4: DirectiveLine -> pp_ifdef whitespace+ ident whitespace* newline
5: DirectiveLine -> pp_ifndef whitespace+ ident whitespace* newline
6: DirectiveLine -> pp_if whitespace [^newline]* newline
7: DirectiveLine -> pp_elif whitespace [^newline]* newline
8: DirectiveLine -> pp_else whitespace* newline
9: DirectiveLine -> pp_endif whitespace* newline
10: MacroParams -> whitespace* $sep((Identifier, whitespace*), (comma, whitespace*), *)
11: RawLine -> newline
12: RawLine -> [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] [^newline]* newline
13: ReplacementList -> whitespace [^newline]* newline
14: ReplacementList -> newline
15: primary_expression -> constant_character
16: primary_expression -> constant_integer
17: primary_expression -> constant_long
18: primary_expression -> constant_unsigned_integer
19: primary_expression -> constant_unsigned_long
20: primary_expression -> [constant_float, constant_double]
21: primary_expression -> ident lparen ident rparen
22: primary_expression -> lparen PreprocessingExpression rparen
23: unary_expression -> primary_expression
24: unary_expression -> plus unary_expression
25: unary_expression -> minus unary_expression
26: unary_expression -> tilde unary_expression
27: unary_expression -> exclamation unary_expression
28: binary_expression -> unary_expression
29: binary_expression -> binary_expression star binary_expression
30: binary_expression -> binary_expression slash binary_expression
31: binary_expression -> binary_expression percent binary_expression
32: binary_expression -> binary_expression plus binary_expression
33: binary_expression -> binary_expression minus binary_expression
34: binary_expression -> binary_expression left_op binary_expression
35: binary_expression -> binary_expression right_op binary_expression
36: binary_expression -> binary_expression less binary_expression
37: binary_expression -> binary_expression greater binary_expression
38: binary_expression -> binary_expression le binary_expression
39: binary_expression -> binary_expression ge binary_expression
40: binary_expression -> binary_expression eq binary_expression
41: binary_expression -> binary_expression ne binary_expression
42: binary_expression -> binary_expression ampersand binary_expression
43: binary_expression -> binary_expression caret binary_expression
44: binary_expression -> binary_expression pipe binary_expression
45: binary_expression -> binary_expression and_op binary_expression
46: binary_expression -> binary_expression or_op binary_expression
47: PreprocessingExpression -> binary_expression
48: PreprocessingExpression -> binary_expression question PreprocessingExpression colon PreprocessingExpression
49: MacroInvocationTail -> lparen $sep(MacroArgument, comma, +) rparen [^]*
50: MacroArgument ->
51: MacroArgument -> MacroArgument [^comma, lparen, rparen]
52: MacroArgument -> MacroArgument lparen $sep(MacroArgument, comma, +) rparen
53: LogicalLine+ -> LogicalLine
54: LogicalLine+ -> LogicalLine+ LogicalLine
55: LogicalLine* -> LogicalLine+
56: LogicalLine* ->
57: whitespace+ -> whitespace
58: whitespace+ -> whitespace+ whitespace
59: whitespace* -> whitespace+
60: whitespace* ->
61: (DirectiveLine | RawLine) -> DirectiveLine
62: (DirectiveLine | RawLine) -> RawLine
63: (lparen, MacroParams, rparen) -> lparen MacroParams rparen
64: (lparen, MacroParams, rparen)? -> (lparen, MacroParams, rparen)
65: (lparen, MacroParams, rparen)? ->
66: [^newline] -> ident
67: [^newline] -> constant_character
68: [^newline] -> constant_integer
69: [^newline] -> constant_long
70: [^newline] -> constant_unsigned_integer
71: [^newline] -> constant_unsigned_long
72: [^newline] -> [constant_float, constant_double]
73: [^newline] -> pp_define
74: [^newline] -> pp_ifdef
75: [^newline] -> pp_ifndef
76: [^newline] -> pp_endif
77: [^newline] -> pp_elif
78: [^newline] -> pp_undef
79: [^newline] -> pp_else
80: [^newline] -> pp_if
81: [^newline] -> right_op
82: [^newline] -> left_op
83: [^newline] -> and_op
84: [^newline] -> or_op
85: [^newline] -> le
86: [^newline] -> ge
87: [^newline] -> eq
88: [^newline] -> ne
89: [^newline] -> comma
90: [^newline] -> colon
91: [^newline] -> lparen
92: [^newline] -> rparen
93: [^newline] -> ampersand
94: [^newline] -> exclamation
95: [^newline] -> tilde
96: [^newline] -> minus
97: [^newline] -> plus
98: [^newline] -> star
99: [^newline] -> slash
100: [^newline] -> percent
101: [^newline] -> less
102: [^newline] -> greater
103: [^newline] -> caret
104: [^newline] -> pipe
105: [^newline] -> question
106: [^newline] -> whitespace
107: [^newline] -> <Others>
108: [^newline]+ -> [^newline]
109: [^newline]+ -> [^newline]+ [^newline]
110: [^newline]* -> [^newline]+
111: [^newline]* ->
112: (Identifier, whitespace*) -> ident whitespace*
113: (comma, whitespace*) -> comma whitespace*
114: $sep((Identifier, whitespace*), (comma, whitespace*), +) -> (Identifier, whitespace*)
115: $sep((Identifier, whitespace*), (comma, whitespace*), +) -> $sep((Identifier, whitespace*), (comma, whitespace*), +) (comma, whitespace*) (Identifier, whitespace*)
116: $sep((Identifier, whitespace*), (comma, whitespace*), *) -> $sep((Identifier, whitespace*), (comma, whitespace*), +)
117: $sep((Identifier, whitespace*), (comma, whitespace*), *) ->
118: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ident
119: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_character
120: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_integer
121: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_long
122: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_unsigned_integer
123: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> constant_unsigned_long
124: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> [constant_float, constant_double]
125: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> right_op
126: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> left_op
127: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> and_op
128: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> or_op
129: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> le
130: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ge
131: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> eq
132: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ne
133: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> comma
134: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> colon
135: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> lparen
136: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> rparen
137: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> ampersand
138: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> exclamation
139: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> tilde
140: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> minus
141: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> plus
142: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> star
143: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> slash
144: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> percent
145: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> less
146: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> greater
147: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> caret
148: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> pipe
149: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> question
150: [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] -> <Others>
151: $sep(MacroArgument, comma, +) -> MacroArgument
152: $sep(MacroArgument, comma, +) -> $sep(MacroArgument, comma, +) comma MacroArgument
153: $sep(MacroArgument, comma, +) -> $sep(MacroArgument, comma, +)
154: [^] -> ident
155: [^] -> constant_character
156: [^] -> constant_integer
157: [^] -> constant_long
158: [^] -> constant_unsigned_integer
159: [^] -> constant_unsigned_long
160: [^] -> [constant_float, constant_double]
161: [^] -> pp_define
162: [^] -> pp_ifdef
163: [^] -> pp_ifndef
164: [^] -> pp_endif
165: [^] -> pp_elif
166: [^] -> pp_undef
167: [^] -> pp_else
168: [^] -> pp_if
169: [^] -> newline
170: [^] -> right_op
171: [^] -> left_op
172: [^] -> and_op
173: [^] -> or_op
174: [^] -> le
175: [^] -> ge
176: [^] -> eq
177: [^] -> ne
178: [^] -> comma
179: [^] -> colon
180: [^] -> lparen
181: [^] -> rparen
182: [^] -> ampersand
183: [^] -> exclamation
184: [^] -> tilde
185: [^] -> minus
186: [^] -> plus
187: [^] -> star
188: [^] -> slash
189: [^] -> percent
190: [^] -> less
191: [^] -> greater
192: [^] -> caret
193: [^] -> pipe
194: [^] -> question
195: [^] -> whitespace
196: [^] -> <Others>
197: [^]+ -> [^]
198: [^]+ -> [^]+ [^]
199: [^]* -> [^]+
200: [^]* ->
201: [^comma, lparen, rparen] -> ident
202: [^comma, lparen, rparen] -> constant_character
203: [^comma, lparen, rparen] -> constant_integer
204: [^comma, lparen, rparen] -> constant_long
205: [^comma, lparen, rparen] -> constant_unsigned_integer
206: [^comma, lparen, rparen] -> constant_unsigned_long
207: [^comma, lparen, rparen] -> [constant_float, constant_double]
208: [^comma, lparen, rparen] -> pp_define
209: [^comma, lparen, rparen] -> pp_ifdef
210: [^comma, lparen, rparen] -> pp_ifndef
211: [^comma, lparen, rparen] -> pp_endif
212: [^comma, lparen, rparen] -> pp_elif
213: [^comma, lparen, rparen] -> pp_undef
214: [^comma, lparen, rparen] -> pp_else
215: [^comma, lparen, rparen] -> pp_if
216: [^comma, lparen, rparen] -> newline
217: [^comma, lparen, rparen] -> right_op
218: [^comma, lparen, rparen] -> left_op
219: [^comma, lparen, rparen] -> and_op
220: [^comma, lparen, rparen] -> or_op
221: [^comma, lparen, rparen] -> le
222: [^comma, lparen, rparen] -> ge
223: [^comma, lparen, rparen] -> eq
224: [^comma, lparen, rparen] -> ne
225: [^comma, lparen, rparen] -> colon
226: [^comma, lparen, rparen] -> ampersand
227: [^comma, lparen, rparen] -> exclamation
228: [^comma, lparen, rparen] -> tilde
229: [^comma, lparen, rparen] -> minus
230: [^comma, lparen, rparen] -> plus
231: [^comma, lparen, rparen] -> star
232: [^comma, lparen, rparen] -> slash
233: [^comma, lparen, rparen] -> percent
234: [^comma, lparen, rparen] -> less
235: [^comma, lparen, rparen] -> greater
236: [^comma, lparen, rparen] -> caret
237: [^comma, lparen, rparen] -> pipe
238: [^comma, lparen, rparen] -> question
239: [^comma, lparen, rparen] -> whitespace
240: [^comma, lparen, rparen] -> <Others>
241: Augmented -> VirtualStart(0) PreprocessingFile eof
242: Augmented -> VirtualStart(1) PreprocessingExpression eof
243: Augmented -> VirtualStart(2) MacroInvocationTail eof

*/
// =============================Generated Codes Begin==============================
///Alias of [`PreprocessingFileDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingFileContext = PreprocessingFileDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingFileDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    PreprocessingFileExtracter,
    u8,
    1usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
///Alias of [`PreprocessingExpressionDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingExpressionContext = PreprocessingExpressionDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type PreprocessingExpressionDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    PreprocessingExpressionExtracter,
    u8,
    1usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
///Alias of [`MacroInvocationTailDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type MacroInvocationTailContext = MacroInvocationTailDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type MacroInvocationTailDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
    MacroInvocationTailExtracter,
    u8,
    1usize,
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
    u8,
    u8,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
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
    ident,
    __rustylr_other_terminals,
    constant_character,
    constant_integer,
    constant_long,
    constant_unsigned_integer,
    constant_unsigned_long,
    TermClass7,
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
            value < 48usize, "Terminal class index {} is out of bounds (max {})", value,
            48usize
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
            TerminalClasses::__rustylr_other_terminals => "__rustylr_other_terminals",
            TerminalClasses::constant_character => "constant_character",
            TerminalClasses::constant_integer => "constant_integer",
            TerminalClasses::constant_long => "constant_long",
            TerminalClasses::constant_unsigned_integer => "constant_unsigned_integer",
            TerminalClasses::constant_unsigned_long => "constant_unsigned_long",
            TerminalClasses::TermClass7 => "[constant_float, constant_double]",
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
            Token::ConstantFloat(_) | Token::ConstantDouble(_) => {
                TerminalClasses::TermClass7
            }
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
            _ => TerminalClasses::__rustylr_other_terminals,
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
    MacroParams,
    RawLine,
    ReplacementList,
    primary_expression,
    unary_expression,
    binary_expression,
    PreprocessingExpression,
    MacroInvocationTail,
    MacroArgument,
    _LogicalLinePlusInner13,
    _LogicalLineStar14,
    _whitespacePlus15,
    _whitespaceStar16,
    _Group17,
    _Group18,
    __Group18Question19,
    _TermSet20,
    __TermSet20PlusInner21,
    __TermSet20Star22,
    _Group23,
    _Group24,
    __Group23SepPlusInner25,
    __Group23SepStar26,
    _TermSet27,
    _MacroArgumentSepPlusInner29,
    _MacroArgumentSepPlus30,
    _TermSet31,
    __TermSet31PlusInner32,
    __TermSet31Star33,
    _TermSet34,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 34usize, "Non-terminal index {} is out of bounds (max {})", value,
            34usize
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
            NonTerminals::MacroParams => "MacroParams",
            NonTerminals::RawLine => "RawLine",
            NonTerminals::ReplacementList => "ReplacementList",
            NonTerminals::primary_expression => "primary_expression",
            NonTerminals::unary_expression => "unary_expression",
            NonTerminals::binary_expression => "binary_expression",
            NonTerminals::PreprocessingExpression => "PreprocessingExpression",
            NonTerminals::MacroInvocationTail => "MacroInvocationTail",
            NonTerminals::MacroArgument => "MacroArgument",
            NonTerminals::_LogicalLinePlusInner13 => "LogicalLine+",
            NonTerminals::_LogicalLineStar14 => "LogicalLine*",
            NonTerminals::_whitespacePlus15 => "whitespace+",
            NonTerminals::_whitespaceStar16 => "whitespace*",
            NonTerminals::_Group17 => "(DirectiveLine | RawLine)",
            NonTerminals::_Group18 => "(lparen, MacroParams, rparen)",
            NonTerminals::__Group18Question19 => "(lparen, MacroParams, rparen)?",
            NonTerminals::_TermSet20 => "[^newline]",
            NonTerminals::__TermSet20PlusInner21 => "[^newline]+",
            NonTerminals::__TermSet20Star22 => "[^newline]*",
            NonTerminals::_Group23 => "(Identifier, whitespace*)",
            NonTerminals::_Group24 => "(comma, whitespace*)",
            NonTerminals::__Group23SepPlusInner25 => {
                "$sep((Identifier, whitespace*), (comma, whitespace*), +)"
            }
            NonTerminals::__Group23SepStar26 => {
                "$sep((Identifier, whitespace*), (comma, whitespace*), *)"
            }
            NonTerminals::_TermSet27 => {
                "[^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif]"
            }
            NonTerminals::_MacroArgumentSepPlusInner29 => "$sep(MacroArgument, comma, +)",
            NonTerminals::_MacroArgumentSepPlus30 => "$sep(MacroArgument, comma, +)",
            NonTerminals::_TermSet31 => "[^]",
            NonTerminals::__TermSet31PlusInner32 => "[^]+",
            NonTerminals::__TermSet31Star33 => "[^]*",
            NonTerminals::_TermSet34 => "[^comma, lparen, rparen]",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::PreprocessingFile => None,
            NonTerminals::LogicalLine => None,
            NonTerminals::DirectiveLine => None,
            NonTerminals::MacroParams => None,
            NonTerminals::RawLine => None,
            NonTerminals::ReplacementList => None,
            NonTerminals::primary_expression => None,
            NonTerminals::unary_expression => None,
            NonTerminals::binary_expression => None,
            NonTerminals::PreprocessingExpression => None,
            NonTerminals::MacroInvocationTail => None,
            NonTerminals::MacroArgument => None,
            NonTerminals::_LogicalLinePlusInner13 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_LogicalLineStar14 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_whitespacePlus15 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_whitespaceStar16 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group17 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::_Group18 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group18Question19 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_TermSet20 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet20PlusInner21 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet20Star22 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group23 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::_Group24 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group23SepPlusInner25 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__Group23SepStar26 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet27 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::_MacroArgumentSepPlusInner29 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MacroArgumentSepPlus30 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_TermSet31 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::TerminalSet)
            }
            NonTerminals::__TermSet31PlusInner32 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::__TermSet31Star33 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_TermSet34 => {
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
    __RustyLRData9,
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
    Empty,
}
pub type Data = __RustyLRData<
    Token,
    Vec<Line>,
    Line,
    Vec<String>,
    Vec<Token>,
    Expr,
    (Vec<Vec<Token>>, Vec<Token>),
    Option<Vec<String>>,
    String,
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
            Self::__variant9(..) => f.write_str(stringify!(__variant9)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct PreprocessingFileExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data>
for PreprocessingFileExtracter {
    type StartType = Vec<Line>;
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
    type StartType = Expr;
    const BRANCH_INDEX: u32 = 1u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant5(val) => Some(val),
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
            Data::__variant6(val) => Some(val),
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
    ) -> Vec<Line> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> Line {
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
    ) -> Vec<String> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant4<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<Token> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant5<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> Expr {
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
    ) -> (Vec<Vec<Token>>, Vec<Token>) {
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
    ) -> Option<Vec<String>> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant7(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant8<const KEEP: bool>(stack: &mut ::std::vec::Vec<Self>) -> String {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant8(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant9<const KEEP: bool>(
        stack: &mut ::std::vec::Vec<Self>,
    ) -> Vec<Vec<Token>> {
        let slot = if KEEP {
            ::std::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant9(value) = slot else { unreachable!() };
        value
    }
    ///PreprocessingFile -> LogicalLine*
    #[inline]
    fn reduce_PreprocessingFile_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut lines = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = { lines.into_iter().filter(|line| !line.is_empty()).collect() };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///LogicalLine -> whitespace* (DirectiveLine | RawLine)
    #[inline]
    fn reduce_LogicalLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut __rustylr_token1 = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __rustylr_token1;
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///DirectiveLine -> pp_define whitespace+ ident (lparen, MacroParams, rparen)? ReplacementList
    #[inline]
    fn reduce_DirectiveLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant7(_)))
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
        let mut replacement = Self::__take__variant4::<false>(__data_stack);
        let mut params = Self::__take__variant7::<false>(__data_stack);
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = {
            match params {
                Some(params) => build_function_like_macro(name, params, replacement),
                None => Rc::new(Define { name, replacement }),
            }
        };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_undef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_DirectiveLine_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = { Rc::new(Undef { name }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_ifdef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_DirectiveLine_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = { Rc::new(IfDef { name }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_ifndef whitespace+ ident whitespace* newline
    #[inline]
    fn reduce_DirectiveLine_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        let __rustylr_data_2 = Self::custom_reduce_action_0(
            __rustylr_data_2,
            data,
            __rustylr_location0,
        )?;
        let mut name = __rustylr_data_2;
        debug_assert!(__push_data);
        let __res = { Rc::new(IfNDef { name }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_if whitespace [^newline]* newline
    #[inline]
    fn reduce_DirectiveLine_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant4(_)))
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression_tokens = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = { Rc::new(If { expression_tokens }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_elif whitespace [^newline]* newline
    #[inline]
    fn reduce_DirectiveLine_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant4(_)))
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut expression_tokens = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
        debug_assert!(__push_data);
        let __res = { Rc::new(ElIf { expression_tokens }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_else whitespace* newline
    #[inline]
    fn reduce_DirectiveLine_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        debug_assert!(__push_data);
        let __res = { Rc::new(Else {}) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///DirectiveLine -> pp_endif whitespace* newline
    #[inline]
    fn reduce_DirectiveLine_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        debug_assert!(__push_data);
        let __res = { Rc::new(EndIf {}) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///MacroParams -> whitespace* $sep((Identifier, whitespace*), (comma, whitespace*), *)
    #[inline]
    fn reduce_MacroParams_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __rustylr_token1 = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __rustylr_token1;
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///RawLine -> newline
    #[inline]
    fn reduce_RawLine_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { Rc::new(RawTokens { tokens: Vec::new() }) };
        __data_stack.push(Self::__variant2(__res));
        Ok(())
    }
    ///RawLine -> [^newline, whitespace, pp_define, pp_undef, pp_ifdef, pp_ifndef, pp_if, pp_elif, pp_else, pp_endif] [^newline]* newline
    #[inline]
    fn reduce_RawLine_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut rest = Self::__take__variant4::<false>(__data_stack);
        let mut first = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let mut tokens = Vec::with_capacity(rest.len() + 1);
            tokens.push(first);
            tokens.extend(rest);
            Rc::new(RawTokens {
                tokens: discard_layout_tokens(tokens),
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///ReplacementList -> whitespace [^newline]* newline
    #[inline]
    fn reduce_ReplacementList_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut replacement_tokens = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { discard_layout_tokens(replacement_tokens) };
        __data_stack.push(Self::__variant4(__res));
        Ok(())
    }
    ///ReplacementList -> newline
    #[inline]
    fn reduce_ReplacementList_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { Vec::new() };
        __data_stack.push(Self::__variant4(__res));
        Ok(())
    }
    ///primary_expression -> constant_character
    #[inline]
    fn reduce_primary_expression_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut constant_character = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantCharacter(constant_character) = constant_character else {
                unreachable!()
            };
            Rc::new(Constant {
                value: constant_character as i64,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> constant_integer
    #[inline]
    fn reduce_primary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut constant_integer = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantInteger(constant_integer) = constant_integer else {
                unreachable!()
            };
            Rc::new(Constant {
                value: constant_integer as i64,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> constant_long
    #[inline]
    fn reduce_primary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut constant_long = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantLong(constant_long) = constant_long else {
                unreachable!()
            };
            Rc::new(Constant { value: constant_long })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> constant_unsigned_integer
    #[inline]
    fn reduce_primary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut constant_unsigned_integer = Self::__take__terminals::<
            true,
        >(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantUnsignedInteger(constant_unsigned_integer) = constant_unsigned_integer
            else { unreachable!() };
            Rc::new(Constant {
                value: constant_unsigned_integer as i64,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> constant_unsigned_long
    #[inline]
    fn reduce_primary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut constant_unsigned_long = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let Token::ConstantUnsignedLong(constant_unsigned_long) = constant_unsigned_long
            else { unreachable!() };
            Rc::new(Constant {
                value: constant_unsigned_long as i64,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> [constant_float, constant_double]
    #[inline]
    fn reduce_primary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { reject_floating_constant() };
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///primary_expression -> ident lparen ident rparen
    #[inline]
    fn reduce_primary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_2 = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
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
        debug_assert!(__push_data);
        let __res = {
            if operator_name != "defined" {
                panic!(
                    "Only defined(NAME) is supported as an identifier expression in preprocessing"
                );
            }
            Rc::new(Defined { name: macro_name })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///primary_expression -> lparen PreprocessingExpression rparen
    #[inline]
    fn reduce_primary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut PreprocessingExpression = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = PreprocessingExpression;
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///unary_expression -> plus unary_expression
    #[inline]
    fn reduce_unary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOperator::Plus, src) };
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///unary_expression -> minus unary_expression
    #[inline]
    fn reduce_unary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOperator::Minus, src) };
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///unary_expression -> tilde unary_expression
    #[inline]
    fn reduce_unary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOperator::BitwiseNot, src) };
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///unary_expression -> exclamation unary_expression
    #[inline]
    fn reduce_unary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut src = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = { unary_expr(UnaryOperator::LogicalNot, src) };
        __data_stack.push(Self::__variant5(__res));
        Ok(())
    }
    ///binary_expression -> binary_expression star binary_expression
    #[inline]
    fn reduce_binary_expression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Mul, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression slash binary_expression
    #[inline]
    fn reduce_binary_expression_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Div, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression percent binary_expression
    #[inline]
    fn reduce_binary_expression_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Mod, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression plus binary_expression
    #[inline]
    fn reduce_binary_expression_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Add, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression minus binary_expression
    #[inline]
    fn reduce_binary_expression_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Sub, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression left_op binary_expression
    #[inline]
    fn reduce_binary_expression_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::ShiftLeft, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression right_op binary_expression
    #[inline]
    fn reduce_binary_expression_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::ShiftRight, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression less binary_expression
    #[inline]
    fn reduce_binary_expression_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::LessThan, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression greater binary_expression
    #[inline]
    fn reduce_binary_expression_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::GreaterThan, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression le binary_expression
    #[inline]
    fn reduce_binary_expression_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(
                BinaryOperator::LessThanOrEqual,
                __rustylr_data_0,
                __rustylr_data_2,
            )
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression ge binary_expression
    #[inline]
    fn reduce_binary_expression_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(
                BinaryOperator::GreaterThanOrEqual,
                __rustylr_data_0,
                __rustylr_data_2,
            )
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression eq binary_expression
    #[inline]
    fn reduce_binary_expression_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::Equal, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression ne binary_expression
    #[inline]
    fn reduce_binary_expression_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::NotEqual, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression ampersand binary_expression
    #[inline]
    fn reduce_binary_expression_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::BitwiseAnd, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression caret binary_expression
    #[inline]
    fn reduce_binary_expression_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::BitwiseXor, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression pipe binary_expression
    #[inline]
    fn reduce_binary_expression_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::BitwiseOr, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression and_op binary_expression
    #[inline]
    fn reduce_binary_expression_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::LogicalAnd, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///binary_expression -> binary_expression or_op binary_expression
    #[inline]
    fn reduce_binary_expression_18(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __rustylr_data_2 = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            binary_expr(BinaryOperator::LogicalOr, __rustylr_data_0, __rustylr_data_2)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///PreprocessingExpression -> binary_expression question PreprocessingExpression colon PreprocessingExpression
    #[inline]
    fn reduce_PreprocessingExpression_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut else_expr = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut then_expr = Self::__take__variant5::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut cond = Self::__take__variant5::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            Rc::new(ConditionalExpression {
                cond,
                then_expr,
                else_expr,
            })
        };
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///MacroInvocationTail -> lparen $sep(MacroArgument, comma, +) rparen [^]*
    #[inline]
    fn reduce_MacroInvocationTail_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut tail = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut args = Self::__take__variant9::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = {
            if args.len() == 1 && args[0].is_empty() {
                args.clear();
            }
            (args, tail)
        };
        __data_stack.push(Self::__variant6(__res));
        Ok(())
    }
    ///MacroArgument ->
    #[inline]
    fn reduce_MacroArgument_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = { Vec::new() };
        __data_stack.push(Self::__variant4(__res));
        Ok(())
    }
    ///MacroArgument -> MacroArgument [^comma, lparen, rparen]
    #[inline]
    fn reduce_MacroArgument_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut token = Self::__take__terminals::<false>(__data_stack);
        let mut MacroArgument = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            MacroArgument.push(token);
            MacroArgument
        };
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///MacroArgument -> MacroArgument lparen $sep(MacroArgument, comma, +) rparen
    #[inline]
    fn reduce_MacroArgument_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant9(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut rparen = Self::__take__terminals::<false>(__data_stack);
        let mut nested = Self::__take__variant9::<false>(__data_stack);
        let mut lparen = Self::__take__terminals::<false>(__data_stack);
        let mut MacroArgument = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            MacroArgument.push(lparen);
            for (index, mut arg) in nested.into_iter().enumerate() {
                if index != 0 {
                    MacroArgument.push(Token::Comma);
                }
                MacroArgument.append(&mut arg);
            }
            MacroArgument.push(rparen);
            MacroArgument
        };
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///LogicalLine+ -> LogicalLine
    #[inline]
    fn reduce__LogicalLinePlusInner13_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut A = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///LogicalLine+ -> LogicalLine+ LogicalLine
    #[inline]
    fn reduce__LogicalLinePlusInner13_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__variant2::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///LogicalLine* ->
    #[inline]
    fn reduce__LogicalLineStar14_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant1(__res));
        Ok(())
    }
    ///(lparen, MacroParams, rparen) -> lparen MacroParams rparen
    #[inline]
    fn reduce__Group18_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __token1 = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = __token1;
        __data_stack.push(Self::__variant3(__res));
        Ok(())
    }
    ///(lparen, MacroParams, rparen)? -> (lparen, MacroParams, rparen)
    #[inline]
    fn reduce___Group18Question19_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut A = Self::__take__variant3::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant7(__res);
        Ok(())
    }
    ///(lparen, MacroParams, rparen)? ->
    #[inline]
    fn reduce___Group18Question19_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push(Self::__variant7(__res));
        Ok(())
    }
    ///[^newline]+ -> [^newline]
    #[inline]
    fn reduce___TermSet20PlusInner21_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///[^newline]+ -> [^newline]+ [^newline]
    #[inline]
    fn reduce___TermSet20PlusInner21_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant4(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///[^newline]* ->
    #[inline]
    fn reduce___TermSet20Star22_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant4(__res));
        Ok(())
    }
    ///(Identifier, whitespace*) -> ident whitespace*
    #[inline]
    fn reduce__Group23_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        __data_stack.truncate(__data_stack.len() - 1);
        let mut __rustylr_data_0 = Self::__take__terminals::<true>(__data_stack);
        let __rustylr_data_0 = Self::custom_reduce_action_0(
            __rustylr_data_0,
            data,
            __rustylr_location0,
        )?;
        let mut __token0 = __rustylr_data_0;
        debug_assert!(__push_data);
        let __res = __token0;
        *__data_stack.last_mut().unwrap() = Self::__variant8(__res);
        Ok(())
    }
    ///$sep((Identifier, whitespace*), (comma, whitespace*), +) -> (Identifier, whitespace*)
    #[inline]
    fn reduce___Group23SepPlusInner25_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut __token0 = Self::__take__variant8::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///$sep((Identifier, whitespace*), (comma, whitespace*), +) -> $sep((Identifier, whitespace*), (comma, whitespace*), +) (comma, whitespace*) (Identifier, whitespace*)
    #[inline]
    fn reduce___Group23SepPlusInner25_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant8::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant3(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep((Identifier, whitespace*), (comma, whitespace*), *) ->
    #[inline]
    fn reduce___Group23SepStar26_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant3(__res));
        Ok(())
    }
    ///$sep(MacroArgument, comma, +) -> MacroArgument
    #[inline]
    fn reduce__MacroArgumentSepPlusInner29_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.pop();
        }
        let mut __token0 = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = __token0;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant9(__res);
        Ok(())
    }
    ///$sep(MacroArgument, comma, +) -> $sep(MacroArgument, comma, +) comma MacroArgument
    #[inline]
    fn reduce__MacroArgumentSepPlusInner29_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
                Data::__terminals(_) | & Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant9(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant9(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///[^]+ -> [^]
    #[inline]
    fn reduce___TermSet31PlusInner32_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __first = A;
            let mut __items = ::std::vec::Vec::new();
            __items.push(__first);
            __items
        };
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///[^]+ -> [^]+ [^]
    #[inline]
    fn reduce___TermSet31PlusInner32_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = Self::__take__terminals::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant4(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///[^]* ->
    #[inline]
    fn reduce___TermSet31Star33_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<Token>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        debug_assert!(__push_data);
        let __res = vec![];
        __data_stack.push(Self::__variant4(__res));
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
                Self::reduce_PreprocessingFile_0(
                    data_stack,
                    location_stack,
                    push_data,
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
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_DirectiveLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_DirectiveLine_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_DirectiveLine_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_DirectiveLine_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_DirectiveLine_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_DirectiveLine_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_DirectiveLine_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_DirectiveLine_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_MacroParams_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_RawLine_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_RawLine_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_ReplacementList_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_ReplacementList_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_primary_expression_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_primary_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_primary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_primary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_primary_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_primary_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_primary_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_primary_expression_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_unary_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_unary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_unary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_unary_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce_binary_expression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            30usize => {
                Self::reduce_binary_expression_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            31usize => {
                Self::reduce_binary_expression_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_binary_expression_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce_binary_expression_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_binary_expression_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_binary_expression_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_binary_expression_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_binary_expression_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce_binary_expression_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_binary_expression_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_binary_expression_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_binary_expression_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_binary_expression_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_binary_expression_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce_binary_expression_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce_binary_expression_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_binary_expression_18(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_PreprocessingExpression_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_MacroInvocationTail_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_MacroArgument_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_MacroArgument_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_MacroArgument_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce__LogicalLinePlusInner13_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce__LogicalLinePlusInner13_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce__LogicalLineStar14_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce__Group18_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce___Group18Question19_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce___Group18Question19_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce___TermSet20PlusInner21_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce___TermSet20PlusInner21_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce___TermSet20Star22_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__Group23_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce___Group23SepPlusInner25_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce___Group23SepPlusInner25_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce___Group23SepStar26_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            151usize => {
                Self::reduce__MacroArgumentSepPlusInner29_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            152usize => {
                Self::reduce__MacroArgumentSepPlusInner29_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            197usize => {
                Self::reduce___TermSet31PlusInner32_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            198usize => {
                Self::reduce___TermSet31PlusInner32_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            200usize => {
                Self::reduce___TermSet31Star33_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize | 55usize | 110usize | 116usize | 153usize | 199usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
                Ok(())
            }
            60usize => {
                data_stack.push(Self::Empty);
                Ok(())
            }
            59usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.pop();
                }
                *data_stack.last_mut().unwrap() = Self::Empty;
                Ok(())
            }
            113usize => {
                if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
                    location_stack.truncate(location_stack.len() - 2usize);
                }
                let new_len = data_stack.len() - 2usize;
                data_stack.truncate(new_len + 1);
                *data_stack.last_mut().unwrap() = Self::Empty;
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
            53usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777269u32),
            54usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554486u32),
            108usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777324u32),
            109usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554541u32),
            114usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777330u32),
            197usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777413u32),
            198usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554630u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
    #[inline]
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            53usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant1(__res);
            }
            108usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant4(__res);
            }
            114usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__variant8(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant3(__res);
            }
            197usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::std::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __first = __elem;
                    let mut __items = ::std::vec::Vec::new();
                    __items.push(__first);
                    __items
                };
                *slot = Self::__variant4(__res);
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
        match rule_index {
            54usize => {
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
            109usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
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
            198usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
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
            0, 1, 2, 2, 2, 2, 2, 2, 2, 2, 3, 4, 4, 5, 5, 6, 6, 6, 6, 6, 6, 6, 6, 7, 7, 7,
            7, 7, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 8, 9, 9, 10, 11,
            11, 11, 12, 12, 13, 13, 14, 14, 15, 15, 16, 16, 17, 18, 18, 19, 19, 19, 19,
            19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19,
            19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19, 19,
            20, 20, 21, 21, 22, 23, 24, 24, 25, 25, 26, 26, 26, 26, 26, 26, 26, 26, 26,
            26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26, 26,
            26, 26, 26, 26, 26, 27, 27, 28, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29,
            29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29,
            29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 29, 30, 30, 31, 31, 32, 32,
            32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32,
            32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32, 32,
            33, 33, 33,
        ],
        rule_lengths: &[
            1, 2, 5, 5, 5, 5, 4, 4, 3, 3, 2, 1, 3, 3, 1, 1, 1, 1, 1, 1, 1, 4, 3, 1, 2, 2,
            2, 2, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 1, 5, 4, 0, 2,
            4, 1, 2, 1, 0, 1, 2, 1, 0, 1, 1, 3, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 2, 1, 0, 2, 2, 1, 3, 1, 0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 3, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 1, 0, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1, 1,
            1, 1, 1, 1, 1, 1, 1, 3, 3, 3,
        ],
        shift_term_data: &[
            2147516461, 2149777454, 2154004527, 229396, 2147581996, 229396, 229396,
            2149646336, 2149646337, 2149646338, 2149646339, 2149646340, 2149646341,
            2149646342, 2149646343, 2149646344, 2149646345, 2149646346, 2149646347,
            294924, 1146893, 1310734, 1474575, 1572880, 1703953, 1867794, 1966099,
            2097173, 2149646358, 2149646359, 2149646360, 2149646361, 2149646362,
            2149646363, 2149646364, 2149646365, 2149646366, 2149646367, 2149646368,
            2149646369, 2149646370, 2149646371, 2149646372, 2149646373, 2149646374,
            2149646375, 2149646376, 2149646377, 2149646378, 327700, 2147844096, 327700,
            393257, 229396, 458794, 2148007936, 229396, 655400, 229396, 2148007936,
            884756, 1081365, 2148401152, 2148401153, 2148401154, 2148401155, 2148401156,
            2148401157, 2148401158, 2148401159, 2148401160, 2148401161, 2148401162,
            2148401163, 2148401164, 2148401165, 2148401166, 2148401167, 2148401168,
            2148401169, 2148401170, 2148401171, 2148401172, 2148401174, 2148401175,
            2148401176, 2148401177, 2148401178, 2148401179, 2148401180, 2148401181,
            2148401182, 2148401183, 2148401184, 2148401185, 2148401186, 2148401187,
            2148401188, 2148401189, 2148401190, 2148401191, 2148401192, 2148401193,
            2148401194, 2148466688, 2148466689, 2148466690, 2148466691, 2148466692,
            2148466693, 2148466694, 2148466695, 2148466696, 2148466697, 2148466698,
            2148466699, 2148466700, 2148466701, 2148466702, 2148466703, 2148466704,
            2148466705, 2148466706, 2148466707, 2148466708, 2148466710, 2148466711,
            2148466712, 2148466713, 2148466714, 2148466715, 2148466716, 2148466717,
            2148466718, 2148466719, 2148466720, 2148466721, 2148466722, 2148466723,
            2148466724, 2148466725, 2148466726, 2148466727, 2148466728, 2148466729,
            2148466730, 1048597, 1179668, 2148696064, 1179668, 229396, 1277973, 1343508,
            2148859904, 1343508, 229396, 1441813, 229396, 1540117, 1605652, 2148401152,
            2148401153, 2148401154, 2148401155, 2148401156, 2148401157, 2148401158,
            2148401159, 2148401160, 2148401161, 2148401162, 2148401163, 2148401164,
            2148401165, 2148401166, 2148401167, 2148401168, 2148401169, 2148401170,
            2148401171, 2148401172, 2148401174, 2148401175, 2148401176, 2148401177,
            2148401178, 2148401179, 2148401180, 2148401181, 2148401182, 2148401183,
            2148401184, 2148401185, 2148401186, 2148401187, 2148401188, 2148401189,
            2148401190, 2148401191, 2148401192, 2148401193, 2148401194, 1671189, 1736724,
            2149253120, 1736724, 229396, 1835029, 229396, 1933333, 1998868, 2148401152,
            2148401153, 2148401154, 2148401155, 2148401156, 2148401157, 2148401158,
            2148401159, 2148401160, 2148401161, 2148401162, 2148401163, 2148401164,
            2148401165, 2148401166, 2148401167, 2148401168, 2148401169, 2148401170,
            2148401171, 2148401172, 2148401174, 2148401175, 2148401176, 2148401177,
            2148401178, 2148401179, 2148401180, 2148401181, 2148401182, 2148401183,
            2148401184, 2148401185, 2148401186, 2148401187, 2148401188, 2148401189,
            2148401190, 2148401191, 2148401192, 2148401193, 2148401194, 2064405,
            2148401152, 2148401153, 2148401154, 2148401155, 2148401156, 2148401157,
            2148401158, 2148401159, 2148401160, 2148401161, 2148401162, 2148401163,
            2148401164, 2148401165, 2148401166, 2148401167, 2148401168, 2148401169,
            2148401170, 2148401171, 2148401172, 2148401174, 2148401175, 2148401176,
            2148401177, 2148401178, 2148401179, 2148401180, 2148401181, 2148401182,
            2148401183, 2148401184, 2148401185, 2148401186, 2148401187, 2148401188,
            2148401189, 2148401190, 2148401191, 2148401192, 2148401193, 2148401194,
            2228245, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 2149810176,
            2149875714, 2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681,
            2621450, 2654241, 2687010, 2719785, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 2149810176,
            2149875714, 2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681,
            2621450, 2654241, 2687010, 2719785, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 2785291, 4423702, 4620311, 4685848, 5341209, 4751386,
            4816923, 4882460, 4947997, 5013534, 5079071, 5144608, 4489249, 4554786,
            3309603, 3375140, 3440677, 5210150, 5275687, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 2850858, 3047435, 3178518, 3571735, 3637272,
            4292633, 3702810, 3768347, 3833884, 3899421, 3964958, 4030495, 4096032,
            3244065, 3506210, 3309603, 3375140, 3440677, 4161574, 4227111, 2149810176,
            2149875714, 2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681,
            2621450, 2654241, 2687010, 2719785, 3112968, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 2149810176, 2149875714, 2149908483, 2149941252,
            2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785,
            3244065, 3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 2149810176, 2149875714, 2149908483, 2149941252,
            2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3244065, 3506210, 3309603, 3375140, 3440677,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3178518, 3571735,
            3702810, 3768347, 3833884, 3899421, 3964958, 4030495, 4096032, 3244065,
            3506210, 3309603, 3375140, 3440677, 4161574, 4227111, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3178518, 3571735, 3244065, 3506210, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3178518,
            3571735, 3244065, 3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3178518, 3571735, 3244065, 3506210, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3178518,
            3571735, 3244065, 3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3178518, 3571735, 3702810, 3768347, 3833884,
            3899421, 3244065, 3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3178518, 3571735, 3702810, 3768347, 3833884,
            3899421, 3244065, 3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3178518, 3571735, 3702810, 3768347, 3833884,
            3899421, 3964958, 4030495, 3244065, 3506210, 3309603, 3375140, 3440677,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3178518, 3571735,
            3702810, 3768347, 3833884, 3899421, 3964958, 4030495, 4096032, 3244065,
            3506210, 3309603, 3375140, 3440677, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 3178518, 3571735, 3702810, 3768347, 3833884, 3899421,
            3964958, 4030495, 4096032, 3244065, 3506210, 3309603, 3375140, 3440677,
            4161574, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3178518,
            3571735, 3637272, 3702810, 3768347, 3833884, 3899421, 3964958, 4030495,
            4096032, 3244065, 3506210, 3309603, 3375140, 3440677, 4161574, 4227111,
            4390920, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 2149810176,
            2149875714, 2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681,
            2621450, 2654241, 2687010, 2719785, 4489249, 4554786, 3309603, 3375140,
            3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4489249,
            4554786, 3309603, 3375140, 3440677, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 4423702, 4620311, 4751386, 4816923, 4882460, 4947997,
            5013534, 5079071, 5144608, 4489249, 4554786, 3309603, 3375140, 3440677,
            5210150, 5275687, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702,
            4620311, 4489249, 4554786, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 4423702, 4620311, 4489249, 4554786, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702,
            4620311, 4489249, 4554786, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 4423702, 4620311, 4489249, 4554786, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702,
            4620311, 4751386, 4816923, 4882460, 4947997, 4489249, 4554786, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702,
            4620311, 4751386, 4816923, 4882460, 4947997, 4489249, 4554786, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702,
            4620311, 4751386, 4816923, 4882460, 4947997, 5013534, 5079071, 4489249,
            4554786, 3309603, 3375140, 3440677, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 4423702, 4620311, 4751386, 4816923, 4882460, 4947997,
            5013534, 5079071, 5144608, 4489249, 4554786, 3309603, 3375140, 3440677,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 4423702, 4620311,
            4751386, 4816923, 4882460, 4947997, 5013534, 5079071, 5144608, 4489249,
            4554786, 3309603, 3375140, 3440677, 5210150, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 4423702, 4620311, 4685848, 4751386, 4816923,
            4882460, 4947997, 5013534, 5079071, 5144608, 4489249, 4554786, 3309603,
            3375140, 3440677, 5210150, 5275687, 5439499, 5537814, 5734423, 5799960,
            6455321, 5865498, 5931035, 5996572, 6062109, 6127646, 6193183, 6258720,
            5603361, 5668898, 3309603, 3375140, 3440677, 6324262, 6389799, 2149810176,
            2149875714, 2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681,
            2621450, 2654241, 2687010, 2719785, 5505032, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 2149810176, 2149875714, 2149908483, 2149941252,
            2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785,
            5603361, 5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5603361, 5668898, 3309603, 3375140, 3440677,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 5537814, 5734423,
            5865498, 5931035, 5996572, 6062109, 6127646, 6193183, 6258720, 5603361,
            5668898, 3309603, 3375140, 3440677, 6324262, 6389799, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5537814, 5734423, 5603361, 5668898, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 5537814,
            5734423, 5603361, 5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5537814, 5734423, 5603361, 5668898, 3309603,
            3375140, 3440677, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 5537814,
            5734423, 5603361, 5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5537814, 5734423, 5865498, 5931035, 5996572,
            6062109, 5603361, 5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5537814, 5734423, 5865498, 5931035, 5996572,
            6062109, 5603361, 5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714,
            2149908483, 2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450,
            2654241, 2687010, 2719785, 5537814, 5734423, 5865498, 5931035, 5996572,
            6062109, 6127646, 6193183, 5603361, 5668898, 3309603, 3375140, 3440677,
            2149810176, 2149875714, 2149908483, 2149941252, 2149974021, 2150006790,
            2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 5537814, 5734423,
            5865498, 5931035, 5996572, 6062109, 6127646, 6193183, 6258720, 5603361,
            5668898, 3309603, 3375140, 3440677, 2149810176, 2149875714, 2149908483,
            2149941252, 2149974021, 2150006790, 2555911, 2588681, 2621450, 2654241,
            2687010, 2719785, 5537814, 5734423, 5865498, 5931035, 5996572, 6062109,
            6127646, 6193183, 6258720, 5603361, 5668898, 3309603, 3375140, 3440677,
            6324262, 2149810176, 2149875714, 2149908483, 2149941252, 2149974021,
            2150006790, 2555911, 2588681, 2621450, 2654241, 2687010, 2719785, 5537814,
            5734423, 5799960, 5865498, 5931035, 5996572, 6062109, 6127646, 6193183,
            6258720, 5603361, 5668898, 3309603, 3375140, 3440677, 6324262, 6389799,
            6553641, 2154233856, 2154233857, 2154233858, 2154233859, 2154233860,
            2154233861, 2154233862, 2154233863, 2154233864, 2154233865, 2154233866,
            2154233867, 2154233868, 2154233869, 2154233870, 2154233871, 2154233872,
            2154233873, 2154233874, 2154233875, 2154233876, 2154233877, 2154233878,
            2154233879, 2154233880, 2154233881, 2154233882, 2154233883, 2154233884,
            2154233885, 2154233886, 2154233887, 2154233888, 2154233889, 2154233890,
            2154233891, 2154233892, 2154233893, 2154233894, 2154233895, 2154102825,
            6684712, 2154233856, 2154233857, 2154233858, 2154233859, 2154233860,
            2154233861, 2154233862, 2154233863, 2154233864, 2154233865, 2154233866,
            2154233867, 2154233868, 2154233869, 2154233870, 2154233871, 2154233872,
            2154233873, 2154233874, 2154233875, 2154233876, 2154233877, 2154233878,
            2154233879, 2154233880, 2154233881, 2154233882, 2154233883, 2154233884,
            2154233885, 2154233886, 2154233887, 2154233888, 2154233889, 2154233890,
            2154233891, 2154233892, 2154233893, 2154233894, 2154233895, 2154102825,
            2154299434, 6881322, 2154397696, 2154397697, 2154397698, 2154397699,
            2154397700, 2154397701, 2154397702, 2154397703, 2154397704, 2154397705,
            2154397706, 2154397707, 2154397708, 2154397709, 2154397710, 2154397711,
            2154397712, 2154397713, 2154397714, 2154397715, 2154397716, 2154397717,
            2154397718, 2154397719, 2154397720, 2154397721, 2154397722, 2154397723,
            2154397724, 2154397725, 2154397726, 2154397727, 2154397728, 2154397729,
            2154397730, 2154397731, 2154397732, 2154397733, 2154397734, 2154397735,
            2154397736, 2154397737, 2154397738, 2154463232, 2154463233, 2154463234,
            2154463235, 2154463236, 2154463237, 2154463238, 2154463239, 2154463240,
            2154463241, 2154463242, 2154463243, 2154463244, 2154463245, 2154463246,
            2154463247, 2154463248, 2154463249, 2154463250, 2154463251, 2154463252,
            2154463253, 2154463254, 2154463255, 2154463256, 2154463257, 2154463258,
            2154463259, 2154463260, 2154463261, 2154463262, 2154463263, 2154463264,
            2154463265, 2154463266, 2154463267, 2154463268, 2154463269, 2154463270,
            2154463271, 2154463272, 2154463273, 2154463274,
        ],
        shift_term_offsets: &[
            0, 3, 4, 5, 5, 5, 6, 6, 7, 49, 50, 52, 53, 54, 55, 55, 56, 57, 57, 57, 58,
            59, 59, 60, 60, 60, 60, 62, 104, 104, 146, 146, 147, 147, 147, 147, 148, 150,
            151, 152, 152, 153, 155, 156, 157, 157, 158, 159, 159, 160, 202, 203, 203,
            204, 206, 207, 208, 208, 209, 210, 210, 211, 253, 254, 254, 254, 254, 296,
            297, 297, 297, 309, 309, 309, 309, 309, 309, 309, 309, 309, 321, 333, 345,
            357, 369, 388, 400, 401, 401, 401, 401, 401, 401, 420, 432, 433, 445, 445,
            457, 462, 474, 477, 489, 489, 501, 501, 513, 513, 525, 528, 540, 545, 557,
            573, 585, 592, 604, 611, 623, 630, 642, 649, 661, 672, 684, 695, 707, 720,
            732, 746, 758, 773, 785, 802, 803, 815, 827, 832, 844, 847, 859, 862, 874,
            879, 891, 907, 919, 926, 938, 945, 957, 964, 976, 983, 995, 1006, 1018, 1029,
            1041, 1054, 1066, 1080, 1092, 1107, 1119, 1136, 1155, 1167, 1168, 1180, 1192,
            1197, 1209, 1212, 1224, 1227, 1239, 1244, 1256, 1272, 1284, 1291, 1303, 1310,
            1322, 1329, 1341, 1348, 1360, 1371, 1383, 1394, 1406, 1419, 1431, 1445, 1457,
            1472, 1484, 1501, 1502, 1502, 1543, 1543, 1544, 1544, 1585, 1585, 1586, 1586,
            1587, 1630, 1630, 1673, 1673, 1673,
        ],
        shift_term_folds: &[
            3, 67108921, 5, 67108921, 6, 50331706, 49, 67108921, 51, 50331706, 53,
            67108921, 56, 67108921, 58, 67108921, 147, 67108921, 149, 50331706, 150,
            67108921, 152, 67108921, 154, 50331706, 155, 67108921, 157, 67108921, 203,
            67108921, 205, 50331706, 206, 67108921, 208, 67108921,
        ],
        shift_nonterm_data: &[
            2147549184, 2147614721, 2147647500, 2149744653, 2147713038, 2147745807,
            2147680257, 2147713038, 2147745807, 2149613570, 2149613572, 2149613584,
            2149646362, 2147811342, 2148302865, 2148335634, 2147909635, 2147713038,
            2147975183, 2148073494, 2148106264, 2148270105, 2147713038, 2148040719,
            2148204567, 2147713038, 2148171791, 2148237334, 2148597765, 2148401171,
            2148433940, 2148499477, 2148466707, 2148663310, 2147713038, 2148728847,
            2148827150, 2147713038, 2148892687, 2147713038, 2148990991, 2148401171,
            2148433940, 2149122069, 2149220366, 2147713038, 2149285903, 2147713038,
            2149384207, 2148401171, 2148433940, 2149515285, 2148401171, 2148433940,
            2149679125, 2152890374, 2152890375, 2152890376, 2147549193, 2150465542,
            2150465543, 2150432774, 2150432775, 2150400006, 2150400007, 2150367238,
            2150367239, 2150236166, 2150236167, 2150236168, 2150301705, 2150498310,
            2150498311, 2150498312, 2151841801, 2150498310, 2150498311, 2150498312,
            2150563849, 2150498310, 2150498311, 2150498312, 2150629385, 2150694918,
            2150694919, 2150694920, 2150760454, 2150760455, 2150760456, 2150825990,
            2150825991, 2150825992, 2150891526, 2150891527, 2150891528, 2150957062,
            2150957063, 2150957064, 2151022598, 2151022599, 2151022600, 2151088134,
            2151088135, 2151088136, 2151153670, 2151153671, 2151153672, 2151219206,
            2151219207, 2151219208, 2151284742, 2151284743, 2151284744, 2151350278,
            2151350279, 2151350280, 2151415814, 2151415815, 2151415816, 2151481350,
            2151481351, 2151481352, 2151546886, 2151546887, 2151546888, 2151612422,
            2151612423, 2151612424, 2151677958, 2151677959, 2151677960, 2151743494,
            2151743495, 2151743496, 2151809030, 2151809031, 2151809032, 2150236166,
            2150236167, 2150236168, 2150629385, 2151940102, 2151940103, 2151940104,
            2152005638, 2152005639, 2152005640, 2152071174, 2152071175, 2152071176,
            2152136710, 2152136711, 2152136712, 2152202246, 2152202247, 2152202248,
            2152267782, 2152267783, 2152267784, 2152333318, 2152333319, 2152333320,
            2152398854, 2152398855, 2152398856, 2152464390, 2152464391, 2152464392,
            2152529926, 2152529927, 2152529928, 2152595462, 2152595463, 2152595464,
            2152660998, 2152660999, 2152661000, 2152726534, 2152726535, 2152726536,
            2152792070, 2152792071, 2152792072, 2152857606, 2152857607, 2152857608,
            2150498310, 2150498311, 2150498312, 2152955913, 2152890374, 2152890375,
            2152890376, 2150629385, 2153054214, 2153054215, 2153054216, 2153119750,
            2153119751, 2153119752, 2153185286, 2153185287, 2153185288, 2153250822,
            2153250823, 2153250824, 2153316358, 2153316359, 2153316360, 2153381894,
            2153381895, 2153381896, 2153447430, 2153447431, 2153447432, 2153512966,
            2153512967, 2153512968, 2153578502, 2153578503, 2153578504, 2153644038,
            2153644039, 2153644040, 2153709574, 2153709575, 2153709576, 2153775110,
            2153775111, 2153775112, 2153840646, 2153840647, 2153840648, 2153906182,
            2153906183, 2153906184, 2153971718, 2153971719, 2153971720, 2147549194,
            2154070027, 2154135579, 2154332188, 2154233888, 2154070027, 2154135579,
            2154266652, 2154201099, 2154233888, 2154397725, 2154430494, 2154496031,
            2154463261,
        ],
        shift_nonterm_offsets: &[
            0, 0, 6, 6, 6, 6, 9, 9, 9, 13, 14, 14, 16, 19, 19, 19, 22, 24, 24, 24, 25,
            27, 27, 28, 28, 28, 28, 29, 32, 32, 33, 33, 33, 33, 33, 33, 34, 34, 36, 36,
            36, 37, 37, 39, 39, 39, 41, 41, 41, 41, 44, 44, 44, 45, 45, 47, 47, 47, 49,
            49, 49, 49, 52, 52, 52, 52, 52, 55, 55, 55, 55, 59, 59, 59, 59, 59, 59, 59,
            59, 59, 61, 63, 65, 67, 71, 71, 75, 75, 75, 75, 75, 75, 75, 75, 79, 79, 83,
            83, 86, 86, 89, 89, 92, 92, 95, 95, 98, 98, 101, 101, 104, 104, 107, 107,
            110, 110, 113, 113, 116, 116, 119, 119, 122, 122, 125, 125, 128, 128, 131,
            131, 134, 134, 137, 137, 137, 141, 144, 144, 147, 147, 150, 150, 153, 153,
            156, 156, 159, 159, 162, 162, 165, 165, 168, 168, 171, 171, 174, 174, 177,
            177, 180, 180, 183, 183, 186, 186, 186, 190, 190, 194, 197, 197, 200, 200,
            203, 203, 206, 206, 209, 209, 212, 212, 215, 215, 218, 218, 221, 221, 224,
            224, 227, 227, 230, 230, 233, 233, 236, 236, 239, 239, 240, 243, 244, 247,
            247, 248, 249, 249, 249, 249, 249, 252, 252, 253, 253, 253,
        ],
        reduce_data: &[
            0, 1, 60, 1, 1, 60, 2, 1, 60, 3, 1, 60, 4, 1, 60, 5, 1, 60, 6, 1, 60, 7, 1,
            60, 8, 1, 60, 9, 1, 60, 10, 1, 60, 11, 1, 60, 12, 1, 60, 13, 1, 60, 14, 1,
            60, 15, 1, 60, 16, 1, 60, 17, 1, 60, 18, 1, 60, 19, 1, 60, 21, 1, 60, 22, 1,
            60, 23, 1, 60, 24, 1, 60, 25, 1, 60, 26, 1, 60, 27, 1, 60, 28, 1, 60, 29, 1,
            60, 30, 1, 60, 31, 1, 60, 32, 1, 60, 33, 1, 60, 34, 1, 60, 35, 1, 60, 36, 1,
            60, 37, 1, 60, 38, 1, 60, 39, 1, 60, 40, 1, 60, 41, 1, 60, 42, 1, 60, 44, 1,
            56, 0, 1, 53, 1, 1, 53, 2, 1, 53, 3, 1, 53, 4, 1, 53, 5, 1, 53, 6, 1, 53, 7,
            1, 53, 8, 1, 53, 9, 1, 53, 10, 1, 53, 11, 1, 53, 12, 1, 53, 13, 1, 53, 14, 1,
            53, 15, 1, 53, 16, 1, 53, 17, 1, 53, 18, 1, 53, 19, 1, 53, 20, 1, 53, 21, 1,
            53, 22, 1, 53, 23, 1, 53, 24, 1, 53, 25, 1, 53, 26, 1, 53, 27, 1, 53, 28, 1,
            53, 29, 1, 53, 30, 1, 53, 31, 1, 53, 32, 1, 53, 33, 1, 53, 34, 1, 53, 35, 1,
            53, 36, 1, 53, 37, 1, 53, 38, 1, 53, 39, 1, 53, 40, 1, 53, 41, 1, 53, 42, 1,
            53, 44, 1, 53, 0, 1, 60, 1, 1, 60, 2, 1, 60, 3, 1, 60, 4, 1, 60, 5, 1, 60, 6,
            1, 60, 7, 1, 60, 8, 1, 60, 9, 1, 60, 10, 1, 60, 11, 1, 60, 12, 1, 60, 13, 1,
            60, 14, 1, 60, 15, 1, 60, 16, 1, 60, 17, 1, 60, 18, 1, 60, 19, 1, 60, 21, 1,
            60, 22, 1, 60, 23, 1, 60, 24, 1, 60, 25, 1, 60, 26, 1, 60, 27, 1, 60, 28, 1,
            60, 29, 1, 60, 30, 1, 60, 31, 1, 60, 32, 1, 60, 33, 1, 60, 34, 1, 60, 35, 1,
            60, 36, 1, 60, 37, 1, 60, 38, 1, 60, 39, 1, 60, 40, 1, 60, 41, 1, 60, 42, 1,
            60, 44, 1, 55, 0, 1, 54, 1, 1, 54, 2, 1, 54, 3, 1, 54, 4, 1, 54, 5, 1, 54, 6,
            1, 54, 7, 1, 54, 8, 1, 54, 9, 1, 54, 10, 1, 54, 11, 1, 54, 12, 1, 54, 13, 1,
            54, 14, 1, 54, 15, 1, 54, 16, 1, 54, 17, 1, 54, 18, 1, 54, 19, 1, 54, 20, 1,
            54, 21, 1, 54, 22, 1, 54, 23, 1, 54, 24, 1, 54, 25, 1, 54, 26, 1, 54, 27, 1,
            54, 28, 1, 54, 29, 1, 54, 30, 1, 54, 31, 1, 54, 32, 1, 54, 33, 1, 54, 34, 1,
            54, 35, 1, 54, 36, 1, 54, 37, 1, 54, 38, 1, 54, 39, 1, 54, 40, 1, 54, 41, 1,
            54, 42, 1, 54, 44, 1, 54, 0, 1, 59, 1, 1, 59, 2, 1, 59, 3, 1, 59, 4, 1, 59,
            5, 1, 59, 6, 1, 59, 7, 1, 59, 8, 1, 59, 9, 1, 59, 10, 1, 59, 11, 1, 59, 12,
            1, 59, 13, 1, 59, 14, 1, 59, 15, 1, 59, 16, 1, 59, 17, 1, 59, 18, 1, 59, 19,
            1, 59, 21, 1, 59, 22, 1, 59, 23, 1, 59, 24, 1, 59, 25, 1, 59, 26, 1, 59, 27,
            1, 59, 28, 1, 59, 29, 1, 59, 30, 1, 59, 31, 1, 59, 32, 1, 59, 33, 1, 59, 34,
            1, 59, 35, 1, 59, 36, 1, 59, 37, 1, 59, 38, 1, 59, 39, 1, 59, 40, 1, 59, 41,
            1, 59, 42, 1, 59, 20, 1, 65, 21, 1, 65, 0, 1, 60, 42, 1, 60, 20, 1, 63, 21,
            1, 63, 42, 1, 117, 40, 1, 60, 42, 1, 60, 40, 1, 112, 42, 1, 112, 40, 1, 114,
            42, 1, 114, 42, 1, 116, 0, 1, 60, 0, 1, 113, 40, 1, 115, 42, 1, 115, 42, 1,
            10, 20, 1, 64, 21, 1, 64, 21, 1, 111, 0, 1, 108, 1, 1, 108, 2, 1, 108, 3, 1,
            108, 4, 1, 108, 5, 1, 108, 6, 1, 108, 7, 1, 108, 8, 1, 108, 9, 1, 108, 10, 1,
            108, 11, 1, 108, 12, 1, 108, 13, 1, 108, 14, 1, 108, 15, 1, 108, 16, 1, 108,
            17, 1, 108, 18, 1, 108, 19, 1, 108, 20, 1, 108, 21, 1, 108, 22, 1, 108, 23,
            1, 108, 24, 1, 108, 25, 1, 108, 26, 1, 108, 27, 1, 108, 28, 1, 108, 29, 1,
            108, 30, 1, 108, 31, 1, 108, 32, 1, 108, 33, 1, 108, 34, 1, 108, 35, 1, 108,
            36, 1, 108, 37, 1, 108, 38, 1, 108, 39, 1, 108, 40, 1, 108, 41, 1, 108, 42,
            1, 108, 21, 1, 110, 0, 1, 109, 1, 1, 109, 2, 1, 109, 3, 1, 109, 4, 1, 109, 5,
            1, 109, 6, 1, 109, 7, 1, 109, 8, 1, 109, 9, 1, 109, 10, 1, 109, 11, 1, 109,
            12, 1, 109, 13, 1, 109, 14, 1, 109, 15, 1, 109, 16, 1, 109, 17, 1, 109, 18,
            1, 109, 19, 1, 109, 20, 1, 109, 21, 1, 109, 22, 1, 109, 23, 1, 109, 24, 1,
            109, 25, 1, 109, 26, 1, 109, 27, 1, 109, 28, 1, 109, 29, 1, 109, 30, 1, 109,
            31, 1, 109, 32, 1, 109, 33, 1, 109, 34, 1, 109, 35, 1, 109, 36, 1, 109, 37,
            1, 109, 38, 1, 109, 39, 1, 109, 40, 1, 109, 41, 1, 109, 42, 1, 109, 0, 1, 13,
            1, 1, 13, 2, 1, 13, 3, 1, 13, 4, 1, 13, 5, 1, 13, 6, 1, 13, 7, 1, 13, 8, 1,
            13, 9, 1, 13, 10, 1, 13, 11, 1, 13, 12, 1, 13, 13, 1, 13, 14, 1, 13, 15, 1,
            13, 16, 1, 13, 17, 1, 13, 18, 1, 13, 19, 1, 13, 20, 1, 13, 21, 1, 13, 22, 1,
            13, 23, 1, 13, 24, 1, 13, 25, 1, 13, 26, 1, 13, 27, 1, 13, 28, 1, 13, 29, 1,
            13, 30, 1, 13, 31, 1, 13, 32, 1, 13, 33, 1, 13, 34, 1, 13, 35, 1, 13, 36, 1,
            13, 37, 1, 13, 38, 1, 13, 39, 1, 13, 40, 1, 13, 41, 1, 13, 42, 1, 13, 44, 1,
            13, 0, 1, 14, 1, 1, 14, 2, 1, 14, 3, 1, 14, 4, 1, 14, 5, 1, 14, 6, 1, 14, 7,
            1, 14, 8, 1, 14, 9, 1, 14, 10, 1, 14, 11, 1, 14, 12, 1, 14, 13, 1, 14, 14, 1,
            14, 15, 1, 14, 16, 1, 14, 17, 1, 14, 18, 1, 14, 19, 1, 14, 20, 1, 14, 21, 1,
            14, 22, 1, 14, 23, 1, 14, 24, 1, 14, 25, 1, 14, 26, 1, 14, 27, 1, 14, 28, 1,
            14, 29, 1, 14, 30, 1, 14, 31, 1, 14, 32, 1, 14, 33, 1, 14, 34, 1, 14, 35, 1,
            14, 36, 1, 14, 37, 1, 14, 38, 1, 14, 39, 1, 14, 40, 1, 14, 41, 1, 14, 42, 1,
            14, 44, 1, 14, 0, 1, 2, 1, 1, 2, 2, 1, 2, 3, 1, 2, 4, 1, 2, 5, 1, 2, 6, 1, 2,
            7, 1, 2, 8, 1, 2, 9, 1, 2, 10, 1, 2, 11, 1, 2, 12, 1, 2, 13, 1, 2, 14, 1, 2,
            15, 1, 2, 16, 1, 2, 17, 1, 2, 18, 1, 2, 19, 1, 2, 20, 1, 2, 21, 1, 2, 22, 1,
            2, 23, 1, 2, 24, 1, 2, 25, 1, 2, 26, 1, 2, 27, 1, 2, 28, 1, 2, 29, 1, 2, 30,
            1, 2, 31, 1, 2, 32, 1, 2, 33, 1, 2, 34, 1, 2, 35, 1, 2, 36, 1, 2, 37, 1, 2,
            38, 1, 2, 39, 1, 2, 40, 1, 2, 41, 1, 2, 42, 1, 2, 44, 1, 2, 21, 1, 60, 0, 1,
            4, 1, 1, 4, 2, 1, 4, 3, 1, 4, 4, 1, 4, 5, 1, 4, 6, 1, 4, 7, 1, 4, 8, 1, 4, 9,
            1, 4, 10, 1, 4, 11, 1, 4, 12, 1, 4, 13, 1, 4, 14, 1, 4, 15, 1, 4, 16, 1, 4,
            17, 1, 4, 18, 1, 4, 19, 1, 4, 20, 1, 4, 21, 1, 4, 22, 1, 4, 23, 1, 4, 24, 1,
            4, 25, 1, 4, 26, 1, 4, 27, 1, 4, 28, 1, 4, 29, 1, 4, 30, 1, 4, 31, 1, 4, 32,
            1, 4, 33, 1, 4, 34, 1, 4, 35, 1, 4, 36, 1, 4, 37, 1, 4, 38, 1, 4, 39, 1, 4,
            40, 1, 4, 41, 1, 4, 42, 1, 4, 44, 1, 4, 21, 1, 60, 0, 1, 5, 1, 1, 5, 2, 1, 5,
            3, 1, 5, 4, 1, 5, 5, 1, 5, 6, 1, 5, 7, 1, 5, 8, 1, 5, 9, 1, 5, 10, 1, 5, 11,
            1, 5, 12, 1, 5, 13, 1, 5, 14, 1, 5, 15, 1, 5, 16, 1, 5, 17, 1, 5, 18, 1, 5,
            19, 1, 5, 20, 1, 5, 21, 1, 5, 22, 1, 5, 23, 1, 5, 24, 1, 5, 25, 1, 5, 26, 1,
            5, 27, 1, 5, 28, 1, 5, 29, 1, 5, 30, 1, 5, 31, 1, 5, 32, 1, 5, 33, 1, 5, 34,
            1, 5, 35, 1, 5, 36, 1, 5, 37, 1, 5, 38, 1, 5, 39, 1, 5, 40, 1, 5, 41, 1, 5,
            42, 1, 5, 44, 1, 5, 21, 1, 60, 0, 1, 9, 1, 1, 9, 2, 1, 9, 3, 1, 9, 4, 1, 9,
            5, 1, 9, 6, 1, 9, 7, 1, 9, 8, 1, 9, 9, 1, 9, 10, 1, 9, 11, 1, 9, 12, 1, 9,
            13, 1, 9, 14, 1, 9, 15, 1, 9, 16, 1, 9, 17, 1, 9, 18, 1, 9, 19, 1, 9, 20, 1,
            9, 21, 1, 9, 22, 1, 9, 23, 1, 9, 24, 1, 9, 25, 1, 9, 26, 1, 9, 27, 1, 9, 28,
            1, 9, 29, 1, 9, 30, 1, 9, 31, 1, 9, 32, 1, 9, 33, 1, 9, 34, 1, 9, 35, 1, 9,
            36, 1, 9, 37, 1, 9, 38, 1, 9, 39, 1, 9, 40, 1, 9, 41, 1, 9, 42, 1, 9, 44, 1,
            9, 21, 1, 111, 0, 1, 7, 1, 1, 7, 2, 1, 7, 3, 1, 7, 4, 1, 7, 5, 1, 7, 6, 1, 7,
            7, 1, 7, 8, 1, 7, 9, 1, 7, 10, 1, 7, 11, 1, 7, 12, 1, 7, 13, 1, 7, 14, 1, 7,
            15, 1, 7, 16, 1, 7, 17, 1, 7, 18, 1, 7, 19, 1, 7, 20, 1, 7, 21, 1, 7, 22, 1,
            7, 23, 1, 7, 24, 1, 7, 25, 1, 7, 26, 1, 7, 27, 1, 7, 28, 1, 7, 29, 1, 7, 30,
            1, 7, 31, 1, 7, 32, 1, 7, 33, 1, 7, 34, 1, 7, 35, 1, 7, 36, 1, 7, 37, 1, 7,
            38, 1, 7, 39, 1, 7, 40, 1, 7, 41, 1, 7, 42, 1, 7, 44, 1, 7, 21, 1, 60, 0, 1,
            3, 1, 1, 3, 2, 1, 3, 3, 1, 3, 4, 1, 3, 5, 1, 3, 6, 1, 3, 7, 1, 3, 8, 1, 3, 9,
            1, 3, 10, 1, 3, 11, 1, 3, 12, 1, 3, 13, 1, 3, 14, 1, 3, 15, 1, 3, 16, 1, 3,
            17, 1, 3, 18, 1, 3, 19, 1, 3, 20, 1, 3, 21, 1, 3, 22, 1, 3, 23, 1, 3, 24, 1,
            3, 25, 1, 3, 26, 1, 3, 27, 1, 3, 28, 1, 3, 29, 1, 3, 30, 1, 3, 31, 1, 3, 32,
            1, 3, 33, 1, 3, 34, 1, 3, 35, 1, 3, 36, 1, 3, 37, 1, 3, 38, 1, 3, 39, 1, 3,
            40, 1, 3, 41, 1, 3, 42, 1, 3, 44, 1, 3, 21, 1, 60, 0, 1, 8, 1, 1, 8, 2, 1, 8,
            3, 1, 8, 4, 1, 8, 5, 1, 8, 6, 1, 8, 7, 1, 8, 8, 1, 8, 9, 1, 8, 10, 1, 8, 11,
            1, 8, 12, 1, 8, 13, 1, 8, 14, 1, 8, 15, 1, 8, 16, 1, 8, 17, 1, 8, 18, 1, 8,
            19, 1, 8, 20, 1, 8, 21, 1, 8, 22, 1, 8, 23, 1, 8, 24, 1, 8, 25, 1, 8, 26, 1,
            8, 27, 1, 8, 28, 1, 8, 29, 1, 8, 30, 1, 8, 31, 1, 8, 32, 1, 8, 33, 1, 8, 34,
            1, 8, 35, 1, 8, 36, 1, 8, 37, 1, 8, 38, 1, 8, 39, 1, 8, 40, 1, 8, 41, 1, 8,
            42, 1, 8, 44, 1, 8, 21, 1, 111, 0, 1, 6, 1, 1, 6, 2, 1, 6, 3, 1, 6, 4, 1, 6,
            5, 1, 6, 6, 1, 6, 7, 1, 6, 8, 1, 6, 9, 1, 6, 10, 1, 6, 11, 1, 6, 12, 1, 6,
            13, 1, 6, 14, 1, 6, 15, 1, 6, 16, 1, 6, 17, 1, 6, 18, 1, 6, 19, 1, 6, 20, 1,
            6, 21, 1, 6, 22, 1, 6, 23, 1, 6, 24, 1, 6, 25, 1, 6, 26, 1, 6, 27, 1, 6, 28,
            1, 6, 29, 1, 6, 30, 1, 6, 31, 1, 6, 32, 1, 6, 33, 1, 6, 34, 1, 6, 35, 1, 6,
            36, 1, 6, 37, 1, 6, 38, 1, 6, 39, 1, 6, 40, 1, 6, 41, 1, 6, 42, 1, 6, 44, 1,
            6, 0, 1, 11, 1, 1, 11, 2, 1, 11, 3, 1, 11, 4, 1, 11, 5, 1, 11, 6, 1, 11, 7,
            1, 11, 8, 1, 11, 9, 1, 11, 10, 1, 11, 11, 1, 11, 12, 1, 11, 13, 1, 11, 14, 1,
            11, 15, 1, 11, 16, 1, 11, 17, 1, 11, 18, 1, 11, 19, 1, 11, 20, 1, 11, 21, 1,
            11, 22, 1, 11, 23, 1, 11, 24, 1, 11, 25, 1, 11, 26, 1, 11, 27, 1, 11, 28, 1,
            11, 29, 1, 11, 30, 1, 11, 31, 1, 11, 32, 1, 11, 33, 1, 11, 34, 1, 11, 35, 1,
            11, 36, 1, 11, 37, 1, 11, 38, 1, 11, 39, 1, 11, 40, 1, 11, 41, 1, 11, 42, 1,
            11, 44, 1, 11, 0, 1, 1, 1, 1, 1, 2, 1, 1, 3, 1, 1, 4, 1, 1, 5, 1, 1, 6, 1, 1,
            7, 1, 1, 8, 1, 1, 9, 1, 1, 10, 1, 1, 11, 1, 1, 12, 1, 1, 13, 1, 1, 14, 1, 1,
            15, 1, 1, 16, 1, 1, 17, 1, 1, 18, 1, 1, 19, 1, 1, 20, 1, 1, 21, 1, 1, 22, 1,
            1, 23, 1, 1, 24, 1, 1, 25, 1, 1, 26, 1, 1, 27, 1, 1, 28, 1, 1, 29, 1, 1, 30,
            1, 1, 31, 1, 1, 32, 1, 1, 33, 1, 1, 34, 1, 1, 35, 1, 1, 36, 1, 1, 37, 1, 1,
            38, 1, 1, 39, 1, 1, 40, 1, 1, 41, 1, 1, 42, 1, 1, 44, 1, 1, 21, 1, 111, 0, 1,
            12, 1, 1, 12, 2, 1, 12, 3, 1, 12, 4, 1, 12, 5, 1, 12, 6, 1, 12, 7, 1, 12, 8,
            1, 12, 9, 1, 12, 10, 1, 12, 11, 1, 12, 12, 1, 12, 13, 1, 12, 14, 1, 12, 15,
            1, 12, 16, 1, 12, 17, 1, 12, 18, 1, 12, 19, 1, 12, 20, 1, 12, 21, 1, 12, 22,
            1, 12, 23, 1, 12, 24, 1, 12, 25, 1, 12, 26, 1, 12, 27, 1, 12, 28, 1, 12, 29,
            1, 12, 30, 1, 12, 31, 1, 12, 32, 1, 12, 33, 1, 12, 34, 1, 12, 35, 1, 12, 36,
            1, 12, 37, 1, 12, 38, 1, 12, 39, 1, 12, 40, 1, 12, 41, 1, 12, 42, 1, 12, 44,
            1, 12, 44, 1, 0, 8, 1, 21, 11, 1, 21, 22, 1, 21, 23, 1, 21, 24, 1, 21, 25, 1,
            21, 26, 1, 21, 27, 1, 21, 28, 1, 21, 29, 1, 21, 30, 1, 21, 31, 1, 21, 32, 1,
            21, 33, 1, 21, 34, 1, 21, 35, 1, 21, 36, 1, 21, 37, 1, 21, 38, 1, 21, 39, 1,
            21, 42, 1, 21, 44, 1, 21, 8, 1, 15, 11, 1, 15, 22, 1, 15, 23, 1, 15, 24, 1,
            15, 25, 1, 15, 26, 1, 15, 27, 1, 15, 28, 1, 15, 29, 1, 15, 30, 1, 15, 31, 1,
            15, 32, 1, 15, 33, 1, 15, 34, 1, 15, 35, 1, 15, 36, 1, 15, 37, 1, 15, 38, 1,
            15, 39, 1, 15, 42, 1, 15, 44, 1, 15, 8, 1, 16, 11, 1, 16, 22, 1, 16, 23, 1,
            16, 24, 1, 16, 25, 1, 16, 26, 1, 16, 27, 1, 16, 28, 1, 16, 29, 1, 16, 30, 1,
            16, 31, 1, 16, 32, 1, 16, 33, 1, 16, 34, 1, 16, 35, 1, 16, 36, 1, 16, 37, 1,
            16, 38, 1, 16, 39, 1, 16, 42, 1, 16, 44, 1, 16, 8, 1, 17, 11, 1, 17, 22, 1,
            17, 23, 1, 17, 24, 1, 17, 25, 1, 17, 26, 1, 17, 27, 1, 17, 28, 1, 17, 29, 1,
            17, 30, 1, 17, 31, 1, 17, 32, 1, 17, 33, 1, 17, 34, 1, 17, 35, 1, 17, 36, 1,
            17, 37, 1, 17, 38, 1, 17, 39, 1, 17, 42, 1, 17, 44, 1, 17, 8, 1, 18, 11, 1,
            18, 22, 1, 18, 23, 1, 18, 24, 1, 18, 25, 1, 18, 26, 1, 18, 27, 1, 18, 28, 1,
            18, 29, 1, 18, 30, 1, 18, 31, 1, 18, 32, 1, 18, 33, 1, 18, 34, 1, 18, 35, 1,
            18, 36, 1, 18, 37, 1, 18, 38, 1, 18, 39, 1, 18, 42, 1, 18, 44, 1, 18, 8, 1,
            19, 11, 1, 19, 22, 1, 19, 23, 1, 19, 24, 1, 19, 25, 1, 19, 26, 1, 19, 27, 1,
            19, 28, 1, 19, 29, 1, 19, 30, 1, 19, 31, 1, 19, 32, 1, 19, 33, 1, 19, 34, 1,
            19, 35, 1, 19, 36, 1, 19, 37, 1, 19, 38, 1, 19, 39, 1, 19, 42, 1, 19, 44, 1,
            19, 8, 1, 20, 11, 1, 20, 22, 1, 20, 23, 1, 20, 24, 1, 20, 25, 1, 20, 26, 1,
            20, 27, 1, 20, 28, 1, 20, 29, 1, 20, 30, 1, 20, 31, 1, 20, 32, 1, 20, 33, 1,
            20, 34, 1, 20, 35, 1, 20, 36, 1, 20, 37, 1, 20, 38, 1, 20, 39, 1, 20, 42, 1,
            20, 44, 1, 20, 42, 1, 47, 8, 1, 22, 11, 1, 22, 22, 1, 22, 23, 1, 22, 24, 1,
            22, 25, 1, 22, 26, 1, 22, 27, 1, 22, 28, 1, 22, 29, 1, 22, 30, 1, 22, 31, 1,
            22, 32, 1, 22, 33, 1, 22, 34, 1, 22, 35, 1, 22, 36, 1, 22, 37, 1, 22, 38, 1,
            22, 39, 1, 22, 42, 1, 22, 44, 1, 22, 8, 1, 24, 11, 1, 24, 22, 1, 24, 23, 1,
            24, 24, 1, 24, 25, 1, 24, 26, 1, 24, 27, 1, 24, 28, 1, 24, 29, 1, 24, 30, 1,
            24, 31, 1, 24, 32, 1, 24, 33, 1, 24, 34, 1, 24, 35, 1, 24, 36, 1, 24, 37, 1,
            24, 38, 1, 24, 39, 1, 24, 42, 1, 24, 44, 1, 24, 8, 1, 25, 11, 1, 25, 22, 1,
            25, 23, 1, 25, 24, 1, 25, 25, 1, 25, 26, 1, 25, 27, 1, 25, 28, 1, 25, 29, 1,
            25, 30, 1, 25, 31, 1, 25, 32, 1, 25, 33, 1, 25, 34, 1, 25, 35, 1, 25, 36, 1,
            25, 37, 1, 25, 38, 1, 25, 39, 1, 25, 42, 1, 25, 44, 1, 25, 8, 1, 26, 11, 1,
            26, 22, 1, 26, 23, 1, 26, 24, 1, 26, 25, 1, 26, 26, 1, 26, 27, 1, 26, 28, 1,
            26, 29, 1, 26, 30, 1, 26, 31, 1, 26, 32, 1, 26, 33, 1, 26, 34, 1, 26, 35, 1,
            26, 36, 1, 26, 37, 1, 26, 38, 1, 26, 39, 1, 26, 42, 1, 26, 44, 1, 26, 8, 1,
            27, 11, 1, 27, 22, 1, 27, 23, 1, 27, 24, 1, 27, 25, 1, 27, 26, 1, 27, 27, 1,
            27, 28, 1, 27, 29, 1, 27, 30, 1, 27, 31, 1, 27, 32, 1, 27, 33, 1, 27, 34, 1,
            27, 35, 1, 27, 36, 1, 27, 37, 1, 27, 38, 1, 27, 39, 1, 27, 42, 1, 27, 44, 1,
            27, 8, 1, 47, 8, 1, 48, 42, 1, 48, 44, 1, 48, 8, 1, 35, 11, 1, 35, 22, 1, 35,
            23, 1, 35, 24, 1, 35, 25, 1, 35, 26, 1, 35, 27, 1, 35, 28, 1, 35, 29, 1, 35,
            30, 1, 35, 31, 1, 35, 32, 1, 35, 38, 1, 35, 39, 1, 35, 8, 1, 33, 11, 1, 33,
            22, 1, 33, 23, 1, 33, 24, 1, 33, 25, 1, 33, 26, 1, 33, 27, 1, 33, 28, 1, 33,
            29, 1, 33, 30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33, 34, 1, 33, 38, 1, 33,
            39, 1, 33, 8, 1, 29, 11, 1, 29, 22, 1, 29, 23, 1, 29, 24, 1, 29, 25, 1, 29,
            26, 1, 29, 27, 1, 29, 28, 1, 29, 29, 1, 29, 30, 1, 29, 31, 1, 29, 32, 1, 29,
            33, 1, 29, 34, 1, 29, 35, 1, 29, 36, 1, 29, 37, 1, 29, 38, 1, 29, 39, 1, 29,
            42, 1, 29, 44, 1, 29, 8, 1, 30, 11, 1, 30, 22, 1, 30, 23, 1, 30, 24, 1, 30,
            25, 1, 30, 26, 1, 30, 27, 1, 30, 28, 1, 30, 29, 1, 30, 30, 1, 30, 31, 1, 30,
            32, 1, 30, 33, 1, 30, 34, 1, 30, 35, 1, 30, 36, 1, 30, 37, 1, 30, 38, 1, 30,
            39, 1, 30, 42, 1, 30, 44, 1, 30, 8, 1, 31, 11, 1, 31, 22, 1, 31, 23, 1, 31,
            24, 1, 31, 25, 1, 31, 26, 1, 31, 27, 1, 31, 28, 1, 31, 29, 1, 31, 30, 1, 31,
            31, 1, 31, 32, 1, 31, 33, 1, 31, 34, 1, 31, 35, 1, 31, 36, 1, 31, 37, 1, 31,
            38, 1, 31, 39, 1, 31, 42, 1, 31, 44, 1, 31, 8, 1, 32, 11, 1, 32, 22, 1, 32,
            23, 1, 32, 24, 1, 32, 25, 1, 32, 26, 1, 32, 27, 1, 32, 28, 1, 32, 29, 1, 32,
            30, 1, 32, 31, 1, 32, 32, 1, 32, 33, 1, 32, 34, 1, 32, 38, 1, 32, 39, 1, 32,
            8, 1, 34, 11, 1, 34, 22, 1, 34, 23, 1, 34, 24, 1, 34, 25, 1, 34, 26, 1, 34,
            27, 1, 34, 28, 1, 34, 29, 1, 34, 30, 1, 34, 31, 1, 34, 32, 1, 34, 38, 1, 34,
            39, 1, 34, 8, 1, 45, 11, 1, 45, 24, 1, 45, 25, 1, 45, 8, 1, 38, 11, 1, 38,
            24, 1, 38, 25, 1, 38, 26, 1, 38, 27, 1, 38, 28, 1, 38, 29, 1, 38, 30, 1, 38,
            31, 1, 38, 32, 1, 38, 38, 1, 38, 39, 1, 38, 8, 1, 39, 11, 1, 39, 24, 1, 39,
            25, 1, 39, 26, 1, 39, 27, 1, 39, 28, 1, 39, 29, 1, 39, 30, 1, 39, 31, 1, 39,
            32, 1, 39, 38, 1, 39, 39, 1, 39, 8, 1, 36, 11, 1, 36, 24, 1, 36, 25, 1, 36,
            26, 1, 36, 27, 1, 36, 28, 1, 36, 29, 1, 36, 30, 1, 36, 31, 1, 36, 32, 1, 36,
            38, 1, 36, 39, 1, 36, 8, 1, 37, 11, 1, 37, 24, 1, 37, 25, 1, 37, 26, 1, 37,
            27, 1, 37, 28, 1, 37, 29, 1, 37, 30, 1, 37, 31, 1, 37, 32, 1, 37, 38, 1, 37,
            39, 1, 37, 8, 1, 40, 11, 1, 40, 24, 1, 40, 25, 1, 40, 30, 1, 40, 31, 1, 40,
            32, 1, 40, 38, 1, 40, 39, 1, 40, 8, 1, 41, 11, 1, 41, 24, 1, 41, 25, 1, 41,
            30, 1, 41, 31, 1, 41, 32, 1, 41, 38, 1, 41, 39, 1, 41, 8, 1, 42, 11, 1, 42,
            24, 1, 42, 25, 1, 42, 32, 1, 42, 38, 1, 42, 39, 1, 42, 8, 1, 43, 11, 1, 43,
            24, 1, 43, 25, 1, 43, 38, 1, 43, 39, 1, 43, 8, 1, 44, 11, 1, 44, 24, 1, 44,
            25, 1, 44, 39, 1, 44, 8, 1, 46, 11, 1, 46, 25, 1, 46, 11, 1, 35, 22, 1, 35,
            23, 1, 35, 24, 1, 35, 25, 1, 35, 26, 1, 35, 27, 1, 35, 28, 1, 35, 29, 1, 35,
            30, 1, 35, 31, 1, 35, 32, 1, 35, 38, 1, 35, 39, 1, 35, 42, 1, 35, 11, 1, 33,
            22, 1, 33, 23, 1, 33, 24, 1, 33, 25, 1, 33, 26, 1, 33, 27, 1, 33, 28, 1, 33,
            29, 1, 33, 30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33, 34, 1, 33, 38, 1, 33,
            39, 1, 33, 42, 1, 33, 11, 1, 32, 22, 1, 32, 23, 1, 32, 24, 1, 32, 25, 1, 32,
            26, 1, 32, 27, 1, 32, 28, 1, 32, 29, 1, 32, 30, 1, 32, 31, 1, 32, 32, 1, 32,
            33, 1, 32, 34, 1, 32, 38, 1, 32, 39, 1, 32, 42, 1, 32, 11, 1, 34, 22, 1, 34,
            23, 1, 34, 24, 1, 34, 25, 1, 34, 26, 1, 34, 27, 1, 34, 28, 1, 34, 29, 1, 34,
            30, 1, 34, 31, 1, 34, 32, 1, 34, 38, 1, 34, 39, 1, 34, 42, 1, 34, 11, 1, 45,
            24, 1, 45, 25, 1, 45, 42, 1, 45, 11, 1, 38, 24, 1, 38, 25, 1, 38, 26, 1, 38,
            27, 1, 38, 28, 1, 38, 29, 1, 38, 30, 1, 38, 31, 1, 38, 32, 1, 38, 38, 1, 38,
            39, 1, 38, 42, 1, 38, 11, 1, 39, 24, 1, 39, 25, 1, 39, 26, 1, 39, 27, 1, 39,
            28, 1, 39, 29, 1, 39, 30, 1, 39, 31, 1, 39, 32, 1, 39, 38, 1, 39, 39, 1, 39,
            42, 1, 39, 11, 1, 36, 24, 1, 36, 25, 1, 36, 26, 1, 36, 27, 1, 36, 28, 1, 36,
            29, 1, 36, 30, 1, 36, 31, 1, 36, 32, 1, 36, 38, 1, 36, 39, 1, 36, 42, 1, 36,
            11, 1, 37, 24, 1, 37, 25, 1, 37, 26, 1, 37, 27, 1, 37, 28, 1, 37, 29, 1, 37,
            30, 1, 37, 31, 1, 37, 32, 1, 37, 38, 1, 37, 39, 1, 37, 42, 1, 37, 11, 1, 40,
            24, 1, 40, 25, 1, 40, 30, 1, 40, 31, 1, 40, 32, 1, 40, 38, 1, 40, 39, 1, 40,
            42, 1, 40, 11, 1, 41, 24, 1, 41, 25, 1, 41, 30, 1, 41, 31, 1, 41, 32, 1, 41,
            38, 1, 41, 39, 1, 41, 42, 1, 41, 11, 1, 42, 24, 1, 42, 25, 1, 42, 32, 1, 42,
            38, 1, 42, 39, 1, 42, 42, 1, 42, 11, 1, 43, 24, 1, 43, 25, 1, 43, 38, 1, 43,
            39, 1, 43, 42, 1, 43, 11, 1, 44, 24, 1, 44, 25, 1, 44, 39, 1, 44, 42, 1, 44,
            11, 1, 46, 25, 1, 46, 42, 1, 46, 44, 1, 47, 11, 1, 35, 22, 1, 35, 23, 1, 35,
            24, 1, 35, 25, 1, 35, 26, 1, 35, 27, 1, 35, 28, 1, 35, 29, 1, 35, 30, 1, 35,
            31, 1, 35, 32, 1, 35, 38, 1, 35, 39, 1, 35, 44, 1, 35, 11, 1, 33, 22, 1, 33,
            23, 1, 33, 24, 1, 33, 25, 1, 33, 26, 1, 33, 27, 1, 33, 28, 1, 33, 29, 1, 33,
            30, 1, 33, 31, 1, 33, 32, 1, 33, 33, 1, 33, 34, 1, 33, 38, 1, 33, 39, 1, 33,
            44, 1, 33, 11, 1, 32, 22, 1, 32, 23, 1, 32, 24, 1, 32, 25, 1, 32, 26, 1, 32,
            27, 1, 32, 28, 1, 32, 29, 1, 32, 30, 1, 32, 31, 1, 32, 32, 1, 32, 33, 1, 32,
            34, 1, 32, 38, 1, 32, 39, 1, 32, 44, 1, 32, 11, 1, 34, 22, 1, 34, 23, 1, 34,
            24, 1, 34, 25, 1, 34, 26, 1, 34, 27, 1, 34, 28, 1, 34, 29, 1, 34, 30, 1, 34,
            31, 1, 34, 32, 1, 34, 38, 1, 34, 39, 1, 34, 44, 1, 34, 11, 1, 45, 24, 1, 45,
            25, 1, 45, 44, 1, 45, 11, 1, 38, 24, 1, 38, 25, 1, 38, 26, 1, 38, 27, 1, 38,
            28, 1, 38, 29, 1, 38, 30, 1, 38, 31, 1, 38, 32, 1, 38, 38, 1, 38, 39, 1, 38,
            44, 1, 38, 11, 1, 39, 24, 1, 39, 25, 1, 39, 26, 1, 39, 27, 1, 39, 28, 1, 39,
            29, 1, 39, 30, 1, 39, 31, 1, 39, 32, 1, 39, 38, 1, 39, 39, 1, 39, 44, 1, 39,
            11, 1, 36, 24, 1, 36, 25, 1, 36, 26, 1, 36, 27, 1, 36, 28, 1, 36, 29, 1, 36,
            30, 1, 36, 31, 1, 36, 32, 1, 36, 38, 1, 36, 39, 1, 36, 44, 1, 36, 11, 1, 37,
            24, 1, 37, 25, 1, 37, 26, 1, 37, 27, 1, 37, 28, 1, 37, 29, 1, 37, 30, 1, 37,
            31, 1, 37, 32, 1, 37, 38, 1, 37, 39, 1, 37, 44, 1, 37, 11, 1, 40, 24, 1, 40,
            25, 1, 40, 30, 1, 40, 31, 1, 40, 32, 1, 40, 38, 1, 40, 39, 1, 40, 44, 1, 40,
            11, 1, 41, 24, 1, 41, 25, 1, 41, 30, 1, 41, 31, 1, 41, 32, 1, 41, 38, 1, 41,
            39, 1, 41, 44, 1, 41, 11, 1, 42, 24, 1, 42, 25, 1, 42, 32, 1, 42, 38, 1, 42,
            39, 1, 42, 44, 1, 42, 11, 1, 43, 24, 1, 43, 25, 1, 43, 38, 1, 43, 39, 1, 43,
            44, 1, 43, 11, 1, 44, 24, 1, 44, 25, 1, 44, 39, 1, 44, 44, 1, 44, 11, 1, 46,
            25, 1, 46, 44, 1, 46, 0, 1, 50, 1, 1, 50, 2, 1, 50, 3, 1, 50, 4, 1, 50, 5, 1,
            50, 6, 1, 50, 7, 1, 50, 8, 1, 50, 9, 1, 50, 10, 1, 50, 11, 1, 50, 12, 1, 50,
            13, 1, 50, 14, 1, 50, 15, 1, 50, 16, 1, 50, 17, 1, 50, 18, 1, 50, 19, 1, 50,
            20, 1, 50, 21, 1, 50, 22, 1, 50, 23, 1, 50, 24, 1, 50, 25, 1, 50, 26, 1, 50,
            27, 1, 50, 28, 1, 50, 29, 1, 50, 30, 1, 50, 31, 1, 50, 32, 1, 50, 33, 1, 50,
            34, 1, 50, 35, 1, 50, 36, 1, 50, 37, 1, 50, 38, 1, 50, 39, 1, 50, 40, 1, 50,
            41, 1, 50, 42, 1, 50, 40, 1, 151, 42, 1, 151, 0, 1, 50, 1, 1, 50, 2, 1, 50,
            3, 1, 50, 4, 1, 50, 5, 1, 50, 6, 1, 50, 7, 1, 50, 8, 1, 50, 9, 1, 50, 10, 1,
            50, 11, 1, 50, 12, 1, 50, 13, 1, 50, 14, 1, 50, 15, 1, 50, 16, 1, 50, 17, 1,
            50, 18, 1, 50, 19, 1, 50, 20, 1, 50, 21, 1, 50, 22, 1, 50, 23, 1, 50, 24, 1,
            50, 25, 1, 50, 26, 1, 50, 27, 1, 50, 28, 1, 50, 29, 1, 50, 30, 1, 50, 31, 1,
            50, 32, 1, 50, 33, 1, 50, 34, 1, 50, 35, 1, 50, 36, 1, 50, 37, 1, 50, 38, 1,
            50, 39, 1, 50, 40, 1, 50, 41, 1, 50, 42, 1, 50, 42, 1, 153, 0, 1, 50, 1, 1,
            50, 2, 1, 50, 3, 1, 50, 4, 1, 50, 5, 1, 50, 6, 1, 50, 7, 1, 50, 8, 1, 50, 9,
            1, 50, 10, 1, 50, 11, 1, 50, 12, 1, 50, 13, 1, 50, 14, 1, 50, 15, 1, 50, 16,
            1, 50, 17, 1, 50, 18, 1, 50, 19, 1, 50, 20, 1, 50, 21, 1, 50, 22, 1, 50, 23,
            1, 50, 24, 1, 50, 25, 1, 50, 26, 1, 50, 27, 1, 50, 28, 1, 50, 29, 1, 50, 30,
            1, 50, 31, 1, 50, 32, 1, 50, 33, 1, 50, 34, 1, 50, 35, 1, 50, 36, 1, 50, 37,
            1, 50, 38, 1, 50, 39, 1, 50, 40, 1, 50, 41, 1, 50, 42, 1, 50, 40, 1, 152, 42,
            1, 152, 0, 1, 51, 1, 1, 51, 2, 1, 51, 3, 1, 51, 4, 1, 51, 5, 1, 51, 6, 1, 51,
            7, 1, 51, 8, 1, 51, 9, 1, 51, 10, 1, 51, 11, 1, 51, 12, 1, 51, 13, 1, 51, 14,
            1, 51, 15, 1, 51, 16, 1, 51, 17, 1, 51, 18, 1, 51, 19, 1, 51, 20, 1, 51, 21,
            1, 51, 22, 1, 51, 23, 1, 51, 24, 1, 51, 25, 1, 51, 26, 1, 51, 27, 1, 51, 28,
            1, 51, 29, 1, 51, 30, 1, 51, 31, 1, 51, 32, 1, 51, 33, 1, 51, 34, 1, 51, 35,
            1, 51, 36, 1, 51, 37, 1, 51, 38, 1, 51, 39, 1, 51, 40, 1, 51, 41, 1, 51, 42,
            1, 51, 0, 1, 52, 1, 1, 52, 2, 1, 52, 3, 1, 52, 4, 1, 52, 5, 1, 52, 6, 1, 52,
            7, 1, 52, 8, 1, 52, 9, 1, 52, 10, 1, 52, 11, 1, 52, 12, 1, 52, 13, 1, 52, 14,
            1, 52, 15, 1, 52, 16, 1, 52, 17, 1, 52, 18, 1, 52, 19, 1, 52, 20, 1, 52, 21,
            1, 52, 22, 1, 52, 23, 1, 52, 24, 1, 52, 25, 1, 52, 26, 1, 52, 27, 1, 52, 28,
            1, 52, 29, 1, 52, 30, 1, 52, 31, 1, 52, 32, 1, 52, 33, 1, 52, 34, 1, 52, 35,
            1, 52, 36, 1, 52, 37, 1, 52, 38, 1, 52, 39, 1, 52, 40, 1, 52, 41, 1, 52, 42,
            1, 52, 44, 1, 200, 0, 1, 197, 1, 1, 197, 2, 1, 197, 3, 1, 197, 4, 1, 197, 5,
            1, 197, 6, 1, 197, 7, 1, 197, 8, 1, 197, 9, 1, 197, 10, 1, 197, 11, 1, 197,
            12, 1, 197, 13, 1, 197, 14, 1, 197, 15, 1, 197, 16, 1, 197, 17, 1, 197, 18,
            1, 197, 19, 1, 197, 20, 1, 197, 21, 1, 197, 22, 1, 197, 23, 1, 197, 24, 1,
            197, 25, 1, 197, 26, 1, 197, 27, 1, 197, 28, 1, 197, 29, 1, 197, 30, 1, 197,
            31, 1, 197, 32, 1, 197, 33, 1, 197, 34, 1, 197, 35, 1, 197, 36, 1, 197, 37,
            1, 197, 38, 1, 197, 39, 1, 197, 40, 1, 197, 41, 1, 197, 42, 1, 197, 44, 1,
            197, 44, 1, 199, 0, 1, 198, 1, 1, 198, 2, 1, 198, 3, 1, 198, 4, 1, 198, 5, 1,
            198, 6, 1, 198, 7, 1, 198, 8, 1, 198, 9, 1, 198, 10, 1, 198, 11, 1, 198, 12,
            1, 198, 13, 1, 198, 14, 1, 198, 15, 1, 198, 16, 1, 198, 17, 1, 198, 18, 1,
            198, 19, 1, 198, 20, 1, 198, 21, 1, 198, 22, 1, 198, 23, 1, 198, 24, 1, 198,
            25, 1, 198, 26, 1, 198, 27, 1, 198, 28, 1, 198, 29, 1, 198, 30, 1, 198, 31,
            1, 198, 32, 1, 198, 33, 1, 198, 34, 1, 198, 35, 1, 198, 36, 1, 198, 37, 1,
            198, 38, 1, 198, 39, 1, 198, 40, 1, 198, 41, 1, 198, 42, 1, 198, 44, 1, 198,
            44, 1, 49,
        ],
        reduce_offsets: &[
            0, 0, 129, 129, 129, 261, 390, 522, 648, 648, 648, 648, 654, 660, 660, 666,
            669, 675, 681, 687, 690, 693, 696, 696, 702, 705, 711, 711, 714, 843, 846,
            975, 975, 1107, 1239, 1371, 1371, 1371, 1374, 1374, 1506, 1506, 1506, 1509,
            1509, 1641, 1644, 1644, 1776, 1776, 1779, 1779, 1911, 1911, 1911, 1914, 1914,
            2046, 2049, 2049, 2181, 2181, 2184, 2184, 2316, 2448, 2580, 2583, 2583, 2715,
            2718, 2718, 2718, 2784, 2850, 2916, 2982, 3048, 3114, 3180, 3180, 3180, 3180,
            3180, 3180, 3183, 3183, 3183, 3249, 3315, 3381, 3447, 3513, 3516, 3516, 3516,
            3516, 3525, 3525, 3570, 3570, 3621, 3621, 3687, 3687, 3753, 3753, 3819, 3819,
            3870, 3870, 3915, 3915, 3927, 3927, 3966, 3966, 4005, 4005, 4044, 4044, 4083,
            4083, 4110, 4110, 4137, 4137, 4158, 4158, 4176, 4176, 4191, 4191, 4200, 4200,
            4200, 4200, 4245, 4245, 4296, 4296, 4347, 4347, 4392, 4392, 4404, 4404, 4443,
            4443, 4482, 4482, 4521, 4521, 4560, 4560, 4587, 4587, 4614, 4614, 4635, 4635,
            4653, 4653, 4668, 4668, 4677, 4680, 4680, 4680, 4680, 4680, 4725, 4725, 4776,
            4776, 4827, 4827, 4872, 4872, 4884, 4884, 4923, 4923, 4962, 4962, 5001, 5001,
            5040, 5040, 5067, 5067, 5094, 5094, 5115, 5115, 5133, 5133, 5148, 5148, 5157,
            5157, 5286, 5292, 5421, 5424, 5553, 5559, 5688, 5688, 5817, 5817, 5820, 5952,
            5955, 6087, 6090,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = Token;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u8;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = true;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 215usize] = [
            0u64, 0u64, 0u64, 0u64, 26388279066623u64, 0u64, 26388279066623u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 3145728u64, 0u64, 0u64, 5497558138880u64,
            5497558138880u64, 0u64, 0u64, 1u64, 0u64, 5497558138880u64, 4398046511104u64,
            3145728u64, 0u64, 0u64, 8796093022207u64, 0u64, 8796093022207u64, 0u64,
            26388279066623u64, 26388279066623u64, 26388279066623u64, 0u64, 0u64, 0u64,
            0u64, 26388279066623u64, 0u64, 0u64, 0u64, 0u64, 26388279066623u64, 0u64,
            0u64, 26388279066623u64, 0u64, 0u64, 0u64, 26388279066623u64, 0u64, 0u64,
            0u64, 0u64, 26388279066623u64, 0u64, 0u64, 26388279066623u64, 0u64, 0u64,
            0u64, 26388279066623u64, 26388279066623u64, 26388279066623u64, 0u64, 0u64,
            26388279066623u64, 17592186044416u64, 0u64, 0u64, 23089739991296u64,
            23089739991296u64, 23089739991296u64, 23089739991296u64, 23089739991296u64,
            23089739991296u64, 23089739991296u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 23089739991296u64, 23089739991296u64, 23089739991296u64,
            23089739991296u64, 23089739991296u64, 0u64, 0u64, 0u64, 0u64,
            21990232555776u64, 0u64, 0u64, 0u64, 0u64, 0u64, 23089739991296u64, 0u64,
            23089739991296u64, 0u64, 23089739991296u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 8796093022207u64,
            0u64, 8796093022207u64, 0u64, 8796093022207u64, 0u64, 8796093022207u64, 0u64,
            8796093022207u64, 0u64, 0u64, 26388279066623u64, 0u64, 26388279066623u64,
            17592186044416u64,
        ];
        static RULES: [u16; 215usize] = [
            0u16, 0u16, 0u16, 0u16, 54u16, 0u16, 55u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 64u16, 0u16, 0u16, 113u16, 115u16, 0u16, 0u16, 114u16, 0u16,
            116u16, 11u16, 65u16, 0u16, 0u16, 109u16, 0u16, 110u16, 0u16, 14u16, 15u16,
            3u16, 0u16, 0u16, 0u16, 0u16, 5u16, 0u16, 0u16, 0u16, 0u16, 6u16, 0u16, 0u16,
            10u16, 0u16, 0u16, 0u16, 8u16, 0u16, 0u16, 0u16, 0u16, 4u16, 0u16, 0u16,
            9u16, 0u16, 0u16, 0u16, 7u16, 12u16, 2u16, 0u16, 0u16, 13u16, 1u16, 0u16,
            0u16, 22u16, 16u16, 17u16, 18u16, 19u16, 20u16, 21u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 23u16, 25u16, 26u16, 27u16, 28u16, 0u16, 0u16,
            0u16, 0u16, 49u16, 0u16, 0u16, 0u16, 0u16, 0u16, 30u16, 0u16, 31u16, 0u16,
            32u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 51u16, 0u16, 51u16, 0u16, 51u16, 0u16, 52u16, 0u16,
            53u16, 0u16, 0u16, 198u16, 0u16, 199u16, 50u16,
        ];
        let rule = RULES[state];
        if rule == 0 {
            return None;
        }
        let t = class as usize;
        if MASKS[state * 1usize + t / 64] & (1 << (t % 64)) != 0 {
            Some((rule - 1) as usize)
        } else {
            None
        }
    }
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 10320usize] = Parser::__ROWS
            .actions::<10320usize>(48usize);
        static GOTOS: [u16; 7310usize] = Parser::__ROWS.gotos::<7310usize>(34usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 48usize,
            goto_width: 34usize,
            actions: &ACTIONS,
            gotos: &GOTOS,
            folds: Self::__ROWS.shift_term_folds,
        })
    };
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                let rows = &Self::__ROWS;
                const SHIFT_TERM_FOLDS: &[u32] = Parser::__ROWS.shift_term_folds;
                let mut shift_term_fold_cursor = 0usize;
                let num_rules = 244usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(rows.rule_names[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: rows.rule_lengths[i] as usize,
                        });
                }
                let num_states = 215usize;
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[71, 72, 3];
                static CHAIN_STEPS: &[u16] = &[41, 32768, 42];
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
        