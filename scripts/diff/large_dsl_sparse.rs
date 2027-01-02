
// ================================User Codes Begin================================
use crate::tokens::DslToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 84
# of states: 838

0: Script -> TopItem+
1: TopItem -> SelectStmt semi
2: TopItem -> InsertStmt semi
3: TopItem -> UpdateStmt semi
4: TopItem -> DeleteStmt semi
5: TopItem -> CreateTableStmt semi
6: TopItem -> CreateIndexStmt semi
7: TopItem -> FnDecl
8: TopItem -> StructDecl
9: TopItem -> EnumDecl
10: SelectStmt -> kw_select kw_distinct? $sep(ProjItem, comma, +) FromClause? WhereClause? GroupClause? HavingClause? OrderClause? LimitClause?
11: ProjItem -> star
12: ProjItem -> Expr (kw_as, ident)?
13: FromClause -> kw_from TableRef JoinClause*
14: TableRef -> ident (kw_as, ident)?
15: TableRef -> lparen SelectStmt rparen kw_as ident
16: JoinClause -> JoinKind TableRef kw_on Expr
17: JoinKind -> kw_join
18: JoinKind -> kw_inner kw_join
19: JoinKind -> kw_left kw_join
20: JoinKind -> kw_left kw_outer kw_join
21: JoinKind -> kw_right kw_join
22: JoinKind -> kw_right kw_outer kw_join
23: WhereClause -> kw_where Expr
24: GroupClause -> kw_group kw_by $sep(Expr, comma, +)
25: HavingClause -> kw_having Expr
26: OrderClause -> kw_order kw_by $sep(OrderItem, comma, +)
27: OrderItem -> Expr OrderDir?
28: OrderDir -> kw_asc
29: OrderDir -> kw_desc
30: LimitClause -> kw_limit int_lit (kw_offset, int_lit)?
31: InsertStmt -> kw_insert kw_into ident (lparen, $sep(ident, comma, +), rparen)? kw_values $sep(ValueRow, comma, +)
32: ValueRow -> lparen $sep(Expr, comma, +) rparen
33: UpdateStmt -> kw_update ident kw_set $sep(AssignItem, comma, +) WhereClause?
34: AssignItem -> ident eq Expr
35: DeleteStmt -> kw_delete kw_from ident WhereClause?
36: CreateTableStmt -> kw_create kw_table ident lparen $sep(ColDef, comma, +) rparen
37: ColDef -> ident TypeExpr ColConstraint*
38: ColConstraint -> kw_primary kw_key
39: ColConstraint -> kw_not kw_null
40: ColConstraint -> kw_unique
41: ColConstraint -> kw_default Expr
42: CreateIndexStmt -> kw_create kw_unique? kw_index ident kw_on ident lparen $sep(ident, comma, +) rparen
43: FnDecl -> kw_fn ident lparen $sep(FnParam, comma, *) rparen (arrow, TypeExpr)? Block
44: FnParam -> kw_mut? ident colon TypeExpr
45: StructDecl -> kw_struct ident lbrace $sep(StructField, comma, *) rbrace
46: StructField -> ident colon TypeExpr
47: EnumDecl -> kw_enum ident lbrace $sep(EnumVariant, comma, +) rbrace
48: EnumVariant -> ident (lparen, $sep(TypeExpr, comma, +), rparen)?
49: TypeExpr -> ident
50: TypeExpr -> lbracket TypeExpr semi int_lit rbracket
51: TypeExpr -> lparen $sep(TypeExpr, comma, +) rparen
52: Block -> lbrace Stmt* rbrace
53: Stmt -> kw_let kw_mut? ident (colon, TypeExpr)? eq Expr semi
54: Stmt -> kw_if Expr Block (kw_else, Block)?
55: Stmt -> kw_while Expr Block
56: Stmt -> kw_for ident kw_in Expr Block
57: Stmt -> kw_match Expr lbrace $sep(MatchArm, comma, +) rbrace
58: Stmt -> kw_return Expr? semi
59: Stmt -> Expr semi
60: MatchArm -> Pattern fat_arrow Expr
61: Pattern -> ident
62: Pattern -> int_lit
63: Pattern -> Pattern pipe Pattern
64: Expr -> Expr kw_or Expr
65: Expr -> Expr kw_and Expr
66: Expr -> Expr eqeq Expr
67: Expr -> Expr neq Expr
68: Expr -> Expr lt Expr
69: Expr -> Expr le Expr
70: Expr -> Expr gt Expr
71: Expr -> Expr ge Expr
72: Expr -> Expr plus Expr
73: Expr -> Expr minus Expr
74: Expr -> Expr star Expr
75: Expr -> Expr slash Expr
76: Expr -> Expr percent Expr
77: Expr -> kw_not Expr
78: Expr -> Expr kw_is kw_not? kw_null
79: Expr -> Expr kw_in lparen $sep(Expr, comma, +) rparen
80: Expr -> kw_case WhenBranch+ (kw_else, Expr)? kw_end
81: Expr -> PostfixExpr
82: WhenBranch -> kw_when Expr kw_then Expr
83: PostfixExpr -> PostfixExpr dot ident
84: PostfixExpr -> PostfixExpr lbracket Expr rbracket
85: PostfixExpr -> PostfixExpr lparen $sep(Expr, comma, *) rparen
86: PostfixExpr -> Atom
87: Atom -> ident
88: Atom -> int_lit
89: Atom -> str_lit
90: Atom -> kw_true
91: Atom -> kw_false
92: Atom -> kw_null
93: Atom -> lparen Expr rparen
94: Atom -> lbracket $sep(Expr, comma, *) rbracket
95: TopItem+ -> TopItem
96: TopItem+ -> TopItem+ TopItem
97: TopItem+ -> TopItem+
98: kw_distinct? -> kw_distinct
99: kw_distinct? ->
100: $sep(ProjItem, comma, +) -> ProjItem
101: $sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +) comma ProjItem
102: $sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +)
103: FromClause? -> FromClause
104: FromClause? ->
105: WhereClause? -> WhereClause
106: WhereClause? ->
107: GroupClause? -> GroupClause
108: GroupClause? ->
109: HavingClause? -> HavingClause
110: HavingClause? ->
111: OrderClause? -> OrderClause
112: OrderClause? ->
113: LimitClause? -> LimitClause
114: LimitClause? ->
115: (kw_as, ident) -> kw_as ident
116: (kw_as, ident)? -> (kw_as, ident)
117: (kw_as, ident)? ->
118: JoinClause+ -> JoinClause
119: JoinClause+ -> JoinClause+ JoinClause
120: JoinClause* -> JoinClause+
121: JoinClause* ->
122: $sep(Expr, comma, +) -> Expr
123: $sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
124: $sep(Expr, comma, +) -> $sep(Expr, comma, +)
125: $sep(OrderItem, comma, +) -> OrderItem
126: $sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +) comma OrderItem
127: $sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +)
128: OrderDir? -> OrderDir
129: OrderDir? ->
130: (kw_offset, int_lit) -> kw_offset int_lit
131: (kw_offset, int_lit)? -> (kw_offset, int_lit)
132: (kw_offset, int_lit)? ->
133: $sep(ident, comma, +) -> ident
134: $sep(ident, comma, +) -> $sep(ident, comma, +) comma ident
135: $sep(ident, comma, +) -> $sep(ident, comma, +)
136: (lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
137: (lparen, $sep(ident, comma, +), rparen)? -> (lparen, $sep(ident, comma, +), rparen)
138: (lparen, $sep(ident, comma, +), rparen)? ->
139: $sep(ValueRow, comma, +) -> ValueRow
140: $sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +) comma ValueRow
141: $sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +)
142: $sep(AssignItem, comma, +) -> AssignItem
143: $sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +) comma AssignItem
144: $sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +)
145: $sep(ColDef, comma, +) -> ColDef
146: $sep(ColDef, comma, +) -> $sep(ColDef, comma, +) comma ColDef
147: $sep(ColDef, comma, +) -> $sep(ColDef, comma, +)
148: ColConstraint+ -> ColConstraint
149: ColConstraint+ -> ColConstraint+ ColConstraint
150: ColConstraint* -> ColConstraint+
151: ColConstraint* ->
152: kw_unique? -> kw_unique
153: kw_unique? ->
154: $sep(FnParam, comma, +) -> FnParam
155: $sep(FnParam, comma, +) -> $sep(FnParam, comma, +) comma FnParam
156: $sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
157: $sep(FnParam, comma, *) ->
158: (arrow, TypeExpr) -> arrow TypeExpr
159: (arrow, TypeExpr)? -> (arrow, TypeExpr)
160: (arrow, TypeExpr)? ->
161: kw_mut? -> kw_mut
162: kw_mut? ->
163: $sep(StructField, comma, +) -> StructField
164: $sep(StructField, comma, +) -> $sep(StructField, comma, +) comma StructField
165: $sep(StructField, comma, *) -> $sep(StructField, comma, +)
166: $sep(StructField, comma, *) ->
167: $sep(EnumVariant, comma, +) -> EnumVariant
168: $sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +) comma EnumVariant
169: $sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +)
170: $sep(TypeExpr, comma, +) -> TypeExpr
171: $sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
172: $sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +)
173: (lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
174: (lparen, $sep(TypeExpr, comma, +), rparen)? -> (lparen, $sep(TypeExpr, comma, +), rparen)
175: (lparen, $sep(TypeExpr, comma, +), rparen)? ->
176: Stmt+ -> Stmt
177: Stmt+ -> Stmt+ Stmt
178: Stmt* -> Stmt+
179: Stmt* ->
180: (colon, TypeExpr) -> colon TypeExpr
181: (colon, TypeExpr)? -> (colon, TypeExpr)
182: (colon, TypeExpr)? ->
183: (kw_else, Block) -> kw_else Block
184: (kw_else, Block)? -> (kw_else, Block)
185: (kw_else, Block)? ->
186: $sep(MatchArm, comma, +) -> MatchArm
187: $sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +) comma MatchArm
188: $sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +)
189: Expr? -> Expr
190: Expr? ->
191: kw_not? -> kw_not
192: kw_not? ->
193: WhenBranch+ -> WhenBranch
194: WhenBranch+ -> WhenBranch+ WhenBranch
195: WhenBranch+ -> WhenBranch+
196: (kw_else, Expr) -> kw_else Expr
197: (kw_else, Expr)? -> (kw_else, Expr)
198: (kw_else, Expr)? ->
199: $sep(Expr, comma, *) -> $sep(Expr, comma, +)
200: $sep(Expr, comma, *) ->
201: Augmented -> VirtualStart(0) Script eof

*/
// =============================Generated Codes Begin==============================
#[allow(unused_imports)]
use ::rusty_lr::__prelude::*;
/**Parse `Script` from an iterator of `DslToken` tokens.

`ScriptContext::new().parse(input)` returns the first successful value or a [`ParseError`]. Use `parse_all` for all results.

- **Value** `u64`
- **Location** `::rusty_lr::DefaultLocation`. Use `parse_with_locations` to supply `(token, location)` pairs.

`new` uses `Global`. `default()` is equivalent. `new_in(allocator)` selects the grammar's `$allocator` type. Use `try_new` or `try_new_in` to handle allocation failures.*/
#[allow(non_camel_case_types, dead_code)]
pub type ScriptContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ScriptDfsContext<
    __RustyLRAllocator,
>;
#[allow(non_camel_case_types, dead_code)]
///Depth-first context for [`ScriptContext`]. The allocator can be a borrowed handle.
pub type ScriptDfsContext<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    __Data<__RustyLRAllocator>,
    ScriptExtracter,
    u16,
    1usize,
    {
        <Data as ::rusty_lr::parser::semantic_value::SemanticValue>::HAS_LIST_FOLDS
            as usize
    },
>;
#[allow(non_camel_case_types, dead_code)]
pub type Rule = ::rusty_lr::production::Production<TerminalClasses, NonTerminals>;
#[allow(non_camel_case_types, dead_code)]
/// A parsing failure, either `Failure::Syntax` with [`SyntaxError`] diagnostics or `Failure::Allocation`.
///
/// Use `kind()` to classify the failure and `as_syntax()` to borrow the diagnostics.
/// `input_index()` gives the zero-based token index. For allocation failures and
/// invalid contexts, `input_index()`, `location()` and `term()` all return `None`.
///
/// Check each `parse_all` item for a late allocation failure.
/// Call `reset()` before reusing the context.
pub type ParseError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::Failure<
    SyntaxError<__RustyLRAllocator>,
>;
#[allow(unused_imports)]
use ::rusty_lr::parser::allocation::PushValue as _;
#[allow(dead_code)]
/**Diagnostics carried by `Failure::Syntax` in [`ParseError`].

At a failing position, `term()` identifies the `DslToken` token or EOF. `location()` borrows the location of type `::rusty_lr::DefaultLocation`. `expected_token_str()` lists expected terminal classes when available.

`action_errors()` borrows rejections of type `::rusty_lr::DefaultReduceActionError`. Branch storage uses the context allocator.*/
pub type SyntaxError<__RustyLRAllocator = ::rusty_lr::__prelude::Global> = ::rusty_lr::parser::nondeterministic::ParseError<
    DslToken,
    ::rusty_lr::DefaultLocation,
    ::rusty_lr::DefaultReduceActionError,
    TerminalClasses,
    __RustyLRAllocator,
>;
/// A enum that represents terminal classes
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    ::core::hash::Hash,
    ::core::cmp::PartialEq,
    ::core::cmp::Eq,
    ::core::cmp::PartialOrd,
    ::core::cmp::Ord
)]
#[repr(usize)]
pub enum TerminalClasses {
    kw_select,
    kw_distinct,
    kw_from,
    kw_where,
    kw_join,
    kw_inner,
    kw_left,
    kw_right,
    kw_outer,
    kw_on,
    kw_group,
    kw_by,
    kw_having,
    kw_order,
    kw_asc,
    kw_desc,
    kw_limit,
    kw_offset,
    kw_as,
    kw_insert,
    kw_into,
    kw_values,
    kw_update,
    kw_set,
    kw_delete,
    kw_create,
    kw_table,
    kw_index,
    kw_unique,
    kw_primary,
    kw_key,
    kw_not,
    kw_null,
    kw_default,
    kw_and,
    kw_or,
    kw_in,
    kw_is,
    kw_case,
    kw_when,
    kw_then,
    kw_else,
    kw_end,
    kw_fn,
    kw_struct,
    kw_enum,
    kw_let,
    kw_mut,
    kw_if,
    kw_while,
    kw_for,
    kw_return,
    kw_match,
    kw_true,
    kw_false,
    ident,
    int_lit,
    str_lit,
    lparen,
    rparen,
    lbrace,
    rbrace,
    lbracket,
    rbracket,
    comma,
    semi,
    colon,
    dot,
    arrow,
    fat_arrow,
    eq,
    eqeq,
    neq,
    lt,
    le,
    gt,
    ge,
    plus,
    minus,
    star,
    slash,
    percent,
    pipe,
    __rustylr_other_terminals,
    error,
    eof,
    VirtualStart0,
}
impl TerminalClasses {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 87usize, "Terminal class index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::rusty_lr::parser::terminalclass::TerminalClass for TerminalClasses {
    type Term = DslToken;
    const ERROR: Self = Self::error;
    const EOF: Self = Self::eof;
    fn as_str(&self) -> &'static str {
        match self {
            TerminalClasses::kw_select => "kw_select",
            TerminalClasses::kw_distinct => "kw_distinct",
            TerminalClasses::kw_from => "kw_from",
            TerminalClasses::kw_where => "kw_where",
            TerminalClasses::kw_join => "kw_join",
            TerminalClasses::kw_inner => "kw_inner",
            TerminalClasses::kw_left => "kw_left",
            TerminalClasses::kw_right => "kw_right",
            TerminalClasses::kw_outer => "kw_outer",
            TerminalClasses::kw_on => "kw_on",
            TerminalClasses::kw_group => "kw_group",
            TerminalClasses::kw_by => "kw_by",
            TerminalClasses::kw_having => "kw_having",
            TerminalClasses::kw_order => "kw_order",
            TerminalClasses::kw_asc => "kw_asc",
            TerminalClasses::kw_desc => "kw_desc",
            TerminalClasses::kw_limit => "kw_limit",
            TerminalClasses::kw_offset => "kw_offset",
            TerminalClasses::kw_as => "kw_as",
            TerminalClasses::kw_insert => "kw_insert",
            TerminalClasses::kw_into => "kw_into",
            TerminalClasses::kw_values => "kw_values",
            TerminalClasses::kw_update => "kw_update",
            TerminalClasses::kw_set => "kw_set",
            TerminalClasses::kw_delete => "kw_delete",
            TerminalClasses::kw_create => "kw_create",
            TerminalClasses::kw_table => "kw_table",
            TerminalClasses::kw_index => "kw_index",
            TerminalClasses::kw_unique => "kw_unique",
            TerminalClasses::kw_primary => "kw_primary",
            TerminalClasses::kw_key => "kw_key",
            TerminalClasses::kw_not => "kw_not",
            TerminalClasses::kw_null => "kw_null",
            TerminalClasses::kw_default => "kw_default",
            TerminalClasses::kw_and => "kw_and",
            TerminalClasses::kw_or => "kw_or",
            TerminalClasses::kw_in => "kw_in",
            TerminalClasses::kw_is => "kw_is",
            TerminalClasses::kw_case => "kw_case",
            TerminalClasses::kw_when => "kw_when",
            TerminalClasses::kw_then => "kw_then",
            TerminalClasses::kw_else => "kw_else",
            TerminalClasses::kw_end => "kw_end",
            TerminalClasses::kw_fn => "kw_fn",
            TerminalClasses::kw_struct => "kw_struct",
            TerminalClasses::kw_enum => "kw_enum",
            TerminalClasses::kw_let => "kw_let",
            TerminalClasses::kw_mut => "kw_mut",
            TerminalClasses::kw_if => "kw_if",
            TerminalClasses::kw_while => "kw_while",
            TerminalClasses::kw_for => "kw_for",
            TerminalClasses::kw_return => "kw_return",
            TerminalClasses::kw_match => "kw_match",
            TerminalClasses::kw_true => "kw_true",
            TerminalClasses::kw_false => "kw_false",
            TerminalClasses::ident => "ident",
            TerminalClasses::int_lit => "int_lit",
            TerminalClasses::str_lit => "str_lit",
            TerminalClasses::lparen => "lparen",
            TerminalClasses::rparen => "rparen",
            TerminalClasses::lbrace => "lbrace",
            TerminalClasses::rbrace => "rbrace",
            TerminalClasses::lbracket => "lbracket",
            TerminalClasses::rbracket => "rbracket",
            TerminalClasses::comma => "comma",
            TerminalClasses::semi => "semi",
            TerminalClasses::colon => "colon",
            TerminalClasses::dot => "dot",
            TerminalClasses::arrow => "arrow",
            TerminalClasses::fat_arrow => "fat_arrow",
            TerminalClasses::eq => "eq",
            TerminalClasses::eqeq => "eqeq",
            TerminalClasses::neq => "neq",
            TerminalClasses::lt => "lt",
            TerminalClasses::le => "le",
            TerminalClasses::gt => "gt",
            TerminalClasses::ge => "ge",
            TerminalClasses::plus => "plus",
            TerminalClasses::minus => "minus",
            TerminalClasses::star => "star",
            TerminalClasses::slash => "slash",
            TerminalClasses::percent => "percent",
            TerminalClasses::pipe => "pipe",
            TerminalClasses::__rustylr_other_terminals => "<Others>",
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
            DslToken::Select => TerminalClasses::kw_select,
            DslToken::Distinct => TerminalClasses::kw_distinct,
            DslToken::From => TerminalClasses::kw_from,
            DslToken::Where => TerminalClasses::kw_where,
            DslToken::Join => TerminalClasses::kw_join,
            DslToken::Inner => TerminalClasses::kw_inner,
            DslToken::Left => TerminalClasses::kw_left,
            DslToken::Right => TerminalClasses::kw_right,
            DslToken::Outer => TerminalClasses::kw_outer,
            DslToken::On => TerminalClasses::kw_on,
            DslToken::Group => TerminalClasses::kw_group,
            DslToken::By => TerminalClasses::kw_by,
            DslToken::Having => TerminalClasses::kw_having,
            DslToken::Order => TerminalClasses::kw_order,
            DslToken::Asc => TerminalClasses::kw_asc,
            DslToken::Desc => TerminalClasses::kw_desc,
            DslToken::Limit => TerminalClasses::kw_limit,
            DslToken::Offset => TerminalClasses::kw_offset,
            DslToken::As => TerminalClasses::kw_as,
            DslToken::Insert => TerminalClasses::kw_insert,
            DslToken::Into => TerminalClasses::kw_into,
            DslToken::Values => TerminalClasses::kw_values,
            DslToken::Update => TerminalClasses::kw_update,
            DslToken::Set => TerminalClasses::kw_set,
            DslToken::Delete => TerminalClasses::kw_delete,
            DslToken::Create => TerminalClasses::kw_create,
            DslToken::Table => TerminalClasses::kw_table,
            DslToken::Index => TerminalClasses::kw_index,
            DslToken::Unique => TerminalClasses::kw_unique,
            DslToken::Primary => TerminalClasses::kw_primary,
            DslToken::Key => TerminalClasses::kw_key,
            DslToken::Not => TerminalClasses::kw_not,
            DslToken::Null => TerminalClasses::kw_null,
            DslToken::Default => TerminalClasses::kw_default,
            DslToken::And => TerminalClasses::kw_and,
            DslToken::Or => TerminalClasses::kw_or,
            DslToken::In => TerminalClasses::kw_in,
            DslToken::Is => TerminalClasses::kw_is,
            DslToken::Case => TerminalClasses::kw_case,
            DslToken::When => TerminalClasses::kw_when,
            DslToken::Then => TerminalClasses::kw_then,
            DslToken::Else => TerminalClasses::kw_else,
            DslToken::End => TerminalClasses::kw_end,
            DslToken::Fn => TerminalClasses::kw_fn,
            DslToken::Struct => TerminalClasses::kw_struct,
            DslToken::Enum => TerminalClasses::kw_enum,
            DslToken::Let => TerminalClasses::kw_let,
            DslToken::Mut => TerminalClasses::kw_mut,
            DslToken::If => TerminalClasses::kw_if,
            DslToken::While => TerminalClasses::kw_while,
            DslToken::For => TerminalClasses::kw_for,
            DslToken::Return => TerminalClasses::kw_return,
            DslToken::Match => TerminalClasses::kw_match,
            DslToken::True => TerminalClasses::kw_true,
            DslToken::False => TerminalClasses::kw_false,
            DslToken::Ident(_) => TerminalClasses::ident,
            DslToken::Int(_) => TerminalClasses::int_lit,
            DslToken::Str(_) => TerminalClasses::str_lit,
            DslToken::LParen => TerminalClasses::lparen,
            DslToken::RParen => TerminalClasses::rparen,
            DslToken::LBrace => TerminalClasses::lbrace,
            DslToken::RBrace => TerminalClasses::rbrace,
            DslToken::LBracket => TerminalClasses::lbracket,
            DslToken::RBracket => TerminalClasses::rbracket,
            DslToken::Comma => TerminalClasses::comma,
            DslToken::Semi => TerminalClasses::semi,
            DslToken::Colon => TerminalClasses::colon,
            DslToken::Dot => TerminalClasses::dot,
            DslToken::Arrow => TerminalClasses::arrow,
            DslToken::FatArrow => TerminalClasses::fat_arrow,
            DslToken::Eq => TerminalClasses::eq,
            DslToken::EqEq => TerminalClasses::eqeq,
            DslToken::Neq => TerminalClasses::neq,
            DslToken::Lt => TerminalClasses::lt,
            DslToken::Le => TerminalClasses::le,
            DslToken::Gt => TerminalClasses::gt,
            DslToken::Ge => TerminalClasses::ge,
            DslToken::Plus => TerminalClasses::plus,
            DslToken::Minus => TerminalClasses::minus,
            DslToken::Star => TerminalClasses::star,
            DslToken::Slash => TerminalClasses::slash,
            DslToken::Percent => TerminalClasses::percent,
            DslToken::Pipe => TerminalClasses::pipe,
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
impl ::core::fmt::Display for TerminalClasses {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for TerminalClasses {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::terminalclass::TerminalClass;
        write!(f, "{}", self.as_str())
    }
}
/// An enum that represents non-terminal symbols
#[allow(non_camel_case_types, dead_code)]
#[derive(
    Clone,
    Copy,
    ::core::hash::Hash,
    ::core::cmp::PartialEq,
    ::core::cmp::Eq,
    ::core::cmp::PartialOrd,
    ::core::cmp::Ord
)]
#[repr(usize)]
pub enum NonTerminals {
    Script,
    TopItem,
    SelectStmt,
    ProjItem,
    FromClause,
    TableRef,
    JoinClause,
    JoinKind,
    WhereClause,
    GroupClause,
    HavingClause,
    OrderClause,
    OrderItem,
    OrderDir,
    LimitClause,
    InsertStmt,
    ValueRow,
    UpdateStmt,
    AssignItem,
    DeleteStmt,
    CreateTableStmt,
    ColDef,
    ColConstraint,
    CreateIndexStmt,
    FnDecl,
    FnParam,
    StructDecl,
    StructField,
    EnumDecl,
    EnumVariant,
    TypeExpr,
    Block,
    Stmt,
    MatchArm,
    Pattern,
    Expr,
    WhenBranch,
    PostfixExpr,
    Atom,
    _TopItemPlusInner39,
    _TopItemPlus40,
    _kw_distinctQuestion41,
    _ProjItemSepPlusInner42,
    _ProjItemSepPlus43,
    _FromClauseQuestion44,
    _WhereClauseQuestion45,
    _GroupClauseQuestion46,
    _HavingClauseQuestion47,
    _OrderClauseQuestion48,
    _LimitClauseQuestion49,
    _Group50,
    __Group50Question51,
    _JoinClausePlusInner52,
    _JoinClauseStar53,
    _ExprSepPlusInner54,
    _ExprSepPlus55,
    _OrderItemSepPlusInner56,
    _OrderItemSepPlus57,
    _OrderDirQuestion58,
    _Group59,
    __Group59Question60,
    _identSepPlusInner61,
    _identSepPlus62,
    _Group63,
    __Group63Question64,
    _ValueRowSepPlusInner65,
    _ValueRowSepPlus66,
    _AssignItemSepPlusInner67,
    _AssignItemSepPlus68,
    _ColDefSepPlusInner69,
    _ColDefSepPlus70,
    _ColConstraintPlusInner71,
    _ColConstraintStar72,
    _kw_uniqueQuestion73,
    _FnParamSepPlusInner74,
    _FnParamSepStar75,
    _Group76,
    __Group76Question77,
    _kw_mutQuestion78,
    _StructFieldSepPlusInner79,
    _StructFieldSepStar80,
    _EnumVariantSepPlusInner81,
    _EnumVariantSepPlus82,
    _TypeExprSepPlusInner83,
    _TypeExprSepPlus84,
    _Group85,
    __Group85Question86,
    _StmtPlusInner87,
    _StmtStar88,
    _Group89,
    __Group89Question90,
    _Group91,
    __Group91Question92,
    _MatchArmSepPlusInner93,
    _MatchArmSepPlus94,
    _ExprQuestion95,
    _kw_notQuestion96,
    _WhenBranchPlusInner97,
    _WhenBranchPlus98,
    _Group99,
    __Group99Question100,
    _ExprSepStar101,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub const fn from_usize(value: usize) -> Self {
        assert!(value < 103usize, "Non-terminal index out of bounds");
        unsafe { ::core::mem::transmute(value as usize) }
    }
}
impl ::core::fmt::Display for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::core::fmt::Debug for NonTerminals {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        use ::rusty_lr::parser::nonterminal::NonTerminal;
        write!(f, "{}", self.as_str())
    }
}
impl ::rusty_lr::parser::nonterminal::NonTerminal for NonTerminals {
    fn as_str(&self) -> &'static str {
        match self {
            NonTerminals::Script => "Script",
            NonTerminals::TopItem => "TopItem",
            NonTerminals::SelectStmt => "SelectStmt",
            NonTerminals::ProjItem => "ProjItem",
            NonTerminals::FromClause => "FromClause",
            NonTerminals::TableRef => "TableRef",
            NonTerminals::JoinClause => "JoinClause",
            NonTerminals::JoinKind => "JoinKind",
            NonTerminals::WhereClause => "WhereClause",
            NonTerminals::GroupClause => "GroupClause",
            NonTerminals::HavingClause => "HavingClause",
            NonTerminals::OrderClause => "OrderClause",
            NonTerminals::OrderItem => "OrderItem",
            NonTerminals::OrderDir => "OrderDir",
            NonTerminals::LimitClause => "LimitClause",
            NonTerminals::InsertStmt => "InsertStmt",
            NonTerminals::ValueRow => "ValueRow",
            NonTerminals::UpdateStmt => "UpdateStmt",
            NonTerminals::AssignItem => "AssignItem",
            NonTerminals::DeleteStmt => "DeleteStmt",
            NonTerminals::CreateTableStmt => "CreateTableStmt",
            NonTerminals::ColDef => "ColDef",
            NonTerminals::ColConstraint => "ColConstraint",
            NonTerminals::CreateIndexStmt => "CreateIndexStmt",
            NonTerminals::FnDecl => "FnDecl",
            NonTerminals::FnParam => "FnParam",
            NonTerminals::StructDecl => "StructDecl",
            NonTerminals::StructField => "StructField",
            NonTerminals::EnumDecl => "EnumDecl",
            NonTerminals::EnumVariant => "EnumVariant",
            NonTerminals::TypeExpr => "TypeExpr",
            NonTerminals::Block => "Block",
            NonTerminals::Stmt => "Stmt",
            NonTerminals::MatchArm => "MatchArm",
            NonTerminals::Pattern => "Pattern",
            NonTerminals::Expr => "Expr",
            NonTerminals::WhenBranch => "WhenBranch",
            NonTerminals::PostfixExpr => "PostfixExpr",
            NonTerminals::Atom => "Atom",
            NonTerminals::_TopItemPlusInner39 => "TopItem+",
            NonTerminals::_TopItemPlus40 => "TopItem+",
            NonTerminals::_kw_distinctQuestion41 => "kw_distinct?",
            NonTerminals::_ProjItemSepPlusInner42 => "$sep(ProjItem, comma, +)",
            NonTerminals::_ProjItemSepPlus43 => "$sep(ProjItem, comma, +)",
            NonTerminals::_FromClauseQuestion44 => "FromClause?",
            NonTerminals::_WhereClauseQuestion45 => "WhereClause?",
            NonTerminals::_GroupClauseQuestion46 => "GroupClause?",
            NonTerminals::_HavingClauseQuestion47 => "HavingClause?",
            NonTerminals::_OrderClauseQuestion48 => "OrderClause?",
            NonTerminals::_LimitClauseQuestion49 => "LimitClause?",
            NonTerminals::_Group50 => "(kw_as, ident)",
            NonTerminals::__Group50Question51 => "(kw_as, ident)?",
            NonTerminals::_JoinClausePlusInner52 => "JoinClause+",
            NonTerminals::_JoinClauseStar53 => "JoinClause*",
            NonTerminals::_ExprSepPlusInner54 => "$sep(Expr, comma, +)",
            NonTerminals::_ExprSepPlus55 => "$sep(Expr, comma, +)",
            NonTerminals::_OrderItemSepPlusInner56 => "$sep(OrderItem, comma, +)",
            NonTerminals::_OrderItemSepPlus57 => "$sep(OrderItem, comma, +)",
            NonTerminals::_OrderDirQuestion58 => "OrderDir?",
            NonTerminals::_Group59 => "(kw_offset, int_lit)",
            NonTerminals::__Group59Question60 => "(kw_offset, int_lit)?",
            NonTerminals::_identSepPlusInner61 => "$sep(ident, comma, +)",
            NonTerminals::_identSepPlus62 => "$sep(ident, comma, +)",
            NonTerminals::_Group63 => "(lparen, $sep(ident, comma, +), rparen)",
            NonTerminals::__Group63Question64 => {
                "(lparen, $sep(ident, comma, +), rparen)?"
            }
            NonTerminals::_ValueRowSepPlusInner65 => "$sep(ValueRow, comma, +)",
            NonTerminals::_ValueRowSepPlus66 => "$sep(ValueRow, comma, +)",
            NonTerminals::_AssignItemSepPlusInner67 => "$sep(AssignItem, comma, +)",
            NonTerminals::_AssignItemSepPlus68 => "$sep(AssignItem, comma, +)",
            NonTerminals::_ColDefSepPlusInner69 => "$sep(ColDef, comma, +)",
            NonTerminals::_ColDefSepPlus70 => "$sep(ColDef, comma, +)",
            NonTerminals::_ColConstraintPlusInner71 => "ColConstraint+",
            NonTerminals::_ColConstraintStar72 => "ColConstraint*",
            NonTerminals::_kw_uniqueQuestion73 => "kw_unique?",
            NonTerminals::_FnParamSepPlusInner74 => "$sep(FnParam, comma, +)",
            NonTerminals::_FnParamSepStar75 => "$sep(FnParam, comma, *)",
            NonTerminals::_Group76 => "(arrow, TypeExpr)",
            NonTerminals::__Group76Question77 => "(arrow, TypeExpr)?",
            NonTerminals::_kw_mutQuestion78 => "kw_mut?",
            NonTerminals::_StructFieldSepPlusInner79 => "$sep(StructField, comma, +)",
            NonTerminals::_StructFieldSepStar80 => "$sep(StructField, comma, *)",
            NonTerminals::_EnumVariantSepPlusInner81 => "$sep(EnumVariant, comma, +)",
            NonTerminals::_EnumVariantSepPlus82 => "$sep(EnumVariant, comma, +)",
            NonTerminals::_TypeExprSepPlusInner83 => "$sep(TypeExpr, comma, +)",
            NonTerminals::_TypeExprSepPlus84 => "$sep(TypeExpr, comma, +)",
            NonTerminals::_Group85 => "(lparen, $sep(TypeExpr, comma, +), rparen)",
            NonTerminals::__Group85Question86 => {
                "(lparen, $sep(TypeExpr, comma, +), rparen)?"
            }
            NonTerminals::_StmtPlusInner87 => "Stmt+",
            NonTerminals::_StmtStar88 => "Stmt*",
            NonTerminals::_Group89 => "(colon, TypeExpr)",
            NonTerminals::__Group89Question90 => "(colon, TypeExpr)?",
            NonTerminals::_Group91 => "(kw_else, Block)",
            NonTerminals::__Group91Question92 => "(kw_else, Block)?",
            NonTerminals::_MatchArmSepPlusInner93 => "$sep(MatchArm, comma, +)",
            NonTerminals::_MatchArmSepPlus94 => "$sep(MatchArm, comma, +)",
            NonTerminals::_ExprQuestion95 => "Expr?",
            NonTerminals::_kw_notQuestion96 => "kw_not?",
            NonTerminals::_WhenBranchPlusInner97 => "WhenBranch+",
            NonTerminals::_WhenBranchPlus98 => "WhenBranch+",
            NonTerminals::_Group99 => "(kw_else, Expr)",
            NonTerminals::__Group99Question100 => "(kw_else, Expr)?",
            NonTerminals::_ExprSepStar101 => "$sep(Expr, comma, *)",
            NonTerminals::Augmented => "Augmented",
        }
    }
    fn nonterm_type(&self) -> Option<::rusty_lr::parser::nonterminal::NonTerminalType> {
        match self {
            NonTerminals::Script => None,
            NonTerminals::TopItem => None,
            NonTerminals::SelectStmt => None,
            NonTerminals::ProjItem => None,
            NonTerminals::FromClause => None,
            NonTerminals::TableRef => None,
            NonTerminals::JoinClause => None,
            NonTerminals::JoinKind => None,
            NonTerminals::WhereClause => None,
            NonTerminals::GroupClause => None,
            NonTerminals::HavingClause => None,
            NonTerminals::OrderClause => None,
            NonTerminals::OrderItem => None,
            NonTerminals::OrderDir => None,
            NonTerminals::LimitClause => None,
            NonTerminals::InsertStmt => None,
            NonTerminals::ValueRow => None,
            NonTerminals::UpdateStmt => None,
            NonTerminals::AssignItem => None,
            NonTerminals::DeleteStmt => None,
            NonTerminals::CreateTableStmt => None,
            NonTerminals::ColDef => None,
            NonTerminals::ColConstraint => None,
            NonTerminals::CreateIndexStmt => None,
            NonTerminals::FnDecl => None,
            NonTerminals::FnParam => None,
            NonTerminals::StructDecl => None,
            NonTerminals::StructField => None,
            NonTerminals::EnumDecl => None,
            NonTerminals::EnumVariant => None,
            NonTerminals::TypeExpr => None,
            NonTerminals::Block => None,
            NonTerminals::Stmt => None,
            NonTerminals::MatchArm => None,
            NonTerminals::Pattern => None,
            NonTerminals::Expr => None,
            NonTerminals::WhenBranch => None,
            NonTerminals::PostfixExpr => None,
            NonTerminals::Atom => None,
            NonTerminals::_TopItemPlusInner39 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TopItemPlus40 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_kw_distinctQuestion41 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ProjItemSepPlusInner42 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ProjItemSepPlus43 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_FromClauseQuestion44 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhereClauseQuestion45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_GroupClauseQuestion46 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_HavingClauseQuestion47 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_OrderClauseQuestion48 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_LimitClauseQuestion49 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group50 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group50Question51 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_JoinClausePlusInner52 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_JoinClauseStar53 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_ExprSepPlusInner54 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ExprSepPlus55 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_OrderItemSepPlusInner56 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OrderItemSepPlus57 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_OrderDirQuestion58 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group59 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group59Question60 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_identSepPlusInner61 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_identSepPlus62 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group63 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group63Question64 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ValueRowSepPlusInner65 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ValueRowSepPlus66 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_AssignItemSepPlusInner67 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_AssignItemSepPlus68 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ColDefSepPlusInner69 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColDefSepPlus70 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ColConstraintPlusInner71 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColConstraintStar72 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_kw_uniqueQuestion73 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_FnParamSepPlusInner74 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_FnParamSepStar75 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group76 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group76Question77 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_mutQuestion78 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StructFieldSepPlusInner79 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StructFieldSepStar80 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_EnumVariantSepPlusInner81 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_EnumVariantSepPlus82 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_TypeExprSepPlusInner83 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TypeExprSepPlus84 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group85 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group85Question86 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StmtPlusInner87 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtStar88 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group89 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group89Question90 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group91 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group91Question92 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_MatchArmSepPlusInner93 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_MatchArmSepPlus94 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_ExprQuestion95 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_notQuestion96 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhenBranchPlusInner97 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_WhenBranchPlus98 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Plus)
            }
            NonTerminals::_Group99 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group99Question100 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprSepStar101 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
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
const __RUSTYLR_COUNT_61: ::core::primitive::bool = {
    #[allow(unused_imports)]
    use ::rusty_lr::parser::semantic_value::count::{Fallback as _, InferOutput as _};
    const fn __rustylr_borrows<
        __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
    >() -> ::core::primitive::bool {
        true
            && ::rusty_lr::parser::semantic_value::count::borrows::<
                ::rusty_lr::__prelude::Vec<DslToken, __RustyLRAllocator>,
                _,
            >(|__xs, __go, __never| {
                let mut __out = ::core::option::Option::None;
                if __go {
                    __out = ::core::option::Option::Some(|| {
                        ::rusty_lr::parser::semantic_value::count::QueryResult(
                                __xs.len(),
                                0usize,
                            )
                            .__rustylr_hint()
                    });
                    let _ = &__out;
                    match __never {}
                }
                __out
            })
    }
    ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY
        && __rustylr_borrows::<::rusty_lr::__prelude::Global>()
};
/// enum for each non-terminal and terminal symbol, that actually hold data
#[rustfmt::skip]
#[allow(unused_braces, unused_parens, non_snake_case, non_camel_case_types)]
#[doc(hidden)]
#[derive(Clone)]
pub enum __RustyLRData<
    __RustyLRAllocator,
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
    __RustyLRData5,
> {
    __Allocator(
        ::core::convert::Infallible,
        ::core::marker::PhantomData<__RustyLRAllocator>,
    ),
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    __variant5(__RustyLRData5),
    Empty,
}
#[doc(hidden)]
pub type __Data<__RustyLRAllocator> = __RustyLRData<
    __RustyLRAllocator,
    DslToken,
    u64,
    Option<DslToken>,
    Option<u64>,
    <::rusty_lr::parser::semantic_value::count::Select<
        __RUSTYLR_COUNT_61,
    > as ::rusty_lr::parser::semantic_value::count::Storage<
        DslToken,
        __RustyLRAllocator,
    >>::List,
    Option<
        <::rusty_lr::parser::semantic_value::count::Select<
            __RUSTYLR_COUNT_61,
        > as ::rusty_lr::parser::semantic_value::count::Storage<
            DslToken,
            __RustyLRAllocator,
        >>::List,
    >,
>;
pub type Data = __Data<::rusty_lr::__prelude::Global>;
impl<__RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy> ::core::fmt::Debug
for __Data<__RustyLRAllocator> {
    fn fmt(&self, f: &mut ::core::fmt::Formatter<'_>) -> ::core::fmt::Result {
        match self {
            Self::__Allocator(never, _) => match *never {}
            Self::__terminals(..) => f.write_str(stringify!(__terminals)),
            Self::__variant1(..) => f.write_str(stringify!(__variant1)),
            Self::__variant2(..) => f.write_str(stringify!(__variant2)),
            Self::__variant3(..) => f.write_str(stringify!(__variant3)),
            Self::__variant4(..) => f.write_str(stringify!(__variant4)),
            Self::__variant5(..) => f.write_str(stringify!(__variant5)),
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ScriptExtracter;
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::StartExtractor<__Data<__RustyLRAllocator>>
for ScriptExtracter {
    type StartType = u64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: __Data<__RustyLRAllocator>) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            __Data::<__RustyLRAllocator>::__variant1(val) => Some(val),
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
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> __Data<__RustyLRAllocator> {
    #[allow(dead_code)]
    fn __check_action_0(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut items = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                items
                    .into_iter()
                    .fold(0u64, |acc, v| acc.wrapping_mul(31).wrapping_add(v))
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_10(
        __input_0: Option<DslToken>,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __input_2: Option<u64>,
        __input_3: Option<u64>,
        __input_4: Option<u64>,
        __input_5: Option<u64>,
        __input_6: Option<u64>,
        __input_7: Option<u64>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut dist = __input_0;
        let mut projs = __input_1;
        let mut from_c = __input_2;
        let mut where_c = __input_3;
        let mut group_c = __input_4;
        let mut having_c = __input_5;
        let mut order_c = __input_6;
        let mut limit_c = __input_7;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let p = projs.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (dist.is_some() as u64)
                    .wrapping_add(p)
                    .wrapping_add(from_c.unwrap_or(0))
                    .wrapping_add(where_c.unwrap_or(0))
                    .wrapping_add(group_c.unwrap_or(0))
                    .wrapping_add(having_c.unwrap_or(0))
                    .wrapping_add(order_c.unwrap_or(0))
                    .wrapping_add(limit_c.unwrap_or(0))
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_13(
        __input_0: u64,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut tbl = __input_0;
        let mut joins = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ joins.into_iter().fold(tbl, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_24(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut cols = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cols.into_iter().fold(202u64, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_26(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut items = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.into_iter().fold(404u64, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_31(
        __input_0: DslToken,
        __input_1: Option<Vec<DslToken, __RustyLRAllocator>>,
        __input_2: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut tbl = __input_0;
        let mut cols = __input_1;
        let mut rows = __input_2;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                let c = cols.map_or(0u64, |v| v.len() as u64);
                let r = rows.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64).wrapping_add(c).wrapping_add(r)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_32(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut vals = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vals.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_33(
        __input_0: DslToken,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __input_2: Option<u64>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut tbl = __input_0;
        let mut assigns = __input_1;
        let mut w = __input_2;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                let a = assigns.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
                (id as u64).wrapping_add(a).wrapping_add(w.unwrap_or(0))
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_36(
        __input_0: DslToken,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut cols = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let c = cols.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64).wrapping_add(c)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_37(
        __input_0: DslToken,
        __input_1: u64,
        __input_2: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut ty = __input_1;
        let mut cons = __input_2;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let c = cons.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64).wrapping_add(ty).wrapping_add(c)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_42(
        __input_0: Option<DslToken>,
        __input_1: DslToken,
        __input_2: DslToken,
        __input_3: Vec<DslToken, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut u = __input_0;
        let mut name = __input_1;
        let mut tbl = __input_2;
        let mut cols = __input_3;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(nid) = name else { unreachable!() };
                let DslToken::Ident(tid) = tbl else { unreachable!() };
                (u.is_some() as u64)
                    .wrapping_add(nid as u64)
                    .wrapping_add(tid as u64)
                    .wrapping_add(cols.len() as u64)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_43(
        __input_0: DslToken,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __input_2: Option<u64>,
        __input_3: u64,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut params = __input_1;
        let mut ret = __input_2;
        let mut body = __input_3;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let p = params.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64)
                    .wrapping_add(p)
                    .wrapping_add(ret.unwrap_or(0))
                    .wrapping_add(body)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_45(
        __input_0: DslToken,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut fields = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let f = fields.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64).wrapping_add(f)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_47(
        __input_0: DslToken,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut vars = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let v = vars.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
                (id as u64).wrapping_add(v)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_48(
        __input_0: DslToken,
        __input_1: Option<Vec<u64, __RustyLRAllocator>>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut name = __input_0;
        let mut payload = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let p = payload
                    .map_or(
                        0u64,
                        |vs| vs.into_iter().fold(0u64, |a, b| a.wrapping_add(b)),
                    );
                (id as u64).wrapping_add(p)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_51(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut elems = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ elems.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_52(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut stmts = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                stmts.into_iter().fold(1u64, |a, b| a.wrapping_mul(13).wrapping_add(b))
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_57(
        __input_0: u64,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut scrut = __input_0;
        let mut arms = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let a = arms.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
                scrut.wrapping_add(a)
            })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_79(
        __input_0: u64,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut e = __input_0;
        let mut items = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.into_iter().fold(e, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_80(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __input_1: Option<u64>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut whens = __input_0;
        let mut els = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ whens.into_iter().fold(els.unwrap_or(0), |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_84(
        __input_0: u64,
        __input_1: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut base = __input_0;
        let mut args = __input_1;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ args.into_iter().fold(base, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[allow(dead_code)]
    fn __check_action_91(
        __input_0: Vec<u64, __RustyLRAllocator>,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
        allocator: __RustyLRAllocator,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        let mut elems = __input_0;
        let _ = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ elems.into_iter().fold(5u64, |a, b| a.wrapping_add(b)) })
        })()?;
        Ok(())
    }
    #[inline(always)]
    fn __take__terminals<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> DslToken {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__terminals(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant1<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> u64 {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant1(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant2<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<DslToken> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant2(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant3<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<u64> {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant3(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant4<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> <::rusty_lr::parser::semantic_value::count::Select<
        __RUSTYLR_COUNT_61,
    > as ::rusty_lr::parser::semantic_value::count::Storage<
        DslToken,
        __RustyLRAllocator,
    >>::List {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant4(value) = slot else { unreachable!() };
        value
    }
    #[inline(always)]
    fn __take__variant5<const KEEP: bool>(
        stack: &mut ::rusty_lr::__prelude::Vec<Self, __RustyLRAllocator>,
    ) -> Option<
        <::rusty_lr::parser::semantic_value::count::Select<
            __RUSTYLR_COUNT_61,
        > as ::rusty_lr::parser::semantic_value::count::Storage<
            DslToken,
            __RustyLRAllocator,
        >>::List,
    > {
        let slot = if KEEP {
            ::core::mem::replace(stack.last_mut().unwrap(), Self::Empty)
        } else {
            stack.pop().unwrap()
        };
        let Self::__variant5(value) = slot else { unreachable!() };
        value
    }
    ///Script -> TopItem+
    #[inline]
    fn reduce_Script_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut items = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> SelectStmt semi
    #[inline]
    fn reduce_TopItem_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut q = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ q.wrapping_add(11) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> InsertStmt semi
    #[inline]
    fn reduce_TopItem_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ins = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ ins.wrapping_add(13) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> UpdateStmt semi
    #[inline]
    fn reduce_TopItem_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut upd = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ upd.wrapping_add(17) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> DeleteStmt semi
    #[inline]
    fn reduce_TopItem_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut del = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ del.wrapping_add(19) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> CreateTableStmt semi
    #[inline]
    fn reduce_TopItem_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ddl = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ ddl.wrapping_add(23) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> CreateIndexStmt semi
    #[inline]
    fn reduce_TopItem_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut idx = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ idx.wrapping_add(29) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> FnDecl
    #[inline]
    fn reduce_TopItem_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut f = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ f.wrapping_add(31) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> StructDecl
    #[inline]
    fn reduce_TopItem_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut s = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ s.wrapping_add(37) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem -> EnumDecl
    #[inline]
    fn reduce_TopItem_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(41) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///SelectStmt -> kw_select kw_distinct? $sep(ProjItem, comma, +) FromClause? WhereClause? GroupClause? HavingClause? OrderClause? LimitClause?
    #[inline]
    fn reduce_SelectStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 9);
        }
        let mut limit_c = Self::__take__variant3::<false>(__data_stack);
        let mut order_c = Self::__take__variant3::<false>(__data_stack);
        let mut having_c = Self::__take__variant3::<false>(__data_stack);
        let mut group_c = Self::__take__variant3::<false>(__data_stack);
        let mut where_c = Self::__take__variant3::<false>(__data_stack);
        let mut from_c = Self::__take__variant3::<false>(__data_stack);
        let mut projs = Self::__take__variant1::<false>(__data_stack);
        let mut dist = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let p = { projs.wrapping_add(0u64) };
                (dist.is_some() as u64)
                    .wrapping_add(p)
                    .wrapping_add(from_c.unwrap_or(0))
                    .wrapping_add(where_c.unwrap_or(0))
                    .wrapping_add(group_c.unwrap_or(0))
                    .wrapping_add(having_c.unwrap_or(0))
                    .wrapping_add(order_c.unwrap_or(0))
                    .wrapping_add(limit_c.unwrap_or(0))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ProjItem -> star
    #[inline]
    fn reduce_ProjItem_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 1 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ProjItem -> Expr (kw_as, ident)?
    #[inline]
    fn reduce_ProjItem_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut alias = Self::__take__variant2::<false>(__data_stack);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let a = match alias {
                    Some(DslToken::Ident(id)) => id as u64,
                    _ => 0,
                };
                e.wrapping_add(a)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///FromClause -> kw_from TableRef JoinClause*
    #[inline]
    fn reduce_FromClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut joins = Self::__take__variant1::<false>(__data_stack);
        let mut tbl = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ joins.wrapping_add(tbl) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TableRef -> ident (kw_as, ident)?
    #[inline]
    fn reduce_TableRef_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut alias = Self::__take__variant2::<false>(__data_stack);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let a = match alias {
                    Some(DslToken::Ident(aid)) => aid as u64,
                    _ => 0,
                };
                (id as u64).wrapping_add(a)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TableRef -> lparen SelectStmt rparen kw_as ident
    #[inline]
    fn reduce_TableRef_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        let mut alias = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut sub = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(aid) = alias else { unreachable!() };
                sub.wrapping_add(aid as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinClause -> JoinKind TableRef kw_on Expr
    #[inline]
    fn reduce_JoinClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut tbl = Self::__take__variant1::<false>(__data_stack);
        let mut kind = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ kind.wrapping_add(tbl).wrapping_add(cond) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_join
    #[inline]
    fn reduce_JoinKind_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 1 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_inner kw_join
    #[inline]
    fn reduce_JoinKind_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 2 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_left kw_join
    #[inline]
    fn reduce_JoinKind_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 3 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_left kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 4 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_right kw_join
    #[inline]
    fn reduce_JoinKind_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 5 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///JoinKind -> kw_right kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 6 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///WhereClause -> kw_where Expr
    #[inline]
    fn reduce_WhereClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cond.wrapping_add(101) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///GroupClause -> kw_group kw_by $sep(Expr, comma, +)
    #[inline]
    fn reduce_GroupClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut cols = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cols.wrapping_add(202u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///HavingClause -> kw_having Expr
    #[inline]
    fn reduce_HavingClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cond.wrapping_add(303) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///OrderClause -> kw_order kw_by $sep(OrderItem, comma, +)
    #[inline]
    fn reduce_OrderClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut items = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.wrapping_add(404u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///OrderItem -> Expr OrderDir?
    #[inline]
    fn reduce_OrderItem_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut dir = Self::__take__variant3::<false>(__data_stack);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(dir.unwrap_or(0)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///OrderDir -> kw_asc
    #[inline]
    fn reduce_OrderDir_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 1 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///OrderDir -> kw_desc
    #[inline]
    fn reduce_OrderDir_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 2 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///LimitClause -> kw_limit int_lit (kw_offset, int_lit)?
    #[inline]
    fn reduce_LimitClause_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut off = Self::__take__variant2::<false>(__data_stack);
        let mut lim = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Int(l) = lim else { unreachable!() };
                let o = match off {
                    Some(DslToken::Int(v)) => v,
                    _ => 0,
                };
                l.wrapping_add(o)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///InsertStmt -> kw_insert kw_into ident (lparen, $sep(ident, comma, +), rparen)? kw_values $sep(ValueRow, comma, +)
    #[inline]
    fn reduce_InsertStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 6);
        }
        let mut rows = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut cols = Self::__take__variant5::<false>(__data_stack);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                let c = cols.map_or(0u64, |v| v.len() as u64);
                let r = { rows.wrapping_add(0u64) };
                (id as u64).wrapping_add(c).wrapping_add(r)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ValueRow -> lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_ValueRow_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut vals = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ vals.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///UpdateStmt -> kw_update ident kw_set $sep(AssignItem, comma, +) WhereClause?
    #[inline]
    fn reduce_UpdateStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        let mut w = Self::__take__variant3::<false>(__data_stack);
        let mut assigns = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                let a = { assigns.wrapping_add(0u64) };
                (id as u64).wrapping_add(a).wrapping_add(w.unwrap_or(0))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///AssignItem -> ident eq Expr
    #[inline]
    fn reduce_AssignItem_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut col = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = col else { unreachable!() };
                (id as u64).wrapping_add(val)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///DeleteStmt -> kw_delete kw_from ident WhereClause?
    #[inline]
    fn reduce_DeleteStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut w = Self::__take__variant3::<false>(__data_stack);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                (id as u64).wrapping_add(w.unwrap_or(0))
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///CreateTableStmt -> kw_create kw_table ident lparen $sep(ColDef, comma, +) rparen
    #[inline]
    fn reduce_CreateTableStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 6);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut cols = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let c = { cols.wrapping_add(0u64) };
                (id as u64).wrapping_add(c)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ColDef -> ident TypeExpr ColConstraint*
    #[inline]
    fn reduce_ColDef_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut cons = Self::__take__variant1::<false>(__data_stack);
        let mut ty = Self::__take__variant1::<false>(__data_stack);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let c = { cons.wrapping_add(0u64) };
                (id as u64).wrapping_add(ty).wrapping_add(c)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ColConstraint -> kw_primary kw_key
    #[inline]
    fn reduce_ColConstraint_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 1 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///ColConstraint -> kw_not kw_null
    #[inline]
    fn reduce_ColConstraint_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 2 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///ColConstraint -> kw_unique
    #[inline]
    fn reduce_ColConstraint_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 3 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///ColConstraint -> kw_default Expr
    #[inline]
    fn reduce_ColConstraint_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut e = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(4) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///CreateIndexStmt -> kw_create kw_unique? kw_index ident kw_on ident lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce_CreateIndexStmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 9);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut cols = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut u = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(nid) = name else { unreachable!() };
                let DslToken::Ident(tid) = tbl else { unreachable!() };
                (u.is_some() as u64)
                    .wrapping_add(nid as u64)
                    .wrapping_add(tid as u64)
                    .wrapping_add(cols.len() as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///FnDecl -> kw_fn ident lparen $sep(FnParam, comma, *) rparen (arrow, TypeExpr)? Block
    #[inline]
    fn reduce_FnDecl_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 7);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut ret = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut params = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let p = { params.wrapping_add(0u64) };
                (id as u64)
                    .wrapping_add(p)
                    .wrapping_add(ret.unwrap_or(0))
                    .wrapping_add(body)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///FnParam -> kw_mut? ident colon TypeExpr
    #[inline]
    fn reduce_FnParam_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut ty = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        let mut m = Self::__take__variant2::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                (m.is_some() as u64).wrapping_add(id as u64).wrapping_add(ty)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///StructDecl -> kw_struct ident lbrace $sep(StructField, comma, *) rbrace
    #[inline]
    fn reduce_StructDecl_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut fields = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let f = { fields.wrapping_add(0u64) };
                (id as u64).wrapping_add(f)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///StructField -> ident colon TypeExpr
    #[inline]
    fn reduce_StructField_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut ty = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                (id as u64).wrapping_add(ty)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///EnumDecl -> kw_enum ident lbrace $sep(EnumVariant, comma, +) rbrace
    #[inline]
    fn reduce_EnumDecl_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut vars = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let v = { vars.wrapping_add(0u64) };
                (id as u64).wrapping_add(v)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///EnumVariant -> ident (lparen, $sep(TypeExpr, comma, +), rparen)?
    #[inline]
    fn reduce_EnumVariant_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut payload = Self::__take__variant3::<false>(__data_stack);
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                let p = payload.map_or(0u64, |vs| { vs.wrapping_add(0u64) });
                (id as u64).wrapping_add(p)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TypeExpr -> ident
    #[inline]
    fn reduce_TypeExpr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                id as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TypeExpr -> lbracket TypeExpr semi int_lit rbracket
    #[inline]
    fn reduce_TypeExpr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut len = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut inner = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Int(n) = len else { unreachable!() };
                inner.wrapping_add(n)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TypeExpr -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce_TypeExpr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut elems = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ elems.wrapping_add(0u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut stmts = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ stmts })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_let kw_mut? ident (colon, TypeExpr)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 7);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut ty = Self::__take__variant3::<false>(__data_stack);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        let mut m = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                (m.is_some() as u64)
                    .wrapping_add(id as u64)
                    .wrapping_add(ty.unwrap_or(0))
                    .wrapping_add(val)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut else_b = Self::__take__variant3::<false>(__data_stack);
        let mut then_b = Self::__take__variant1::<false>(__data_stack);
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cond.wrapping_add(then_b).wrapping_add(else_b.unwrap_or(0)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_while Expr Block
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ cond.wrapping_add(body).wrapping_add(19) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_for ident kw_in Expr Block
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut iter = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut var = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = var else { unreachable!() };
                (id as u64).wrapping_add(iter).wrapping_add(body)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_match Expr lbrace $sep(MatchArm, comma, +) rbrace
    #[inline]
    fn reduce_Stmt_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut arms = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut scrut = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let a = { arms.wrapping_add(0u64) };
                scrut.wrapping_add(a)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn reduce_Stmt_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut val = Self::__take__variant3::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ val.unwrap_or(0).wrapping_add(47) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(7) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///MatchArm -> Pattern fat_arrow Expr
    #[inline]
    fn reduce_MatchArm_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut pat = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ pat.wrapping_add(body) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Pattern -> ident
    #[inline]
    fn reduce_Pattern_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                id as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Pattern -> int_lit
    #[inline]
    fn reduce_Pattern_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut n = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Int(v) = n else { unreachable!() };
                v
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Pattern -> Pattern pipe Pattern
    #[inline]
    fn reduce_Pattern_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut p2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut p1 = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ p1.wrapping_add(p2) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr kw_or Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(1) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr kw_and Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(2) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr eqeq Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(3) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr neq Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(4) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr lt Expr
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(5) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr le Expr
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(6) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr gt Expr
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(7) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr ge Expr
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b).wrapping_add(8) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_8(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_add(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_9(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_sub(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_10(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ a.wrapping_mul(b) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_11(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ if b == 0 { a } else { a / b } })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr percent Expr
    #[inline]
    fn reduce_Expr_12(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut a = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ if b == 0 { a } else { a % b } })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> kw_not Expr
    #[inline]
    fn reduce_Expr_13(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ !e })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///Expr -> Expr kw_is kw_not? kw_null
    #[inline]
    fn reduce_Expr_14(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut n = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ e.wrapping_add(n.is_some() as u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> Expr kw_in lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_Expr_15(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 5);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut items = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 2);
        let mut e = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ items.wrapping_add(e) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Expr -> kw_case WhenBranch+ (kw_else, Expr)? kw_end
    #[inline]
    fn reduce_Expr_16(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut els = Self::__take__variant3::<false>(__data_stack);
        let mut whens = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ whens.wrapping_add(els.unwrap_or(0)) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///WhenBranch -> kw_when Expr kw_then Expr
    #[inline]
    fn reduce_WhenBranch_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        let mut v = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut c = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ c.wrapping_add(v) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr dot ident
    #[inline]
    fn reduce_PostfixExpr_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut field = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut base = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = field else { unreachable!() };
                base.wrapping_mul(7).wrapping_add(id as u64)
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lbracket Expr rbracket
    #[inline]
    fn reduce_PostfixExpr_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut idx = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut base = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ base.wrapping_add(idx).wrapping_add(3) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_PostfixExpr_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 4);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut args = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut base = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ args.wrapping_add(base) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> ident
    #[inline]
    fn reduce_Atom_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut name = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = name else { unreachable!() };
                id as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> int_lit
    #[inline]
    fn reduce_Atom_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut n = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Int(v) = n else { unreachable!() };
                v
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> str_lit
    #[inline]
    fn reduce_Atom_2(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut s = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Str(v) = s else { unreachable!() };
                v as u64
            })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> kw_true
    #[inline]
    fn reduce_Atom_3(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 1 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> kw_false
    #[inline]
    fn reduce_Atom_4(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 0 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> kw_null
    #[inline]
    fn reduce_Atom_5(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ 2 })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> lparen Expr rparen
    #[inline]
    fn reduce_Atom_6(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut e = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = e;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Atom -> lbracket $sep(Expr, comma, *) rbracket
    #[inline]
    fn reduce_Atom_7(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut elems = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({ elems.wrapping_add(5u64) })
        })()
            .map_err(::rusty_lr::parser::Failure::Syntax)?;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem+ -> TopItem
    #[inline]
    fn reduce__TopItemPlusInner39_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(u64, u64) -> u64 = |acc, v| {
                acc.wrapping_mul(31).wrapping_add(v)
            };
            __step(0u64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///TopItem+ -> TopItem+ TopItem
    #[inline]
    fn reduce__TopItemPlusInner39_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///kw_distinct? ->
    #[inline]
    fn reduce__kw_distinctQuestion41_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///$sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +) comma ProjItem
    #[inline]
    fn reduce__ProjItemSepPlusInner42_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///FromClause? -> FromClause
    #[inline]
    fn reduce__FromClauseQuestion44_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///FromClause? ->
    #[inline]
    fn reduce__FromClauseQuestion44_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///WhereClause? -> WhereClause
    #[inline]
    fn reduce__WhereClauseQuestion45_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///WhereClause? ->
    #[inline]
    fn reduce__WhereClauseQuestion45_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///GroupClause? -> GroupClause
    #[inline]
    fn reduce__GroupClauseQuestion46_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///GroupClause? ->
    #[inline]
    fn reduce__GroupClauseQuestion46_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///HavingClause? -> HavingClause
    #[inline]
    fn reduce__HavingClauseQuestion47_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///HavingClause? ->
    #[inline]
    fn reduce__HavingClauseQuestion47_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///OrderClause? -> OrderClause
    #[inline]
    fn reduce__OrderClauseQuestion48_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///OrderClause? ->
    #[inline]
    fn reduce__OrderClauseQuestion48_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///LimitClause? -> LimitClause
    #[inline]
    fn reduce__LimitClauseQuestion49_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///LimitClause? ->
    #[inline]
    fn reduce__LimitClauseQuestion49_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///(kw_as, ident) -> kw_as ident
    #[inline]
    fn reduce__Group50_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///(kw_as, ident)? -> (kw_as, ident)
    #[inline]
    fn reduce___Group50Question51_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///(kw_as, ident)? ->
    #[inline]
    fn reduce___Group50Question51_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///JoinClause+ -> JoinClause+ JoinClause
    #[inline]
    fn reduce__JoinClausePlusInner52_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///JoinClause* ->
    #[inline]
    fn reduce__JoinClauseStar53_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlusInner54_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +) comma OrderItem
    #[inline]
    fn reduce__OrderItemSepPlusInner56_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///OrderDir? -> OrderDir
    #[inline]
    fn reduce__OrderDirQuestion58_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///OrderDir? ->
    #[inline]
    fn reduce__OrderDirQuestion58_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///(kw_offset, int_lit) -> kw_offset int_lit
    #[inline]
    fn reduce__Group59_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__terminals::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__terminals(__res);
        Ok(())
    }
    ///(kw_offset, int_lit)? -> (kw_offset, int_lit)
    #[inline]
    fn reduce___Group59Question60_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__terminals::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant2(__res);
        Ok(())
    }
    ///(kw_offset, int_lit)? ->
    #[inline]
    fn reduce___Group59Question60_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce__Group63_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut __token1 = Self::__take__variant4::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant4(__res);
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen)? -> (lparen, $sep(ident, comma, +), rparen)
    #[inline]
    fn reduce___Group63Question64_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant4::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant5(__res);
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group63Question64_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant5(__res))?;
        Ok(())
    }
    ///$sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +) comma ValueRow
    #[inline]
    fn reduce__ValueRowSepPlusInner65_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +) comma AssignItem
    #[inline]
    fn reduce__AssignItemSepPlusInner67_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(ColDef, comma, +) -> $sep(ColDef, comma, +) comma ColDef
    #[inline]
    fn reduce__ColDefSepPlusInner69_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///ColConstraint+ -> ColConstraint+ ColConstraint
    #[inline]
    fn reduce__ColConstraintPlusInner71_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///ColConstraint* ->
    #[inline]
    fn reduce__ColConstraintStar72_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///kw_unique? ->
    #[inline]
    fn reduce__kw_uniqueQuestion73_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///$sep(FnParam, comma, +) -> $sep(FnParam, comma, +) comma FnParam
    #[inline]
    fn reduce__FnParamSepPlusInner74_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(FnParam, comma, *) ->
    #[inline]
    fn reduce__FnParamSepStar75_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///(arrow, TypeExpr) -> arrow TypeExpr
    #[inline]
    fn reduce__Group76_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(arrow, TypeExpr)? -> (arrow, TypeExpr)
    #[inline]
    fn reduce___Group76Question77_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(arrow, TypeExpr)? ->
    #[inline]
    fn reduce___Group76Question77_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///kw_mut? ->
    #[inline]
    fn reduce__kw_mutQuestion78_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///$sep(StructField, comma, +) -> $sep(StructField, comma, +) comma StructField
    #[inline]
    fn reduce__StructFieldSepPlusInner79_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(StructField, comma, *) ->
    #[inline]
    fn reduce__StructFieldSepStar80_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///$sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +) comma EnumVariant
    #[inline]
    fn reduce__EnumVariantSepPlusInner81_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
    #[inline]
    fn reduce__TypeExprSepPlusInner83_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce__Group85_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? -> (lparen, $sep(TypeExpr, comma, +), rparen)
    #[inline]
    fn reduce___Group85Question86_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group85Question86_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner87_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = {
            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_mul(13).wrapping_add(b);
            __step(1u64, A)
        };
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner87_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| {
                        a.wrapping_mul(13).wrapping_add(b)
                    };
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar88_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 1u64;
        __data_stack.push_value(Self::__variant1(__res))?;
        Ok(())
    }
    ///(colon, TypeExpr) -> colon TypeExpr
    #[inline]
    fn reduce__Group89_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(colon, TypeExpr)? -> (colon, TypeExpr)
    #[inline]
    fn reduce___Group89Question90_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(colon, TypeExpr)? ->
    #[inline]
    fn reduce___Group89Question90_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///(kw_else, Block) -> kw_else Block
    #[inline]
    fn reduce__Group91_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(kw_else, Block)? -> (kw_else, Block)
    #[inline]
    fn reduce___Group91Question92_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group91Question92_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///$sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +) comma MatchArm
    #[inline]
    fn reduce__MatchArmSepPlusInner93_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(Vec::len(__data_stack) - 1);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                    __step(*__rustylr_items, __token1)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion95_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion95_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///kw_not? ->
    #[inline]
    fn reduce__kw_notQuestion96_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant2(__res))?;
        Ok(())
    }
    ///WhenBranch+ -> WhenBranch+ WhenBranch
    #[inline]
    fn reduce__WhenBranchPlusInner97_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut A = Self::__take__variant1::<false>(__data_stack);
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant1(__rustylr_items) => {
                *__rustylr_items = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(*__rustylr_items, A)
                };
            }
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///(kw_else, Expr) -> kw_else Expr
    #[inline]
    fn reduce__Group99_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(Vec::len(__location_stack) - 2);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = __token1;
        *__data_stack.last_mut().unwrap() = Self::__variant1(__res);
        Ok(())
    }
    ///(kw_else, Expr)? -> (kw_else, Expr)
    #[inline]
    fn reduce___Group99Question100_0(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(Vec::len(__data_stack) - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        let mut A = Self::__take__variant1::<true>(__data_stack);
        debug_assert!(__push_data);
        let __res = Some(A);
        *__data_stack.last_mut().unwrap() = Self::__variant3(__res);
        Ok(())
    }
    ///(kw_else, Expr)? ->
    #[inline]
    fn reduce___Group99Question100_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = None;
        __data_stack.push_value(Self::__variant3(__res))?;
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar101_1(
        __data_stack: &mut Vec<Self, __RustyLRAllocator>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        __push_data: bool,
        __rustylr_location0: &::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::parser::Failure<::rusty_lr::DefaultReduceActionError>> {
        #[cfg(debug_assertions)] {}
        let __rustylr_allocator = *__data_stack.allocator();
        debug_assert!(__push_data);
        let __res = 0u64;
        __data_stack.push_value(Self::__variant1(__res))?;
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
impl<
    __RustyLRAllocator: ::rusty_lr::__prelude::Allocator + Copy,
> ::rusty_lr::parser::semantic_value::SemanticValue for __Data<__RustyLRAllocator> {
    type Allocator = __RustyLRAllocator;
    #[inline]
    fn copy_branch(
        &self,
        _: fn(&Self) -> Self,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        #[allow(unused_imports)]
        use ::rusty_lr::parser::allocation::Ordinary as _;
        Ok(
            match self {
                Self::__terminals(__value) => {
                    Self::__terminals(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant1(__value) => {
                    Self::__variant1(
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant2(__value) => {
                    Self::__variant2(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant3(__value) => {
                    Self::__variant3(
                        match __value {
                            Some(__item) => {
                                Some(
                                    (&::rusty_lr::parser::allocation::Leaf(__item))
                                        .copy_value()?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::__variant4(__value) => {
                    Self::__variant4(
                        ::rusty_lr::parser::semantic_value::count::Repetition::<
                            DslToken,
                        >::copy(
                            __value,
                            |__item| {
                                (&::rusty_lr::parser::allocation::Leaf(__item)).copy_value()
                            },
                        )?,
                    )
                }
                Self::__variant5(__value) => {
                    Self::__variant5(
                        match __value {
                            Some(__value) => {
                                Some(
                                    ::rusty_lr::parser::semantic_value::count::Repetition::<
                                        DslToken,
                                    >::copy(
                                        __value,
                                        |__item| {
                                            (&::rusty_lr::parser::allocation::Leaf(__item)).copy_value()
                                        },
                                    )?,
                                )
                            }
                            None => None,
                        },
                    )
                }
                Self::Empty => Self::Empty,
                Self::__Allocator(never, _) => match *never {}
            },
        )
    }
    type Term = DslToken;
    type NonTerm = NonTerminals;
    type ReduceActionError = ::rusty_lr::DefaultReduceActionError;
    type Location = ::rusty_lr::DefaultLocation;
    const ELIDE_NOOP_LOCATION_STACK: bool = <::rusty_lr::DefaultLocation as ::rusty_lr::Location>::IS_NOOP;
    const MOVE_UNIT_LOCATION: bool = true;
    const HAS_SHARED_REDUCTIONS: bool = false;
    fn new_empty() -> Self {
        Self::Empty
    }
    fn new_terminal(
        term: Self::Term,
        allocator: Self::Allocator,
    ) -> ::rusty_lr::parser::allocation::AllocResult<Self> {
        Ok(Self::__terminals(term))
    }
    #[inline]
    fn reduce_action(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        location_stack: &mut Vec<::rusty_lr::DefaultLocation, __RustyLRAllocator>,
        push_data: bool,
        rule_index: usize,
        location0: &Self::Location,
    ) -> Result<(), ::rusty_lr::parser::Failure<Self::ReduceActionError>> {
        match rule_index {
            0usize => {
                Self::reduce_Script_0(data_stack, location_stack, push_data, location0)
            }
            1usize => {
                Self::reduce_TopItem_0(data_stack, location_stack, push_data, location0)
            }
            2usize => {
                Self::reduce_TopItem_1(data_stack, location_stack, push_data, location0)
            }
            3usize => {
                Self::reduce_TopItem_2(data_stack, location_stack, push_data, location0)
            }
            4usize => {
                Self::reduce_TopItem_3(data_stack, location_stack, push_data, location0)
            }
            5usize => {
                Self::reduce_TopItem_4(data_stack, location_stack, push_data, location0)
            }
            6usize => {
                Self::reduce_TopItem_5(data_stack, location_stack, push_data, location0)
            }
            7usize => {
                Self::reduce_TopItem_6(data_stack, location_stack, push_data, location0)
            }
            8usize => {
                Self::reduce_TopItem_7(data_stack, location_stack, push_data, location0)
            }
            9usize => {
                Self::reduce_TopItem_8(data_stack, location_stack, push_data, location0)
            }
            10usize => {
                Self::reduce_SelectStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_ProjItem_0(data_stack, location_stack, push_data, location0)
            }
            12usize => {
                Self::reduce_ProjItem_1(data_stack, location_stack, push_data, location0)
            }
            13usize => {
                Self::reduce_FromClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_TableRef_0(data_stack, location_stack, push_data, location0)
            }
            15usize => {
                Self::reduce_TableRef_1(data_stack, location_stack, push_data, location0)
            }
            16usize => {
                Self::reduce_JoinClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_JoinKind_0(data_stack, location_stack, push_data, location0)
            }
            18usize => {
                Self::reduce_JoinKind_1(data_stack, location_stack, push_data, location0)
            }
            19usize => {
                Self::reduce_JoinKind_2(data_stack, location_stack, push_data, location0)
            }
            20usize => {
                Self::reduce_JoinKind_3(data_stack, location_stack, push_data, location0)
            }
            21usize => {
                Self::reduce_JoinKind_4(data_stack, location_stack, push_data, location0)
            }
            22usize => {
                Self::reduce_JoinKind_5(data_stack, location_stack, push_data, location0)
            }
            23usize => {
                Self::reduce_WhereClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_GroupClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_HavingClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_OrderClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_OrderItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            28usize => {
                Self::reduce_OrderDir_0(data_stack, location_stack, push_data, location0)
            }
            29usize => {
                Self::reduce_OrderDir_1(data_stack, location_stack, push_data, location0)
            }
            30usize => {
                Self::reduce_LimitClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            31usize => {
                Self::reduce_InsertStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_ValueRow_0(data_stack, location_stack, push_data, location0)
            }
            33usize => {
                Self::reduce_UpdateStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_AssignItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_DeleteStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_CreateTableStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_ColDef_0(data_stack, location_stack, push_data, location0)
            }
            38usize => {
                Self::reduce_ColConstraint_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_ColConstraint_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_ColConstraint_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_ColConstraint_3(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_CreateIndexStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_FnDecl_0(data_stack, location_stack, push_data, location0)
            }
            44usize => {
                Self::reduce_FnParam_0(data_stack, location_stack, push_data, location0)
            }
            45usize => {
                Self::reduce_StructDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_StructField_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_EnumDecl_0(data_stack, location_stack, push_data, location0)
            }
            48usize => {
                Self::reduce_EnumVariant_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_TypeExpr_0(data_stack, location_stack, push_data, location0)
            }
            50usize => {
                Self::reduce_TypeExpr_1(data_stack, location_stack, push_data, location0)
            }
            51usize => {
                Self::reduce_TypeExpr_2(data_stack, location_stack, push_data, location0)
            }
            52usize => {
                Self::reduce_Block_0(data_stack, location_stack, push_data, location0)
            }
            53usize => {
                Self::reduce_Stmt_0(data_stack, location_stack, push_data, location0)
            }
            54usize => {
                Self::reduce_Stmt_1(data_stack, location_stack, push_data, location0)
            }
            55usize => {
                Self::reduce_Stmt_2(data_stack, location_stack, push_data, location0)
            }
            56usize => {
                Self::reduce_Stmt_3(data_stack, location_stack, push_data, location0)
            }
            57usize => {
                Self::reduce_Stmt_4(data_stack, location_stack, push_data, location0)
            }
            58usize => {
                Self::reduce_Stmt_5(data_stack, location_stack, push_data, location0)
            }
            59usize => {
                Self::reduce_Stmt_6(data_stack, location_stack, push_data, location0)
            }
            60usize => {
                Self::reduce_MatchArm_0(data_stack, location_stack, push_data, location0)
            }
            61usize => {
                Self::reduce_Pattern_0(data_stack, location_stack, push_data, location0)
            }
            62usize => {
                Self::reduce_Pattern_1(data_stack, location_stack, push_data, location0)
            }
            63usize => {
                Self::reduce_Pattern_2(data_stack, location_stack, push_data, location0)
            }
            64usize => {
                Self::reduce_Expr_0(data_stack, location_stack, push_data, location0)
            }
            65usize => {
                Self::reduce_Expr_1(data_stack, location_stack, push_data, location0)
            }
            66usize => {
                Self::reduce_Expr_2(data_stack, location_stack, push_data, location0)
            }
            67usize => {
                Self::reduce_Expr_3(data_stack, location_stack, push_data, location0)
            }
            68usize => {
                Self::reduce_Expr_4(data_stack, location_stack, push_data, location0)
            }
            69usize => {
                Self::reduce_Expr_5(data_stack, location_stack, push_data, location0)
            }
            70usize => {
                Self::reduce_Expr_6(data_stack, location_stack, push_data, location0)
            }
            71usize => {
                Self::reduce_Expr_7(data_stack, location_stack, push_data, location0)
            }
            72usize => {
                Self::reduce_Expr_8(data_stack, location_stack, push_data, location0)
            }
            73usize => {
                Self::reduce_Expr_9(data_stack, location_stack, push_data, location0)
            }
            74usize => {
                Self::reduce_Expr_10(data_stack, location_stack, push_data, location0)
            }
            75usize => {
                Self::reduce_Expr_11(data_stack, location_stack, push_data, location0)
            }
            76usize => {
                Self::reduce_Expr_12(data_stack, location_stack, push_data, location0)
            }
            77usize => {
                Self::reduce_Expr_13(data_stack, location_stack, push_data, location0)
            }
            78usize => {
                Self::reduce_Expr_14(data_stack, location_stack, push_data, location0)
            }
            79usize => {
                Self::reduce_Expr_15(data_stack, location_stack, push_data, location0)
            }
            80usize => {
                Self::reduce_Expr_16(data_stack, location_stack, push_data, location0)
            }
            82usize => {
                Self::reduce_WhenBranch_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_PostfixExpr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_PostfixExpr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_PostfixExpr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Atom_0(data_stack, location_stack, push_data, location0)
            }
            88usize => {
                Self::reduce_Atom_1(data_stack, location_stack, push_data, location0)
            }
            89usize => {
                Self::reduce_Atom_2(data_stack, location_stack, push_data, location0)
            }
            90usize => {
                Self::reduce_Atom_3(data_stack, location_stack, push_data, location0)
            }
            91usize => {
                Self::reduce_Atom_4(data_stack, location_stack, push_data, location0)
            }
            92usize => {
                Self::reduce_Atom_5(data_stack, location_stack, push_data, location0)
            }
            93usize => {
                Self::reduce_Atom_6(data_stack, location_stack, push_data, location0)
            }
            94usize => {
                Self::reduce_Atom_7(data_stack, location_stack, push_data, location0)
            }
            95usize => {
                Self::reduce__TopItemPlusInner39_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce__TopItemPlusInner39_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce__kw_distinctQuestion41_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce__ProjItemSepPlusInner42_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce__FromClauseQuestion44_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__FromClauseQuestion44_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce__WhereClauseQuestion45_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__WhereClauseQuestion45_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__GroupClauseQuestion46_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__GroupClauseQuestion46_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__HavingClauseQuestion47_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__HavingClauseQuestion47_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__OrderClauseQuestion48_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__OrderClauseQuestion48_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__LimitClauseQuestion49_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__LimitClauseQuestion49_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__Group50_0(data_stack, location_stack, push_data, location0)
            }
            116usize => {
                Self::reduce___Group50Question51_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce___Group50Question51_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__JoinClausePlusInner52_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__JoinClauseStar53_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce__ExprSepPlusInner54_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            126usize => {
                Self::reduce__OrderItemSepPlusInner56_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            128usize => {
                Self::reduce__OrderDirQuestion58_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            129usize => {
                Self::reduce__OrderDirQuestion58_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce__Group59_0(data_stack, location_stack, push_data, location0)
            }
            131usize => {
                Self::reduce___Group59Question60_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            132usize => {
                Self::reduce___Group59Question60_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            136usize => {
                Self::reduce__Group63_0(data_stack, location_stack, push_data, location0)
            }
            137usize => {
                Self::reduce___Group63Question64_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            138usize => {
                Self::reduce___Group63Question64_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            140usize => {
                Self::reduce__ValueRowSepPlusInner65_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            143usize => {
                Self::reduce__AssignItemSepPlusInner67_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            146usize => {
                Self::reduce__ColDefSepPlusInner69_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            149usize => {
                Self::reduce__ColConstraintPlusInner71_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            151usize => {
                Self::reduce__ColConstraintStar72_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            153usize => {
                Self::reduce__kw_uniqueQuestion73_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            155usize => {
                Self::reduce__FnParamSepPlusInner74_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            157usize => {
                Self::reduce__FnParamSepStar75_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            158usize => {
                Self::reduce__Group76_0(data_stack, location_stack, push_data, location0)
            }
            159usize => {
                Self::reduce___Group76Question77_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            160usize => {
                Self::reduce___Group76Question77_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            162usize => {
                Self::reduce__kw_mutQuestion78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            164usize => {
                Self::reduce__StructFieldSepPlusInner79_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            166usize => {
                Self::reduce__StructFieldSepStar80_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce__EnumVariantSepPlusInner81_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce__TypeExprSepPlusInner83_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce__Group85_0(data_stack, location_stack, push_data, location0)
            }
            174usize => {
                Self::reduce___Group85Question86_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce___Group85Question86_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            176usize => {
                Self::reduce__StmtPlusInner87_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            177usize => {
                Self::reduce__StmtPlusInner87_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            179usize => {
                Self::reduce__StmtStar88_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            180usize => {
                Self::reduce__Group89_0(data_stack, location_stack, push_data, location0)
            }
            181usize => {
                Self::reduce___Group89Question90_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            182usize => {
                Self::reduce___Group89Question90_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            183usize => {
                Self::reduce__Group91_0(data_stack, location_stack, push_data, location0)
            }
            184usize => {
                Self::reduce___Group91Question92_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            185usize => {
                Self::reduce___Group91Question92_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            187usize => {
                Self::reduce__MatchArmSepPlusInner93_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            189usize => {
                Self::reduce__ExprQuestion95_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            190usize => {
                Self::reduce__ExprQuestion95_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            192usize => {
                Self::reduce__kw_notQuestion96_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            194usize => {
                Self::reduce__WhenBranchPlusInner97_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            196usize => {
                Self::reduce__Group99_0(data_stack, location_stack, push_data, location0)
            }
            197usize => {
                Self::reduce___Group99Question100_0(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            198usize => {
                Self::reduce___Group99Question100_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            200usize => {
                Self::reduce__ExprSepStar101_1(
                    data_stack,
                    location_stack,
                    push_data,
                    location0,
                )
            }
            81usize | 97usize | 100usize | 102usize | 118usize | 120usize | 122usize
            | 124usize | 125usize | 127usize | 135usize | 139usize | 141usize | 142usize
            | 144usize | 145usize | 147usize | 148usize | 150usize | 154usize | 156usize
            | 163usize | 165usize | 167usize | 169usize | 170usize | 172usize | 178usize
            | 186usize | 188usize | 193usize | 195usize | 199usize => {
                if !push_data {
                    *data_stack.last_mut().unwrap() = Self::Empty;
                }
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
            95usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777311u32),
            96usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554528u32),
            100usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777316u32),
            101usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620069u32),
            118usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777334u32),
            119usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554551u32),
            122usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777338u32),
            123usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620091u32),
            125usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777341u32),
            126usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620094u32),
            139usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777355u32),
            140usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620108u32),
            142usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777358u32),
            143usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620111u32),
            145usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777361u32),
            146usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620114u32),
            148usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777364u32),
            149usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554581u32),
            154usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777370u32),
            155usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620123u32),
            163usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777379u32),
            164usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620132u32),
            167usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777383u32),
            168usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620136u32),
            170usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777386u32),
            171usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620139u32),
            176usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777392u32),
            177usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554609u32),
            186usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777402u32),
            187usize => ::rusty_lr::parser::table::FoldAction::from_packed(33620155u32),
            193usize => ::rusty_lr::parser::table::FoldAction::from_packed(16777409u32),
            194usize => ::rusty_lr::parser::table::FoldAction::from_packed(33554626u32),
            _ => ::rusty_lr::parser::table::FoldAction::None,
        }
    }
    #[inline]
    fn fold_init(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        rule_index: usize,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            95usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |acc, v| {
                        acc.wrapping_mul(31).wrapping_add(v)
                    };
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            98usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            100usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            118usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            122usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            125usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            133usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let mut __list: <::rusty_lr::parser::semantic_value::count::Select<
                        __RUSTYLR_COUNT_61,
                    > as ::rusty_lr::parser::semantic_value::count::Storage<
                        DslToken,
                        __RustyLRAllocator,
                    >>::List = <<::rusty_lr::parser::semantic_value::count::Select<
                        __RUSTYLR_COUNT_61,
                    > as ::rusty_lr::parser::semantic_value::count::Storage<
                        DslToken,
                        __RustyLRAllocator,
                    >>::List as ::rusty_lr::parser::semantic_value::Column<
                        _,
                    >>::empty_in(__rustylr_allocator);
                    (&mut __list).push_value(__elem)?;
                    __list
                };
                *slot = Self::__variant4(__res);
            }
            139usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            142usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            145usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            148usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            152usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            154usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            161usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            163usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            167usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            170usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            176usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| {
                        a.wrapping_mul(13).wrapping_add(b)
                    };
                    __step(1u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            186usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            191usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                *slot = Self::__variant2(__res);
            }
            193usize => {
                let slot = data_stack.last_mut().unwrap();
                let __elem = match ::core::mem::replace(slot, Self::Empty) {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = {
                    let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                    __step(0u64, __elem)
                };
                *slot = Self::__variant1(__res);
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
        Ok(())
    }
    #[inline]
    fn fold_append(
        data_stack: &mut Vec<Self, __RustyLRAllocator>,
        rule_index: usize,
        pop_extra: usize,
    ) -> ::rusty_lr::parser::allocation::AllocResult<()> {
        let __rustylr_allocator = *data_stack.allocator();
        match rule_index {
            96usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |acc, v| {
                                acc.wrapping_mul(31).wrapping_add(v)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            101usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            119usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            123usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            126usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            134usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant4(__vec) => __vec.push_value(__elem)?,
                    _ => unreachable!(),
                }
            }
            140usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            143usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            146usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            149usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            155usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            164usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            168usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            171usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            177usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| {
                                a.wrapping_mul(13).wrapping_add(b)
                            };
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            187usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |x, y| x.wrapping_add(y);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            194usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                if pop_extra > 0 {
                    let new_len = Vec::len(data_stack) - pop_extra;
                    data_stack.truncate(new_len);
                }
                match data_stack.last_mut().unwrap() {
                    Self::__variant1(__vec) => {
                        *__vec = {
                            let __step: fn(u64, u64) -> u64 = |a, b| a.wrapping_add(b);
                            __step(*__vec, __elem)
                        };
                    }
                    _ => unreachable!(),
                }
            }
            _ => unreachable!("Invalid fold_append rule: {}", rule_index),
        }
        Ok(())
    }
}
::rusty_lr::__rusty_lr_value_sizes! {
    Parser, __Data < __RustyLRAllocator >, (DslToken, "DslToken", false, & ["%tokentype",
    "(kw_as, ident)", "(kw_offset, int_lit)"]), (u64, "u64", false, &
    ["$sep(AssignItem, comma, +)", "$sep(ColDef, comma, +)",
    "$sep(EnumVariant, comma, +)", "$sep(Expr, comma, *)", "$sep(Expr, comma, +)",
    "$sep(FnParam, comma, *)", "$sep(FnParam, comma, +)", "$sep(MatchArm, comma, +)",
    "$sep(OrderItem, comma, +)", "$sep(ProjItem, comma, +)",
    "$sep(StructField, comma, *)", "$sep(StructField, comma, +)",
    "$sep(TypeExpr, comma, +)", "$sep(ValueRow, comma, +)", "(arrow, TypeExpr)",
    "(colon, TypeExpr)", "(kw_else, Block)", "(kw_else, Expr)",
    "(lparen, $sep(TypeExpr, comma, +), rparen)", "AssignItem", "Atom", "Block",
    "ColConstraint", "ColConstraint*", "ColConstraint+", "ColDef", "CreateIndexStmt",
    "CreateTableStmt", "DeleteStmt", "EnumDecl", "EnumVariant", "Expr", "FnDecl",
    "FnParam", "FromClause", "GroupClause", "HavingClause", "InsertStmt", "JoinClause",
    "JoinClause*", "JoinClause+", "JoinKind", "LimitClause", "MatchArm", "OrderClause",
    "OrderDir", "OrderItem", "Pattern", "PostfixExpr", "ProjItem", "Script",
    "SelectStmt", "Stmt", "Stmt*", "Stmt+", "StructDecl", "StructField", "TableRef",
    "TopItem", "TopItem+", "TypeExpr", "UpdateStmt", "ValueRow", "WhenBranch",
    "WhenBranch+", "WhereClause"]), (Option < DslToken >, "Option<DslToken>", false, &
    ["(kw_as, ident)?", "(kw_offset, int_lit)?", "kw_distinct?", "kw_mut?", "kw_not?",
    "kw_unique?"]), (Option < u64 >, "Option<u64>", false, & ["(arrow, TypeExpr)?",
    "(colon, TypeExpr)?", "(kw_else, Block)?", "(kw_else, Expr)?",
    "(lparen, $sep(TypeExpr, comma, +), rparen)?", "Expr?", "FromClause?",
    "GroupClause?", "HavingClause?", "LimitClause?", "OrderClause?", "OrderDir?",
    "WhereClause?"]), (< ::rusty_lr::parser::semantic_value::count::Select <
    __RUSTYLR_COUNT_61 > as ::rusty_lr::parser::semantic_value::count::Storage <
    DslToken, __RustyLRAllocator >> ::List,
    "<::rusty_lr::parser::semantic_value::count::Select<__RUSTYLR_COUNT_61>as::rusty_lr::parser::semantic_value::count::Storage<DslToken, $allocator>>::List",
    false, & ["$sep(ident, comma, +)", "(lparen, $sep(ident, comma, +), rparen)"]),
    (Option < < ::rusty_lr::parser::semantic_value::count::Select < __RUSTYLR_COUNT_61 >
    as ::rusty_lr::parser::semantic_value::count::Storage < DslToken, __RustyLRAllocator
    >> ::List >,
    "Option<<::rusty_lr::parser::semantic_value::count::Select<__RUSTYLR_COUNT_61>as::rusty_lr::parser::semantic_value::count::Storage<DslToken, $allocator>>::List>",
    false, & ["(lparen, $sep(ident, comma, +), rparen)?"])
}
#[allow(non_camel_case_types, dead_code)]
pub type Tables = ::rusty_lr::parser::table::StaticTables<
    TerminalClasses,
    NonTerminals,
    u16,
    ::rusty_lr::parser::table::PackedActions<u8, 87usize, 103usize>,
>;
/// A lightweight parser struct that references the static parser tables and production rules.
///
/// Since this struct only holds `'static` references to shared, read-only static parser tables,
/// it is extremely cheap to instantiate, copy, or clone, and takes very little space.
#[allow(unused_braces, unused_parens, unused_variables, non_snake_case, unused_mut)]
#[derive(Clone, Copy)]
pub struct Parser;
unsafe impl ::core::marker::Send for Parser {}
unsafe impl ::core::marker::Sync for Parser {}
#[rustfmt::skip]
impl Parser {
    const __CLASS_OFFSETS: &'static [(usize, u32)] = &[
        (85, 25558),
        (87, 25036),
        (106, 25180),
        (109, 25188),
        (111, 25196),
        (112, 25204),
        (130, 25238),
        (131, 25246),
        (132, 25254),
        (172, 25432),
        (233, 25034),
        (239, 25045),
        (263, 24788),
        (264, 24792),
        (271, 24840),
        (273, 24860),
        (274, 24884),
        (277, 24908),
        (320, 24944),
        (325, 24972),
        (326, 24980),
        (351, 25075),
        (358, 25097),
        (360, 25109),
        (361, 25125),
        (364, 25145),
        (407, 25295),
        (413, 25381),
        (438, 24771),
        (439, 24779),
        (440, 24787),
        (441, 24795),
        (442, 24803),
        (444, 24811),
        (445, 24819),
        (447, 24839),
        (448, 24863),
        (451, 24887),
        (494, 24923),
        (500, 24959),
        (525, 24771),
        (526, 24779),
        (527, 24787),
        (528, 24795),
        (529, 24803),
        (532, 24819),
        (534, 24839),
        (535, 24863),
        (538, 24887),
        (581, 24923),
        (587, 24959),
        (664, 24907),
        (667, 24911),
        (706, 24816),
        (708, 24836),
        (709, 24860),
        (712, 24884),
        (755, 24920),
        (761, 24956),
        (795, 25107),
        (796, 25123),
        (799, 25143),
        (842, 25293),
        (848, 25379),
        (883, 25123),
        (886, 25143),
        (929, 25293),
        (935, 25379),
        (973, 25140),
        (1016, 25290),
        (1022, 25376),
        (1060, 24918),
        (1103, 24954),
        (1108, 24970),
        (1109, 24990),
        (1147, 25145),
        (1190, 25295),
        (1195, 25347),
        (1196, 25381),
        (1277, 25475),
        (1283, 25513),
        (1370, 25394),
        (1456, 25337),
        (1457, 25373),
        (1544, 25398),
        (1569, 25064),
        (1630, 25346),
        (1631, 25384),
        (1718, 25402),
        (1805, 25404),
        (1886, 25283),
        (1891, 25339),
        (1942, 25207),
        (1943, 25209),
        (1945, 25211),
        (1947, 25221),
        (1973, 25305),
        (1978, 25361),
        (2066, 25406),
        (2088, 25068),
        (2107, 25182),
        (2110, 25190),
        (2112, 25198),
        (2113, 25206),
        (2131, 25240),
        (2132, 25248),
        (2133, 25256),
        (2173, 25434),
        (2234, 25285),
        (2239, 25341),
        (2262, 25070),
        (2281, 25184),
        (2284, 25192),
        (2286, 25200),
        (2287, 25208),
        (2305, 25242),
        (2306, 25250),
        (2307, 25258),
        (2347, 25436),
        (2410, 25315),
        (2413, 25341),
        (2436, 25072),
        (2455, 25186),
        (2458, 25194),
        (2460, 25202),
        (2461, 25210),
        (2479, 25244),
        (2480, 25252),
        (2481, 25260),
        (2521, 25438),
        (2584, 25315),
        (2587, 25341),
        (2638, 24505),
        (2639, 24514),
        (2641, 24523),
        (2643, 24532),
        (2669, 24541),
        (2670, 24550),
        (2671, 24559),
        (2674, 24568),
        (2675, 24577),
        (2680, 24586),
        (2697, 24642),
        (2716, 24647),
        (2719, 24652),
        (2721, 24657),
        (2722, 24662),
        (2728, 24667),
        (2729, 24672),
        (2735, 24677),
        (2738, 24682),
        (2740, 24687),
        (2741, 24692),
        (2742, 24697),
        (2743, 24702),
        (2745, 24707),
        (2746, 24712),
        (2747, 24717),
        (2748, 24722),
        (2749, 24727),
        (2750, 24732),
        (2751, 24737),
        (2752, 24742),
        (2753, 24747),
        (2754, 24752),
        (2755, 24757),
        (2758, 24762),
        (2759, 24767),
        (2782, 24772),
        (2815, 25256),
        (2816, 25260),
        (2822, 25266),
        (2830, 25300),
        (2832, 25302),
        (2833, 25304),
        (2834, 25306),
        (2835, 25308),
        (2836, 25310),
        (2837, 25312),
        (2838, 25316),
        (2839, 25320),
        (2840, 25324),
        (2841, 25328),
        (2842, 25332),
        (2845, 25386),
        (2846, 25390),
        (2932, 25331),
        (2935, 25355),
        (3027, 25044),
        (3040, 25047),
        (3047, 0),
        (3048, 570),
        (3049, 1140),
        (3050, 1710),
        (3051, 2280),
        (3052, 2850),
        (3055, 3420),
        (3057, 3990),
        (3058, 4560),
        (3059, 5130),
        (3060, 5700),
        (3061, 6270),
        (3063, 6840),
        (3073, 7410),
        (3074, 7980),
        (3076, 8550),
        (3078, 9120),
        (3079, 9690),
        (3080, 10260),
        (3081, 10830),
        (3082, 11400),
        (3084, 11970),
        (3085, 12540),
        (3086, 13110),
        (3087, 13680),
        (3104, 14535),
        (3105, 15105),
        (3106, 15675),
        (3108, 16530),
        (3109, 17100),
        (3110, 17670),
        (3116, 18525),
        (3117, 19095),
        (3118, 19665),
        (3119, 20235),
        (3120, 20805),
        (3121, 21375),
        (3122, 21945),
        (3123, 22515),
        (3124, 23085),
        (3125, 23655),
        (3126, 24225),
        (3171, 25211),
        (3173, 25213),
        (3174, 25215),
        (3221, 285),
        (3222, 855),
        (3223, 1425),
        (3224, 1995),
        (3225, 2565),
        (3226, 3135),
        (3229, 3705),
        (3231, 4275),
        (3232, 4845),
        (3233, 5415),
        (3234, 5985),
        (3235, 6555),
        (3237, 7125),
        (3247, 7695),
        (3248, 8265),
        (3250, 8835),
        (3252, 9405),
        (3253, 9975),
        (3254, 10545),
        (3255, 11115),
        (3256, 11685),
        (3258, 12255),
        (3259, 12825),
        (3260, 13395),
        (3261, 13965),
        (3277, 14250),
        (3278, 14820),
        (3279, 15390),
        (3280, 15960),
        (3281, 16245),
        (3282, 16815),
        (3283, 17385),
        (3284, 17955),
        (3286, 18240),
        (3290, 18810),
        (3291, 19380),
        (3292, 19950),
        (3293, 20520),
        (3294, 21090),
        (3295, 21660),
        (3296, 22230),
        (3297, 22800),
        (3298, 23370),
        (3299, 23940),
        (3300, 24510),
        (3308, 285),
        (3309, 855),
        (3310, 1425),
        (3311, 1995),
        (3312, 2565),
        (3313, 3135),
        (3316, 3705),
        (3318, 4275),
        (3319, 4845),
        (3320, 5415),
        (3321, 5985),
        (3322, 6555),
        (3324, 7125),
        (3334, 7695),
        (3335, 8265),
        (3337, 8835),
        (3339, 9405),
        (3340, 9975),
        (3341, 10545),
        (3342, 11115),
        (3343, 11685),
        (3345, 12255),
        (3346, 12825),
        (3347, 13395),
        (3348, 13965),
        (3364, 14250),
        (3365, 14820),
        (3366, 15390),
        (3367, 15960),
        (3368, 16245),
        (3369, 16815),
        (3370, 17385),
        (3371, 17955),
        (3373, 18240),
        (3377, 18810),
        (3378, 19380),
        (3379, 19950),
        (3380, 20520),
        (3381, 21090),
        (3382, 21660),
        (3383, 22230),
        (3384, 22800),
        (3385, 23370),
        (3386, 23940),
        (3387, 24510),
        (3393, 25057),
        (3412, 25442),
        (3415, 25445),
        (3417, 25446),
        (3418, 25447),
        (3436, 25470),
        (3437, 25471),
        (3438, 25472),
        (3478, 25559),
        (3565, 25560),
        (3598, 25222),
        (3599, 25226),
        (3605, 25232),
        (3620, 25278),
        (3621, 25282),
        (3622, 25286),
        (3623, 25290),
        (3624, 25294),
        (3625, 25298),
        (3629, 25356),
        (3646, 25432),
        (3656, 25114),
        (3657, 25122),
        (3664, 25142),
        (3666, 25156),
        (3667, 25174),
        (3670, 25198),
        (3713, 25354),
        (3718, 25416),
        (3719, 25448),
        (3743, 25116),
        (3744, 25124),
        (3751, 25144),
        (3753, 25158),
        (3754, 25176),
        (3757, 25200),
        (3800, 25356),
        (3806, 25450),
        (3831, 25083),
        (3838, 25103),
        (3840, 25117),
        (3841, 25135),
        (3844, 25159),
        (3887, 25315),
        (3893, 25409),
        (3925, 24820),
        (3927, 24840),
        (3928, 24864),
        (3931, 24892),
        (3974, 24928),
        (3980, 24964),
        (4014, 25115),
        (4015, 25133),
        (4018, 25157),
        (4061, 25313),
        (4067, 25407),
        (4102, 25133),
        (4105, 25157),
        (4148, 25313),
        (4154, 25407),
        (4192, 25154),
        (4235, 25310),
        (4241, 25404),
        (4322, 25476),
        (4328, 25514),
        (4352, 24975),
        (4353, 24981),
        (4354, 24987),
        (4355, 24993),
        (4356, 24999),
        (4357, 25005),
        (4359, 25011),
        (4360, 25017),
        (4362, 25023),
        (4363, 25029),
        (4366, 25035),
        (4409, 25048),
        (4414, 25057),
        (4415, 25063),
        (4439, 24978),
        (4440, 24984),
        (4441, 24990),
        (4442, 24996),
        (4443, 25002),
        (4444, 25008),
        (4446, 25014),
        (4447, 25020),
        (4449, 25026),
        (4450, 25032),
        (4453, 25038),
        (4496, 25051),
        (4501, 25060),
        (4502, 25068),
        (4527, 25101),
        (4528, 25105),
        (4529, 25107),
        (4530, 25109),
        (4531, 25111),
        (4534, 25121),
        (4536, 25137),
        (4537, 25157),
        (4540, 25183),
        (4583, 25339),
        (4589, 25433),
        (4614, 25103),
        (4621, 25123),
        (4623, 25139),
        (4624, 25159),
        (4627, 25185),
        (4670, 25341),
        (4676, 25435),
        (4710, 24617),
        (4711, 24623),
        (4714, 24629),
        (4757, 24635),
        (4761, 24641),
        (4762, 24647),
        (4763, 24653),
        (4797, 24886),
        (4798, 24910),
        (4801, 24938),
        (4844, 24974),
        (4850, 25010),
        (4888, 25208),
        (4931, 25364),
        (4936, 25412),
        (4937, 25458),
        (4975, 25210),
        (5018, 25366),
        (5024, 25460),
        (5062, 25167),
        (5105, 25323),
        (5110, 25369),
        (5111, 25417),
        (5192, 25476),
        (5198, 25514),
        (5279, 25477),
        (5285, 25515),
        (5453, 25300),
        (5502, 25404),
        (5589, 25405),
        (5719, 25512),
        (5720, 25527),
        (5807, 25528),
        (5832, 25423),
        (5893, 25520),
        (5894, 25536),
        (5919, 25424),
        (5981, 25537),
        (6062, 25487),
        (6067, 25512),
        (6149, 25488),
        (6205, 25443),
        (6206, 25444),
        (6208, 25445),
        (6210, 25453),
        (6236, 25509),
        (6241, 25533),
        (6323, 25510),
        (6328, 25534),
        (6378, 25408),
        (6497, 25489),
        (6502, 25513),
        (6584, 25490),
        (6672, 25478),
        (6759, 25479),
        (6841, 25005),
        (6934, 25491),
        (6937, 25512),
        (7021, 25492),
        (7108, 25491),
        (7111, 25511),
        (7195, 25492),
        (7280, 25357),
        (7285, 25401),
        (7367, 25359),
        (7456, 25487),
        (7459, 25506),
        (7543, 25488),
        (7546, 25507),
        (7600, 25489),
        (7601, 25492),
        (7607, 25497),
        (7615, 25510),
        (7617, 25513),
        (7618, 25516),
        (7619, 25519),
        (7620, 25522),
        (7621, 25525),
        (7622, 25528),
        (7623, 25531),
        (7624, 25534),
        (7625, 25537),
        (7626, 25540),
        (7627, 25543),
        (7630, 25564),
        (7631, 25570),
        (7717, 25565),
        (7813, 25514),
        (7900, 25515),
        (7948, 25451),
        (7949, 25454),
        (7955, 25459),
        (7963, 25472),
        (7965, 25475),
        (7966, 25478),
        (7967, 25481),
        (7968, 25484),
        (7969, 25487),
        (7970, 25490),
        (7971, 25493),
        (7972, 25496),
        (7973, 25499),
        (7974, 25502),
        (7975, 25505),
        (7978, 25527),
        (7979, 25532),
        (8035, 25452),
        (8036, 25455),
        (8042, 25460),
        (8050, 25473),
        (8052, 25476),
        (8053, 25479),
        (8054, 25482),
        (8055, 25485),
        (8056, 25488),
        (8057, 25491),
        (8058, 25494),
        (8059, 25497),
        (8060, 25500),
        (8061, 25503),
        (8062, 25506),
        (8065, 25528),
        (8066, 25533),
        (8152, 25511),
        (8155, 25526),
        (8239, 25512),
        (8330, 25587),
        (8384, 25415),
        (8478, 25441),
        (8480, 25442),
        (8481, 25444),
        (8567, 25443),
        (8568, 25445),
        (8655, 25424),
        (8742, 25425),
        (8846, 25386),
        (8850, 25400),
    ];
    const __ROWS: ::rusty_lr::parser::table::SerializedRows = ::rusty_lr::parser::table::SerializedRows {
        rule_names: &[
            0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 3, 3, 4, 5, 5, 6, 7, 7, 7, 7, 7, 7, 8, 9,
            10, 11, 12, 13, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 22, 22, 22, 23, 24,
            25, 26, 27, 28, 29, 30, 30, 30, 31, 32, 32, 32, 32, 32, 32, 32, 33, 34, 34,
            34, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35,
            36, 37, 37, 37, 37, 38, 38, 38, 38, 38, 38, 38, 38, 39, 39, 40, 41, 41, 42,
            42, 43, 44, 44, 45, 45, 46, 46, 47, 47, 48, 48, 49, 49, 50, 51, 51, 52, 52,
            53, 53, 54, 54, 55, 56, 56, 57, 58, 58, 59, 60, 60, 61, 61, 62, 63, 64, 64,
            65, 65, 66, 67, 67, 68, 69, 69, 70, 71, 71, 72, 72, 73, 73, 74, 74, 75, 75,
            76, 77, 77, 78, 78, 79, 79, 80, 80, 81, 81, 82, 83, 83, 84, 85, 86, 86, 87,
            87, 88, 88, 89, 90, 90, 91, 92, 92, 93, 93, 94, 95, 95, 96, 96, 97, 97, 98,
            99, 100, 100, 101, 101, 102,
        ],
        rule_lengths: &[
            1, 2, 2, 2, 2, 2, 2, 1, 1, 1, 9, 1, 2, 3, 2, 5, 4, 1, 2, 2, 3, 2, 3, 2, 3, 2,
            3, 2, 1, 1, 3, 6, 3, 5, 3, 4, 6, 3, 2, 2, 1, 2, 9, 7, 4, 5, 3, 5, 2, 1, 5, 3,
            3, 7, 4, 3, 5, 5, 3, 2, 3, 1, 1, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 3, 2,
            4, 5, 4, 1, 4, 3, 4, 4, 1, 1, 1, 1, 1, 1, 1, 3, 3, 1, 2, 1, 1, 0, 1, 3, 1, 1,
            0, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 3, 1, 1, 0,
            2, 1, 0, 1, 3, 1, 3, 1, 0, 1, 3, 1, 1, 3, 1, 1, 3, 1, 1, 2, 1, 0, 1, 0, 1, 3,
            1, 0, 2, 1, 0, 1, 0, 1, 3, 1, 0, 1, 3, 1, 1, 3, 1, 3, 1, 0, 1, 2, 1, 0, 2, 1,
            0, 2, 1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 2, 1, 2, 1, 0, 1, 0, 3,
        ],
        shift_term_data: &[
            2157871190, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 15499343,
            32799, 11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632,
            2159673401, 131130, 8945726, 15499343, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 15499343,
            32799, 11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632,
            2159673401, 131130, 8945726, 15499343, 32799, 11862048, 11108390, 11468846,
            7995440, 8355889, 25002034, 9338931, 8421428, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 11468846,
            7995440, 8355889, 25002034, 9338931, 8421428, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 32799, 11862048, 11108390, 12058677, 12091446, 2159607863,
            2159640632, 2159673401, 131130, 8945726, 32799, 11862048, 11108390, 12058677,
            12091446, 2159607863, 2159640632, 2159673401, 131130, 8945726, 32799,
            11862048, 11108390, 12058677, 12091446, 2159607863, 2159640632, 2159673401,
            131130, 8945726, 9175100, 8028194, 8323107, 12288036, 11796517, 9175100,
            8060999, 8159304, 8192073, 8224842, 8257611, 8290380, 8093773, 8126542,
            294991, 524368, 557137, 8028194, 8323107, 12288036, 11796517, 9175100,
            8060999, 8159304, 8192073, 8224842, 8257611, 8290380, 8093773, 8126542,
            294991, 524368, 557137, 8028194, 8323107, 12288036, 11796517, 9175100,
            8060999, 8159304, 8192073, 8224842, 8257611, 8290380, 8093773, 8126542,
            294991, 524368, 557137, 9175100, 2170519607, 9764922, 9568318, 2170519607,
            9764922, 9568318, 2170519607, 9764922, 9568318, 2170519607, 9764922, 9568318,
            2170519607, 9764922, 9568318, 2170519607, 9764922, 9568318, 2170519607,
            9764922, 9568318, 2170519607, 9764922, 9568318, 2170519607, 9764922, 9568318,
            2157609015, 10813498, 2157609015, 10813498, 2157609015, 10813498, 2157609015,
            10813498, 16547844, 16580613, 16646150, 16777223, 16547844, 16580613,
            16646150, 16777223, 16547844, 16580613, 16646150, 16777223, 16547844,
            16580613, 16646150, 16777223, 15564818, 2687010, 2981923, 12288036, 11796517,
            2719815, 2818120, 2850889, 2883658, 2916427, 2949196, 2752589, 2785358,
            294991, 524368, 557137, 15564818, 15564818, 3014690, 3309603, 12288036,
            11796517, 3047495, 3145800, 3178569, 3211338, 3244107, 3276876, 3080269,
            3113038, 294991, 524368, 557137, 3702787, 5472259, 7241731, 7241731,
            2156560385, 2156593153, 10321920, 21594131, 22020118, 22937624, 11698201,
            24182827, 26214444, 26476589, 10321920, 21594131, 22020118, 22937624,
            11698201, 24182827, 26214444, 26476589, 9502761, 9830402, 9863170, 23298076,
            23330845, 23396383, 7602209, 23298076, 23330845, 23396383, 7602209, 17825802,
            20381706, 4423692, 6193164, 18808846, 18841615, 4784162, 5079075, 12288036,
            11796517, 4816967, 4915272, 4948041, 4980810, 5013579, 5046348, 4849741,
            4882510, 294991, 524368, 557137, 18808846, 18841615, 6553634, 6848547,
            12288036, 11796517, 6586439, 6684744, 6717513, 6750282, 6783051, 6815820,
            6619213, 6651982, 294991, 524368, 557137, 10354688, 18743309, 21200909,
            2169536567, 2169536567, 2172682295, 2172715064, 2172682295, 2172715064,
            2172682295, 2172715064, 65575, 65575, 8912954, 8912954, 2157019191,
            2157019191, 2171797551, 2171797551, 2173730871, 2173730871, 2159116343,
            2159116343, 2171961391, 19398672, 19431441, 2169110583, 2169110583, 9797690,
            11567162, 23003162, 2171568156, 9666628, 9699394, 2159837215, 98345,
            12025898, 163874, 196643, 12288036, 11796517, 13172795, 229447, 819272,
            884809, 917578, 950347, 983116, 262221, 852046, 294991, 524368, 557137,
            12288036, 11796517, 229447, 819272, 884809, 917578, 950347, 983116, 262221,
            852046, 294991, 524368, 557137, 8814650, 163874, 12288036, 11796517, 229447,
            819272, 884809, 917578, 950347, 983116, 262221, 852046, 294991, 524368,
            557137, 12386336, 262221, 852046, 294991, 524368, 557137, 294991, 524368,
            557137, 8978490, 786494, 13893699, 327714, 1376291, 12288036, 11796517,
            1409095, 1507400, 1540169, 1572938, 1605707, 1638476, 1441869, 1474638,
            294991, 524368, 557137, 12288036, 11796517, 1409095, 1507400, 1540169,
            1572938, 1605707, 1638476, 1441869, 1474638, 294991, 524368, 557137, 360482,
            426019, 12288036, 11796517, 458823, 622664, 655433, 688202, 720971, 753740,
            491597, 589902, 294991, 524368, 557137, 12288036, 11796517, 458823, 622664,
            655433, 688202, 720971, 753740, 491597, 589902, 294991, 524368, 557137,
            393280, 360482, 426019, 12288036, 11796517, 458823, 622664, 655433, 688202,
            720971, 753740, 491597, 589902, 294991, 524368, 557137, 360482, 12288036,
            11796517, 458823, 622664, 655433, 688202, 720971, 753740, 491597, 589902,
            294991, 524368, 557137, 491597, 589902, 294991, 524368, 557137, 294991,
            524368, 557137, 294991, 524368, 557137, 491597, 589902, 294991, 524368,
            557137, 491597, 589902, 294991, 524368, 557137, 491597, 589902, 294991,
            524368, 557137, 491597, 589902, 294991, 524368, 557137, 491597, 589902,
            294991, 524368, 557137, 13140027, 262221, 852046, 294991, 524368, 557137,
            294991, 524368, 557137, 262221, 852046, 294991, 524368, 557137, 262221,
            852046, 294991, 524368, 557137, 262221, 852046, 294991, 524368, 557137,
            262221, 852046, 294991, 524368, 557137, 1015842, 1114147, 12288036, 11796517,
            13860927, 1048647, 1146952, 1212489, 1245258, 1278027, 1310796, 1081421,
            1179726, 294991, 524368, 557137, 12288036, 11796517, 1048647, 1146952,
            1212489, 1245258, 1278027, 1310796, 1081421, 1179726, 294991, 524368, 557137,
            393280, 13533243, 1081421, 1179726, 294991, 524368, 557137, 294991, 524368,
            557137, 1015842, 12288036, 11796517, 1048647, 1146952, 1212489, 1245258,
            1278027, 1310796, 1081421, 1179726, 294991, 524368, 557137, 1081421, 1179726,
            294991, 524368, 557137, 294991, 524368, 557137, 1081421, 1179726, 294991,
            524368, 557137, 1081421, 1179726, 294991, 524368, 557137, 1081421, 1179726,
            294991, 524368, 557137, 1081421, 1179726, 294991, 524368, 557137, 2161410103,
            1343552, 327714, 1376291, 12288036, 11796517, 1409095, 1507400, 1540169,
            1572938, 1605707, 1638476, 1441869, 1474638, 294991, 524368, 557137, 327714,
            12288036, 11796517, 1409095, 1507400, 1540169, 1572938, 1605707, 1638476,
            1441869, 1474638, 294991, 524368, 557137, 1441869, 1474638, 294991, 524368,
            557137, 294991, 524368, 557137, 294991, 524368, 557137, 1441869, 1474638,
            294991, 524368, 557137, 1441869, 1474638, 294991, 524368, 557137, 1441869,
            1474638, 294991, 524368, 557137, 1441869, 1474638, 294991, 524368, 557137,
            1441869, 1474638, 294991, 524368, 557137, 14352447, 1671202, 1966115,
            12288036, 11796517, 1704007, 1802312, 1835081, 1867850, 1900619, 1933388,
            1736781, 1769550, 294991, 524368, 557137, 12288036, 11796517, 1704007,
            1802312, 1835081, 1867850, 1900619, 1933388, 1736781, 1769550, 294991,
            524368, 557137, 1736781, 1769550, 294991, 524368, 557137, 294991, 524368,
            557137, 294991, 524368, 557137, 1736781, 1769550, 294991, 524368, 557137,
            1736781, 1769550, 294991, 524368, 557137, 1736781, 1769550, 294991, 524368,
            557137, 1736781, 1769550, 294991, 524368, 557137, 1736781, 1769550, 294991,
            524368, 557137, 1671202, 12288036, 11796517, 1704007, 1802312, 1835081,
            1867850, 1900619, 1933388, 1736781, 1769550, 294991, 524368, 557137, 1998882,
            2293795, 12288036, 11796517, 2326568, 2031687, 2129992, 2162761, 2195530,
            2228299, 2261068, 2064461, 2097230, 294991, 524368, 557137, 12288036,
            11796517, 2031687, 2129992, 2162761, 2195530, 2228299, 2261068, 2064461,
            2097230, 294991, 524368, 557137, 2064461, 2097230, 294991, 524368, 557137,
            294991, 524368, 557137, 294991, 524368, 557137, 2064461, 2097230, 294991,
            524368, 557137, 2064461, 2097230, 294991, 524368, 557137, 2064461, 2097230,
            294991, 524368, 557137, 2064461, 2097230, 294991, 524368, 557137, 2064461,
            2097230, 294991, 524368, 557137, 1998882, 12288036, 11796517, 2031687,
            2129992, 2162761, 2195530, 2228299, 2261068, 2064461, 2097230, 294991,
            524368, 557137, 2359330, 2654243, 12288036, 11796517, 2392135, 2490440,
            2523209, 2555978, 2588747, 2621516, 2424909, 2457678, 294991, 524368, 557137,
            12288036, 11796517, 2392135, 2490440, 2523209, 2555978, 2588747, 2621516,
            2424909, 2457678, 294991, 524368, 557137, 2424909, 2457678, 294991, 524368,
            557137, 294991, 524368, 557137, 294991, 524368, 557137, 2424909, 2457678,
            294991, 524368, 557137, 2424909, 2457678, 294991, 524368, 557137, 2424909,
            2457678, 294991, 524368, 557137, 2424909, 2457678, 294991, 524368, 557137,
            2424909, 2457678, 294991, 524368, 557137, 2359330, 12288036, 11796517,
            2392135, 2490440, 2523209, 2555978, 2588747, 2621516, 2424909, 2457678,
            294991, 524368, 557137, 2163081271, 12288036, 11796517, 2719815, 2818120,
            2850889, 2883658, 2916427, 2949196, 2752589, 2785358, 294991, 524368, 557137,
            2752589, 2785358, 294991, 524368, 557137, 294991, 524368, 557137, 294991,
            524368, 557137, 2752589, 2785358, 294991, 524368, 557137, 2752589, 2785358,
            294991, 524368, 557137, 2752589, 2785358, 294991, 524368, 557137, 2752589,
            2785358, 294991, 524368, 557137, 2752589, 2785358, 294991, 524368, 557137,
            2687010, 12288036, 11796517, 2719815, 2818120, 2850889, 2883658, 2916427,
            2949196, 2752589, 2785358, 294991, 524368, 557137, 9011264, 12288036,
            11796517, 3047495, 3145800, 3178569, 3211338, 3244107, 3276876, 3080269,
            3113038, 294991, 524368, 557137, 3080269, 3113038, 294991, 524368, 557137,
            294991, 524368, 557137, 294991, 524368, 557137, 3080269, 3113038, 294991,
            524368, 557137, 3080269, 3113038, 294991, 524368, 557137, 3080269, 3113038,
            294991, 524368, 557137, 3080269, 3113038, 294991, 524368, 557137, 3080269,
            3113038, 294991, 524368, 557137, 3014690, 12288036, 11796517, 3047495,
            3145800, 3178569, 3211338, 3244107, 3276876, 3080269, 3113038, 294991,
            524368, 557137, 9044032, 16613380, 16678916, 16711688, 16744452, 16809988,
            16842760, 16875524, 3342345, 3375138, 3670051, 12288036, 11796517, 3407943,
            3506248, 3539017, 3571786, 3604555, 3637324, 3440717, 3473486, 294991,
            524368, 557137, 12288036, 11796517, 3407943, 3506248, 3539017, 3571786,
            3604555, 3637324, 3440717, 3473486, 294991, 524368, 557137, 3440717, 3473486,
            294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368, 557137,
            3440717, 3473486, 294991, 524368, 557137, 3440717, 3473486, 294991, 524368,
            557137, 3440717, 3473486, 294991, 524368, 557137, 3440717, 3473486, 294991,
            524368, 557137, 3440717, 3473486, 294991, 524368, 557137, 3375138, 12288036,
            11796517, 3407943, 3506248, 3539017, 3571786, 3604555, 3637324, 3440717,
            3473486, 294991, 524368, 557137, 3735586, 4030499, 12288036, 11796517,
            3768391, 3866696, 3899465, 3932234, 3965003, 3997772, 3801165, 3833934,
            294991, 524368, 557137, 12288036, 11796517, 3768391, 3866696, 3899465,
            3932234, 3965003, 3997772, 3801165, 3833934, 294991, 524368, 557137, 3801165,
            3833934, 294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368,
            557137, 3801165, 3833934, 294991, 524368, 557137, 3801165, 3833934, 294991,
            524368, 557137, 3801165, 3833934, 294991, 524368, 557137, 3801165, 3833934,
            294991, 524368, 557137, 3801165, 3833934, 294991, 524368, 557137, 3735586,
            12288036, 11796517, 3768391, 3866696, 3899465, 3932234, 3965003, 3997772,
            3801165, 3833934, 294991, 524368, 557137, 8847371, 4063266, 4358179,
            12288036, 11796517, 4096071, 4194376, 4227145, 4259914, 4292683, 4325452,
            4128845, 4161614, 294991, 524368, 557137, 12288036, 11796517, 4096071,
            4194376, 4227145, 4259914, 4292683, 4325452, 4128845, 4161614, 294991,
            524368, 557137, 4128845, 4161614, 294991, 524368, 557137, 294991, 524368,
            557137, 294991, 524368, 557137, 4128845, 4161614, 294991, 524368, 557137,
            4128845, 4161614, 294991, 524368, 557137, 4128845, 4161614, 294991, 524368,
            557137, 4128845, 4161614, 294991, 524368, 557137, 4128845, 4161614, 294991,
            524368, 557137, 4063266, 12288036, 11796517, 4096071, 4194376, 4227145,
            4259914, 4292683, 4325452, 4128845, 4161614, 294991, 524368, 557137, 4390976,
            4063266, 4358179, 12288036, 11796517, 4096071, 4194376, 4227145, 4259914,
            4292683, 4325452, 4128845, 4161614, 294991, 524368, 557137, 4456482, 4751395,
            12288036, 11796517, 4489287, 4587592, 4620361, 4653130, 4685899, 4718668,
            4522061, 4554830, 294991, 524368, 557137, 12288036, 11796517, 4489287,
            4587592, 4620361, 4653130, 4685899, 4718668, 4522061, 4554830, 294991,
            524368, 557137, 4522061, 4554830, 294991, 524368, 557137, 294991, 524368,
            557137, 294991, 524368, 557137, 4522061, 4554830, 294991, 524368, 557137,
            4522061, 4554830, 294991, 524368, 557137, 4522061, 4554830, 294991, 524368,
            557137, 4522061, 4554830, 294991, 524368, 557137, 4522061, 4554830, 294991,
            524368, 557137, 4456482, 12288036, 11796517, 4489287, 4587592, 4620361,
            4653130, 4685899, 4718668, 4522061, 4554830, 294991, 524368, 557137, 9273355,
            12288036, 11796517, 4816967, 4915272, 4948041, 4980810, 5013579, 5046348,
            4849741, 4882510, 294991, 524368, 557137, 4849741, 4882510, 294991, 524368,
            557137, 294991, 524368, 557137, 294991, 524368, 557137, 4849741, 4882510,
            294991, 524368, 557137, 4849741, 4882510, 294991, 524368, 557137, 4849741,
            4882510, 294991, 524368, 557137, 4849741, 4882510, 294991, 524368, 557137,
            4849741, 4882510, 294991, 524368, 557137, 4784162, 12288036, 11796517,
            4816967, 4915272, 4948041, 4980810, 5013579, 5046348, 4849741, 4882510,
            294991, 524368, 557137, 9207872, 2159018040, 2166947896, 5111817, 5144610,
            5439523, 12288036, 11796517, 5177415, 5275720, 5308489, 5341258, 5374027,
            5406796, 5210189, 5242958, 294991, 524368, 557137, 12288036, 11796517,
            5177415, 5275720, 5308489, 5341258, 5374027, 5406796, 5210189, 5242958,
            294991, 524368, 557137, 5210189, 5242958, 294991, 524368, 557137, 294991,
            524368, 557137, 294991, 524368, 557137, 5210189, 5242958, 294991, 524368,
            557137, 5210189, 5242958, 294991, 524368, 557137, 5210189, 5242958, 294991,
            524368, 557137, 5210189, 5242958, 294991, 524368, 557137, 5210189, 5242958,
            294991, 524368, 557137, 5144610, 12288036, 11796517, 5177415, 5275720,
            5308489, 5341258, 5374027, 5406796, 5210189, 5242958, 294991, 524368, 557137,
            5505058, 5799971, 12288036, 11796517, 5537863, 5636168, 5668937, 5701706,
            5734475, 5767244, 5570637, 5603406, 294991, 524368, 557137, 12288036,
            11796517, 5537863, 5636168, 5668937, 5701706, 5734475, 5767244, 5570637,
            5603406, 294991, 524368, 557137, 5570637, 5603406, 294991, 524368, 557137,
            294991, 524368, 557137, 294991, 524368, 557137, 5570637, 5603406, 294991,
            524368, 557137, 5570637, 5603406, 294991, 524368, 557137, 5570637, 5603406,
            294991, 524368, 557137, 5570637, 5603406, 294991, 524368, 557137, 5570637,
            5603406, 294991, 524368, 557137, 5505058, 12288036, 11796517, 5537863,
            5636168, 5668937, 5701706, 5734475, 5767244, 5570637, 5603406, 294991,
            524368, 557137, 8880139, 5832738, 6127651, 12288036, 11796517, 5865543,
            5963848, 5996617, 6029386, 6062155, 6094924, 5898317, 5931086, 294991,
            524368, 557137, 12288036, 11796517, 5865543, 5963848, 5996617, 6029386,
            6062155, 6094924, 5898317, 5931086, 294991, 524368, 557137, 5898317, 5931086,
            294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368, 557137,
            5898317, 5931086, 294991, 524368, 557137, 5898317, 5931086, 294991, 524368,
            557137, 5898317, 5931086, 294991, 524368, 557137, 5898317, 5931086, 294991,
            524368, 557137, 5898317, 5931086, 294991, 524368, 557137, 5832738, 12288036,
            11796517, 5865543, 5963848, 5996617, 6029386, 6062155, 6094924, 5898317,
            5931086, 294991, 524368, 557137, 6160448, 5832738, 6127651, 12288036,
            11796517, 5865543, 5963848, 5996617, 6029386, 6062155, 6094924, 5898317,
            5931086, 294991, 524368, 557137, 6225954, 6520867, 12288036, 11796517,
            6258759, 6357064, 6389833, 6422602, 6455371, 6488140, 6291533, 6324302,
            294991, 524368, 557137, 12288036, 11796517, 6258759, 6357064, 6389833,
            6422602, 6455371, 6488140, 6291533, 6324302, 294991, 524368, 557137, 6291533,
            6324302, 294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368,
            557137, 6291533, 6324302, 294991, 524368, 557137, 6291533, 6324302, 294991,
            524368, 557137, 6291533, 6324302, 294991, 524368, 557137, 6291533, 6324302,
            294991, 524368, 557137, 6291533, 6324302, 294991, 524368, 557137, 6225954,
            12288036, 11796517, 6258759, 6357064, 6389833, 6422602, 6455371, 6488140,
            6291533, 6324302, 294991, 524368, 557137, 9306123, 12288036, 11796517,
            6586439, 6684744, 6717513, 6750282, 6783051, 6815820, 6619213, 6651982,
            294991, 524368, 557137, 6619213, 6651982, 294991, 524368, 557137, 294991,
            524368, 557137, 294991, 524368, 557137, 6619213, 6651982, 294991, 524368,
            557137, 6619213, 6651982, 294991, 524368, 557137, 6619213, 6651982, 294991,
            524368, 557137, 6619213, 6651982, 294991, 524368, 557137, 6619213, 6651982,
            294991, 524368, 557137, 6553634, 12288036, 11796517, 6586439, 6684744,
            6717513, 6750282, 6783051, 6815820, 6619213, 6651982, 294991, 524368, 557137,
            9240640, 21659712, 2169110583, 21725243, 11173909, 21856315, 11141184,
            6881350, 6914082, 7208995, 12288036, 11796517, 6946887, 7045192, 7077961,
            7110730, 7143499, 7176268, 6979661, 7012430, 294991, 524368, 557137,
            12288036, 11796517, 6946887, 7045192, 7077961, 7110730, 7143499, 7176268,
            6979661, 7012430, 294991, 524368, 557137, 6979661, 7012430, 294991, 524368,
            557137, 294991, 524368, 557137, 294991, 524368, 557137, 6979661, 7012430,
            294991, 524368, 557137, 6979661, 7012430, 294991, 524368, 557137, 6979661,
            7012430, 294991, 524368, 557137, 6979661, 7012430, 294991, 524368, 557137,
            6979661, 7012430, 294991, 524368, 557137, 6914082, 12288036, 11796517,
            6946887, 7045192, 7077961, 7110730, 7143499, 7176268, 6979661, 7012430,
            294991, 524368, 557137, 10911808, 7274530, 7569443, 12288036, 11796517,
            7307335, 7405640, 7438409, 7471178, 7503947, 7536716, 7340109, 7372878,
            294991, 524368, 557137, 12288036, 11796517, 7307335, 7405640, 7438409,
            7471178, 7503947, 7536716, 7340109, 7372878, 294991, 524368, 557137, 7340109,
            7372878, 294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368,
            557137, 7340109, 7372878, 294991, 524368, 557137, 7340109, 7372878, 294991,
            524368, 557137, 7340109, 7372878, 294991, 524368, 557137, 7340109, 7372878,
            294991, 524368, 557137, 7340109, 7372878, 294991, 524368, 557137, 7274530,
            12288036, 11796517, 7307335, 7405640, 7438409, 7471178, 7503947, 7536716,
            7340109, 7372878, 294991, 524368, 557137, 9601088, 23199803, 23363614,
            23429152, 7634978, 7929891, 12288036, 11796517, 7667783, 7766088, 7798857,
            7831626, 7864395, 7897164, 7700557, 7733326, 294991, 524368, 557137,
            12288036, 11796517, 7667783, 7766088, 7798857, 7831626, 7864395, 7897164,
            7700557, 7733326, 294991, 524368, 557137, 7700557, 7733326, 294991, 524368,
            557137, 294991, 524368, 557137, 294991, 524368, 557137, 7700557, 7733326,
            294991, 524368, 557137, 7700557, 7733326, 294991, 524368, 557137, 7700557,
            7733326, 294991, 524368, 557137, 7700557, 7733326, 294991, 524368, 557137,
            7700557, 7733326, 294991, 524368, 557137, 7634978, 12288036, 11796517,
            7667783, 7766088, 7798857, 7831626, 7864395, 7897164, 7700557, 7733326,
            294991, 524368, 557137, 11206720, 24051771, 24150075, 11272256, 11731003,
            2159247415, 7962694, 7274530, 7569443, 12288036, 11796517, 24641601, 7307335,
            7405640, 7438409, 7471178, 7503947, 7536716, 7340109, 7372878, 294991,
            524368, 557137, 12288036, 11796517, 8060999, 8159304, 8192073, 8224842,
            8257611, 8290380, 8093773, 8126542, 294991, 524368, 557137, 8093773, 8126542,
            294991, 524368, 557137, 294991, 524368, 557137, 294991, 524368, 557137,
            8093773, 8126542, 294991, 524368, 557137, 8093773, 8126542, 294991, 524368,
            557137, 8093773, 8126542, 294991, 524368, 557137, 8093773, 8126542, 294991,
            524368, 557137, 8093773, 8126542, 294991, 524368, 557137, 8028194, 12288036,
            11796517, 8060999, 8159304, 8192073, 8224842, 8257611, 8290380, 8093773,
            8126542, 294991, 524368, 557137, 7274530, 7569443, 12288036, 11796517,
            7307335, 7405640, 7438409, 7471178, 7503947, 7536716, 7340109, 7372878,
            294991, 524368, 557137, 25133121, 8028194, 8323107, 12288036, 11796517,
            11042876, 8060999, 8159304, 8192073, 8224842, 8257611, 8290380, 8093773,
            8126542, 294991, 524368, 557137, 8454213, 10977362, 8486946, 8781859,
            12288036, 11796517, 8519751, 8618056, 8650825, 8683594, 8716363, 8749132,
            8552525, 8585294, 294991, 524368, 557137, 12288036, 11796517, 8519751,
            8618056, 8650825, 8683594, 8716363, 8749132, 8552525, 8585294, 294991,
            524368, 557137, 8552525, 8585294, 294991, 524368, 557137, 294991, 524368,
            557137, 294991, 524368, 557137, 8552525, 8585294, 294991, 524368, 557137,
            8552525, 8585294, 294991, 524368, 557137, 8552525, 8585294, 294991, 524368,
            557137, 8552525, 8585294, 294991, 524368, 557137, 8552525, 8585294, 294991,
            524368, 557137, 8486946, 12288036, 11796517, 8519751, 8618056, 8650825,
            8683594, 8716363, 8749132, 8552525, 8585294, 294991, 524368, 557137,
            11010112, 25821245, 7274530, 7569443, 12288036, 11796517, 25919553, 7307335,
            7405640, 7438409, 7471178, 7503947, 7536716, 7340109, 7372878, 294991,
            524368, 557137, 26017853, 9732162, 11337792, 26443837, 26542139, 11403328,
            26771517, 2174320725, 26935361, 27000897, 27066433, 27131969, 27197505,
            27263041,
        ],
        shift_term_offsets: &[
            0, 1, 11, 21, 31, 41, 51, 61, 71, 81, 91, 101, 111, 121, 131, 141, 151, 161,
            171, 181, 191, 201, 211, 221, 231, 241, 251, 261, 271, 281, 291, 301, 311,
            321, 331, 341, 351, 361, 371, 381, 391, 401, 411, 421, 431, 441, 451, 461,
            471, 481, 491, 501, 511, 521, 531, 541, 551, 561, 571, 581, 591, 601, 611,
            621, 631, 641, 651, 661, 671, 681, 691, 701, 711, 721, 731, 741, 751, 761,
            771, 781, 791, 801, 811, 821, 831, 841, 851, 861, 871, 881, 891, 901, 911,
            921, 931, 941, 951, 961, 971, 981, 991, 1001, 1011, 1021, 1031, 1041, 1051,
            1061, 1071, 1081, 1091, 1101, 1111, 1121, 1131, 1141, 1151, 1161, 1171, 1181,
            1191, 1201, 1211, 1221, 1231, 1241, 1251, 1261, 1271, 1281, 1291, 1301, 1311,
            1321, 1331, 1341, 1351, 1361, 1371, 1381, 1391, 1401, 1411, 1421, 1431, 1441,
            1451, 1461, 1471, 1481, 1491, 1501, 1511, 1521, 1531, 1541, 1551, 1561, 1571,
            1581, 1591, 1601, 1611, 1621, 1631, 1641, 1651, 1661, 1671, 1681, 1691, 1701,
            1711, 1721, 1731, 1741, 1751, 1761, 1771, 1781, 1791, 1801, 1811, 1821, 1831,
            1841, 1851, 1861, 1871, 1881, 1891, 1901, 1911, 1921, 1931, 1941, 1951, 1961,
            1971, 1981, 1991, 2001, 2011, 2021, 2031, 2041, 2051, 2061, 2071, 2081, 2091,
            2101, 2111, 2121, 2131, 2141, 2151, 2161, 2171, 2181, 2191, 2201, 2211, 2221,
            2231, 2241, 2251, 2261, 2271, 2281, 2291, 2301, 2311, 2321, 2331, 2341, 2351,
            2361, 2371, 2381, 2391, 2401, 2411, 2421, 2431, 2441, 2451, 2461, 2471, 2481,
            2491, 2501, 2511, 2521, 2531, 2541, 2551, 2561, 2571, 2581, 2591, 2601, 2611,
            2621, 2631, 2641, 2651, 2661, 2671, 2681, 2691, 2701, 2711, 2721, 2731, 2741,
            2752, 2763, 2774, 2785, 2801, 2817, 2827, 2837, 2847, 2857, 2867, 2868, 2884,
            2900, 2916, 2917, 2920, 2923, 2926, 2929, 2932, 2935, 2938, 2941, 2944, 2946,
            2948, 2950, 2952, 2956, 2960, 2964, 2968, 2984, 2985, 3001, 3002, 3003, 3004,
            3005, 3006, 3007, 3015, 3023, 3024, 3025, 3026, 3030, 3034, 3035, 3036, 3037,
            3038, 3055, 3072, 3073, 3074, 3075, 3076, 3077, 3079, 3081, 3083, 3084, 3085,
            3086, 3087, 3088, 3089, 3090, 3091, 3092, 3093, 3094, 3095, 3096, 3097, 3098,
            3099, 3100, 3101, 3102, 3104, 3105, 3106, 3107, 3108, 3108, 3108, 3108, 3108,
            3109, 3109, 3109, 3109, 3109, 3109, 3109, 3125, 3138, 3139, 3153, 3154, 3154,
            3159, 3162, 3162, 3165, 3180, 3193, 3208, 3221, 3222, 3237, 3251, 3256, 3259,
            3259, 3259, 3262, 3267, 3272, 3277, 3282, 3287, 3288, 3288, 3288, 3293, 3296,
            3301, 3306, 3311, 3316, 3332, 3345, 3346, 3347, 3347, 3352, 3355, 3369, 3374,
            3377, 3382, 3387, 3392, 3397, 3397, 3398, 3398, 3399, 3414, 3428, 3433, 3436,
            3439, 3444, 3449, 3454, 3459, 3464, 3465, 3465, 3465, 3480, 3493, 3498, 3501,
            3504, 3509, 3514, 3519, 3524, 3529, 3543, 3559, 3572, 3577, 3580, 3583, 3588,
            3593, 3598, 3603, 3608, 3622, 3637, 3650, 3655, 3658, 3661, 3666, 3671, 3676,
            3681, 3686, 3700, 3700, 3700, 3701, 3701, 3714, 3719, 3722, 3725, 3730, 3735,
            3740, 3745, 3750, 3764, 3764, 3764, 3765, 3765, 3765, 3778, 3783, 3786, 3789,
            3794, 3799, 3804, 3809, 3814, 3828, 3829, 3829, 3829, 3829, 3830, 3830, 3832,
            3832, 3833, 3833, 3835, 3835, 3836, 3836, 3836, 3837, 3852, 3865, 3870, 3873,
            3876, 3881, 3886, 3891, 3896, 3901, 3915, 3915, 3915, 3915, 3930, 3943, 3948,
            3951, 3954, 3959, 3964, 3969, 3974, 3979, 3993, 3993, 3994, 4009, 4022, 4027,
            4030, 4033, 4038, 4043, 4048, 4053, 4058, 4072, 4073, 4088, 4088, 4088, 4103,
            4116, 4121, 4124, 4127, 4132, 4137, 4142, 4147, 4152, 4166, 4166, 4167, 4167,
            4167, 4167, 4180, 4185, 4188, 4191, 4196, 4201, 4206, 4211, 4216, 4230, 4230,
            4230, 4231, 4231, 4231, 4231, 4232, 4233, 4233, 4233, 4233, 4233, 4233, 4234,
            4249, 4262, 4267, 4270, 4273, 4278, 4283, 4288, 4293, 4298, 4312, 4327, 4340,
            4345, 4348, 4351, 4356, 4361, 4366, 4371, 4376, 4390, 4391, 4406, 4419, 4424,
            4427, 4430, 4435, 4440, 4445, 4450, 4455, 4469, 4470, 4485, 4500, 4513, 4518,
            4521, 4524, 4529, 4534, 4539, 4544, 4549, 4563, 4564, 4577, 4582, 4585, 4588,
            4593, 4598, 4603, 4608, 4613, 4627, 4628, 4628, 4629, 4630, 4631, 4631, 4631,
            4632, 4633, 4633, 4633, 4634, 4634, 4634, 4634, 4635, 4650, 4663, 4668, 4671,
            4674, 4679, 4684, 4689, 4694, 4699, 4713, 4713, 4714, 4714, 4729, 4742, 4747,
            4750, 4753, 4758, 4763, 4768, 4773, 4778, 4792, 4792, 4792, 4792, 4792, 4792,
            4792, 4793, 4793, 4794, 4794, 4794, 4794, 4794, 4795, 4795, 4796, 4796, 4811,
            4824, 4829, 4832, 4835, 4840, 4845, 4850, 4855, 4860, 4874, 4874, 4874, 4874,
            4874, 4875, 4875, 4876, 4876, 4876, 4877, 4877, 4877, 4877, 4878, 4878, 4878,
            4878, 4879, 4879, 4879, 4880, 4880, 4880, 4881, 4897, 4897, 4910, 4915, 4918,
            4921, 4926, 4931, 4936, 4941, 4946, 4960, 4960, 4960, 4975, 4976, 4976, 4992,
            4992, 4992, 4992, 4994, 5009, 5022, 5027, 5030, 5033, 5038, 5043, 5048, 5053,
            5058, 5072, 5072, 5073, 5073, 5074, 5074, 5074, 5090, 5090, 5090, 5091, 5091,
            5091, 5091, 5091, 5091, 5091, 5091, 5092, 5092, 5092, 5093, 5093, 5094, 5094,
            5094, 5095, 5095, 5095, 5095, 5095, 5096, 5096, 5097, 5097, 5098, 5098, 5098,
            5099, 5099, 5100, 5100, 5101, 5101, 5102, 5102, 5103, 5103, 5104, 5104, 5104,
            5104, 5104, 5104, 5104,
        ],
        shift_term_folds: &[
            3005, 16777314, 3006, 16777314, 3089, 16777377, 3090, 16777377, 3095,
            16777377, 3098, 16777349, 3099, 16777349, 3103, 16777368, 3106, 16777407,
            4629, 33620102,
        ],
        shift_nonterm_data: &[
            2161868835, 2160001061, 2160001062, 2162262051, 2160001061, 2160001062,
            2161901603, 2160001061, 2160001062, 2159706147, 2160001061, 2160001062,
            2159738915, 2160001061, 2160001062, 2159804451, 2160001061, 2160001062,
            2159902755, 2160001061, 2160001062, 2159935523, 2160001061, 2160001062,
            2159968291, 2160001061, 2160001062, 2160066595, 2160001061, 2160001062,
            2160132131, 2160001061, 2160001062, 2160197667, 2160001061, 2160001062,
            2160230435, 2160001061, 2160001062, 2160263203, 2160001061, 2160001062,
            2160295971, 2160001061, 2160001062, 2160328739, 2160001061, 2160001062,
            2160361507, 2160001061, 2160001062, 2160394275, 2160001061, 2160001062,
            2160427043, 2160001061, 2160001062, 2160459811, 2160001061, 2160001062,
            2160492579, 2160001061, 2160001062, 2160525347, 2160001061, 2160001062,
            2160558115, 2160001061, 2160001062, 2160885795, 2160001061, 2160001062,
            2160689187, 2160001061, 2160001062, 2160721955, 2160001061, 2160001062,
            2160754723, 2160001061, 2160001062, 2160787491, 2160001061, 2160001062,
            2160820259, 2160001061, 2160001062, 2160853027, 2160001061, 2160001062,
            2160918563, 2160001061, 2160001062, 2161049635, 2160001061, 2160001062,
            2161082403, 2160001061, 2160001062, 2161115171, 2160001061, 2160001062,
            2161147939, 2160001061, 2160001062, 2161180707, 2160001061, 2160001062,
            2161213475, 2160001061, 2160001062, 2161246243, 2160001061, 2160001062,
            2161279011, 2160001061, 2160001062, 2161311779, 2160001061, 2160001062,
            2161475619, 2160001061, 2160001062, 2161508387, 2160001061, 2160001062,
            2161541155, 2160001061, 2160001062, 2161573923, 2160001061, 2160001062,
            2161606691, 2160001061, 2160001062, 2161639459, 2160001061, 2160001062,
            2161672227, 2160001061, 2160001062, 2161704995, 2160001061, 2160001062,
            2161737763, 2160001061, 2160001062, 2161770531, 2160001061, 2160001062,
            2161934371, 2160001061, 2160001062, 2161967139, 2160001061, 2160001062,
            2161999907, 2160001061, 2160001062, 2162032675, 2160001061, 2160001062,
            2162065443, 2160001061, 2160001062, 2162098211, 2160001061, 2160001062,
            2162130979, 2160001061, 2160001062, 2162163747, 2160001061, 2160001062,
            2162196515, 2160001061, 2160001062, 2162229283, 2160001061, 2160001062,
            2162294819, 2160001061, 2160001062, 2162327587, 2160001061, 2160001062,
            2162360355, 2160001061, 2160001062, 2162393123, 2160001061, 2160001062,
            2162425891, 2160001061, 2160001062, 2162458659, 2160001061, 2160001062,
            2162491427, 2160001061, 2160001062, 2162524195, 2160001061, 2160001062,
            2162556963, 2160001061, 2160001062, 2162589731, 2160001061, 2160001062,
            2162622499, 2160001061, 2160001062, 2162655267, 2160001061, 2160001062,
            2162688035, 2160001061, 2160001062, 2162720803, 2160001061, 2160001062,
            2162753571, 2160001061, 2160001062, 2162786339, 2160001061, 2160001062,
            2162819107, 2160001061, 2160001062, 2162851875, 2160001061, 2160001062,
            2162884643, 2160001061, 2160001062, 2162917411, 2160001061, 2160001062,
            2162950179, 2160001061, 2160001062, 2163114019, 2160001061, 2160001062,
            2163146787, 2160001061, 2160001062, 2163179555, 2160001061, 2160001062,
            2163212323, 2160001061, 2160001062, 2163245091, 2160001061, 2160001062,
            2163277859, 2160001061, 2160001062, 2163310627, 2160001061, 2160001062,
            2163343395, 2160001061, 2160001062, 2163376163, 2160001061, 2160001062,
            2163408931, 2160001061, 2160001062, 2163605539, 2160001061, 2160001062,
            2163638307, 2160001061, 2160001062, 2163671075, 2160001061, 2160001062,
            2163703843, 2160001061, 2160001062, 2163736611, 2160001061, 2160001062,
            2163769379, 2160001061, 2160001062, 2163802147, 2160001061, 2160001062,
            2163834915, 2160001061, 2160001062, 2163867683, 2160001061, 2160001062,
            2163900451, 2160001061, 2160001062, 2164457507, 2160001061, 2160001062,
            2164490275, 2160001061, 2160001062, 2164523043, 2160001061, 2160001062,
            2164555811, 2160001061, 2160001062, 2164588579, 2160001061, 2160001062,
            2164621347, 2160001061, 2160001062, 2164654115, 2160001061, 2160001062,
            2164686883, 2160001061, 2160001062, 2164719651, 2160001061, 2160001062,
            2164752419, 2160001061, 2160001062, 2164785187, 2160001061, 2160001062,
            2164916259, 2160001061, 2160001062, 2164949027, 2160001061, 2160001062,
            2164981795, 2160001061, 2160001062, 2165014563, 2160001061, 2160001062,
            2165047331, 2160001061, 2160001062, 2165080099, 2160001061, 2160001062,
            2165112867, 2160001061, 2160001062, 2165145635, 2160001061, 2160001062,
            2165178403, 2160001061, 2160001062, 2165211171, 2160001061, 2160001062,
            2165243939, 2160001061, 2160001062, 2165375011, 2160001061, 2160001062,
            2165407779, 2160001061, 2160001062, 2165440547, 2160001061, 2160001062,
            2165473315, 2160001061, 2160001062, 2165506083, 2160001061, 2160001062,
            2165538851, 2160001061, 2160001062, 2165571619, 2160001061, 2160001062,
            2165604387, 2160001061, 2160001062, 2165637155, 2160001061, 2160001062,
            2165669923, 2160001061, 2160001062, 2165735459, 2160001061, 2160001062,
            2165833763, 2160001061, 2160001062, 2165866531, 2160001061, 2160001062,
            2165899299, 2160001061, 2160001062, 2165932067, 2160001061, 2160001062,
            2165964835, 2160001061, 2160001062, 2165997603, 2160001061, 2160001062,
            2166030371, 2160001061, 2160001062, 2166063139, 2160001061, 2160001062,
            2166095907, 2160001061, 2160001062, 2166128675, 2160001061, 2160001062,
            2166161443, 2160001061, 2160001062, 2166358051, 2160001061, 2160001062,
            2166390819, 2160001061, 2160001062, 2166423587, 2160001061, 2160001062,
            2166456355, 2160001061, 2160001062, 2166489123, 2160001061, 2160001062,
            2166521891, 2160001061, 2160001062, 2166554659, 2160001061, 2160001062,
            2166587427, 2160001061, 2160001062, 2166620195, 2160001061, 2160001062,
            2166652963, 2160001061, 2160001062, 2167144483, 2160001061, 2160001062,
            2167177251, 2160001061, 2160001062, 2167210019, 2160001061, 2160001062,
            2167242787, 2160001061, 2160001062, 2167275555, 2160001061, 2160001062,
            2167308323, 2160001061, 2160001062, 2167341091, 2160001061, 2160001062,
            2167373859, 2160001061, 2160001062, 2167406627, 2160001061, 2160001062,
            2167439395, 2160001061, 2160001062, 2167472163, 2160001061, 2160001062,
            2167504931, 2160001061, 2160001062, 2167537699, 2160001061, 2160001062,
            2167570467, 2160001061, 2160001062, 2167603235, 2160001061, 2160001062,
            2167636003, 2160001061, 2160001062, 2167668771, 2160001061, 2160001062,
            2167701539, 2160001061, 2160001062, 2167734307, 2160001061, 2160001062,
            2167767075, 2160001061, 2160001062, 2167799843, 2160001061, 2160001062,
            2167832611, 2160001061, 2160001062, 2167930915, 2160001061, 2160001062,
            2167963683, 2160001061, 2160001062, 2167996451, 2160001061, 2160001062,
            2168029219, 2160001061, 2160001062, 2168061987, 2160001061, 2160001062,
            2168094755, 2160001061, 2160001062, 2168127523, 2160001061, 2160001062,
            2168160291, 2160001061, 2160001062, 2168193059, 2160001061, 2160001062,
            2168225827, 2160001061, 2160001062, 2168291363, 2160001061, 2160001062,
            2168324131, 2160001061, 2160001062, 2168356899, 2160001061, 2160001062,
            2168389667, 2160001061, 2160001062, 2168422435, 2160001061, 2160001062,
            2168455203, 2160001061, 2160001062, 2168487971, 2160001061, 2160001062,
            2168520739, 2160001061, 2160001062, 2168553507, 2160001061, 2160001062,
            2168586275, 2160001061, 2160001062, 2168619043, 2160001061, 2160001062,
            2168651811, 2160001061, 2160001062, 2168717347, 2160001061, 2160001062,
            2168750115, 2160001061, 2160001062, 2168782883, 2160001061, 2160001062,
            2168815651, 2160001061, 2160001062, 2168848419, 2160001061, 2160001062,
            2168881187, 2160001061, 2160001062, 2168913955, 2160001061, 2160001062,
            2168946723, 2160001061, 2160001062, 2168979491, 2160001061, 2160001062,
            2169012259, 2160001061, 2160001062, 2169569315, 2160001061, 2160001062,
            2169602083, 2160001061, 2160001062, 2169634851, 2160001061, 2160001062,
            2169667619, 2160001061, 2160001062, 2169700387, 2160001061, 2160001062,
            2169733155, 2160001061, 2160001062, 2169765923, 2160001061, 2160001062,
            2169798691, 2160001061, 2160001062, 2169831459, 2160001061, 2160001062,
            2169864227, 2160001061, 2160001062, 2169896995, 2160001061, 2160001062,
            2170028067, 2160001061, 2160001062, 2170060835, 2160001061, 2160001062,
            2170093603, 2160001061, 2160001062, 2170126371, 2160001061, 2160001062,
            2170159139, 2160001061, 2160001062, 2170191907, 2160001061, 2160001062,
            2170224675, 2160001061, 2160001062, 2170257443, 2160001061, 2160001062,
            2170290211, 2160001061, 2160001062, 2170322979, 2160001061, 2160001062,
            2170355747, 2160001061, 2160001062, 2170945571, 2160001061, 2160001062,
            2170978339, 2160001061, 2160001062, 2171011107, 2160001061, 2160001062,
            2171043875, 2160001061, 2160001062, 2171076643, 2160001061, 2160001062,
            2171109411, 2160001061, 2160001062, 2171142179, 2160001061, 2160001062,
            2171174947, 2160001061, 2160001062, 2171207715, 2160001061, 2160001062,
            2171240483, 2160001061, 2160001062, 2171273251, 2160001061, 2160001062,
            2172092451, 2160001061, 2160001062, 2156888099, 2160001061, 2160001062,
            2172157987, 2160001061, 2160001062, 2172190755, 2160001061, 2160001062,
            2172223523, 2160001061, 2160001062, 2172256291, 2160001061, 2160001062,
            2172289059, 2160001061, 2160001062, 2172321827, 2160001061, 2160001062,
            2172354595, 2160001061, 2160001062, 2172387363, 2160001061, 2160001062,
            2172420131, 2160001061, 2160001062, 2172452899, 2160001061, 2160001062,
            2156920867, 2160001061, 2160001062, 2156953635, 2160001061, 2160001062,
            2172649507, 2160001061, 2160001062, 2172813347, 2160001061, 2160001062,
            2172846115, 2160001061, 2160001062, 2172878883, 2160001061, 2160001062,
            2172911651, 2160001061, 2160001062, 2172944419, 2160001061, 2160001062,
            2172977187, 2160001061, 2160001062, 2173009955, 2160001061, 2160001062,
            2173042723, 2160001061, 2160001062, 2173075491, 2160001061, 2160001062,
            2173108259, 2160001061, 2160001062, 2173141027, 2160001061, 2160001062,
            2160099363, 2160001061, 2160001062, 2160951350, 2160984119, 2165342243,
            2160001061, 2160001062, 2165702710, 2165768247, 2167898147, 2160001061,
            2160001062, 2168258614, 2165768247, 2160099363, 2160001061, 2160001062,
            2160951350, 2169307191, 2160033827, 2160001061, 2160001062, 2161442870,
            2161803365, 2160099363, 2160001061, 2160001062, 2160164918, 2160590949,
            2163539971, 2157576227, 2160001061, 2160001062, 2163539971, 2157641763,
            2160001061, 2160001062, 2163015683, 2157576227, 2160001061, 2160001062,
            2163507242, 2157969451, 2163015683, 2157641763, 2160001061, 2160001062,
            2163933226, 2158002219, 2173435936, 2173370403, 2160001061, 2160001062,
            2173337632, 2173370403, 2160001061, 2160001062, 2156626007, 2173468760,
            2166784012, 2158231587, 2160001061, 2160001062, 2166784012, 2158264355,
            2160001061, 2160001062, 2166259724, 2158231587, 2160001061, 2160001062,
            2166751288, 2166816825, 2166259724, 2158264355, 2160001061, 2160001062,
            2169045048, 2166816825, 2172551203, 2160001061, 2160001062, 2172584031,
            2173665311, 2157936671, 2173534239, 2172518431, 2173567007, 2158067742,
            2170716190, 2170617886, 2171830302, 2171895838, 2171994142, 2173763614,
            2170552350, 2170585171, 2170650708, 2170552350, 2170585171, 2173993044,
            2157477893, 2157445125, 2164424709, 2167111685, 2164391942, 2157379591,
            2157510708, 2164850741, 2164391942, 2157412359, 2157543476, 2164850741,
            2164817926, 2157379591, 2164817926, 2157412359, 2163441714, 2163474483,
            2163441714, 2163572787, 2163441714, 2163474483, 2165276680, 2158100525,
            2165276680, 2158133293, 2165276680, 2170388525, 2165276680, 2170454061,
            2156560425, 2156593193, 2174287872, 2174353409, 2174386178, 2174451727,
            2174517265, 2174582803, 2174648340, 2174713879, 2174779416, 2174812186,
            2174844956, 2157903911, 2174910504, 2174877697, 2174386178, 2174451727,
            2174517265, 2174582803, 2174648340, 2174713879, 2174779416, 2174812186,
            2174844956, 2173599835, 2173632604, 2164883460, 2157707308, 2164883460,
            2157674540, 2171338774, 2171306006, 2158035015, 2171371592, 2165800969,
            2158166062, 2165800969, 2158198830, 2166194186, 2158329903, 2166194186,
            2158362671, 2166685709, 2166718522, 2166685709, 2166718522, 2163965954,
            2166849547, 2158985264, 2166849547, 2158985264, 2169995282, 2169929746,
            2169962563, 2157740100, 2173173794, 2173239329, 2172780578, 2172747809,
            2172780578, 2173206621, 2173272158, 2159411236, 2159378468, 2158559329,
            2159312994, 2169438224, 2169372688, 2169405505, 2169471042, 2171469845,
            2171404309, 2171437125, 2171502662, 2171764761, 2171797582, 2171699225,
            2171732042, 2171863115, 2171797582, 2173861915, 2173796379, 2173829199,
            2173894736, 2174189597, 2174124061, 2174156881, 2174222418, 2171961422,
            2167046158, 2167078961, 2166980667, 2167013436, 2169110589, 2169176126,
            2169110589, 2171600958, 2174058581, 2174091350, 2169241663, 2169274432,
            2171568201, 2171928652, 2156855373, 2172026969, 2172059738, 2159837280,
            2159444067, 2159476836,
        ],
        shift_nonterm_offsets: &[
            0, 0, 3, 6, 9, 12, 15, 18, 21, 24, 27, 30, 33, 36, 39, 42, 45, 48, 51, 54,
            57, 60, 63, 66, 69, 72, 75, 78, 81, 84, 87, 90, 93, 96, 99, 102, 105, 108,
            111, 114, 117, 120, 123, 126, 129, 132, 135, 138, 141, 144, 147, 150, 153,
            156, 159, 162, 165, 168, 171, 174, 177, 180, 183, 186, 189, 192, 195, 198,
            201, 204, 207, 210, 213, 216, 219, 222, 225, 228, 231, 234, 237, 240, 243,
            246, 249, 252, 255, 258, 261, 264, 267, 270, 273, 276, 279, 282, 285, 288,
            291, 294, 297, 300, 303, 306, 309, 312, 315, 318, 321, 324, 327, 330, 333,
            336, 339, 342, 345, 348, 351, 354, 357, 360, 363, 366, 369, 372, 375, 378,
            381, 384, 387, 390, 393, 396, 399, 402, 405, 408, 411, 414, 417, 420, 423,
            426, 429, 432, 435, 438, 441, 444, 447, 450, 453, 456, 459, 462, 465, 468,
            471, 474, 477, 480, 483, 486, 489, 492, 495, 498, 501, 504, 507, 510, 513,
            516, 519, 522, 525, 528, 531, 534, 537, 540, 543, 546, 549, 552, 555, 558,
            561, 564, 567, 570, 573, 576, 579, 582, 585, 588, 591, 594, 597, 600, 603,
            606, 609, 612, 615, 618, 621, 624, 627, 630, 633, 636, 639, 642, 645, 648,
            651, 654, 657, 660, 663, 666, 669, 672, 675, 678, 681, 684, 687, 690, 693,
            696, 699, 702, 705, 708, 711, 714, 717, 720, 723, 726, 729, 732, 735, 738,
            741, 744, 747, 750, 753, 756, 759, 762, 765, 768, 771, 774, 777, 780, 783,
            786, 789, 792, 795, 798, 801, 804, 809, 814, 819, 824, 829, 834, 838, 842,
            848, 854, 858, 864, 868, 872, 878, 884, 888, 889, 890, 891, 892, 893, 894,
            895, 896, 897, 898, 899, 900, 903, 906, 907, 908, 909, 910, 914, 918, 920,
            922, 924, 926, 928, 930, 932, 934, 936, 937, 938, 951, 961, 963, 965, 967,
            968, 971, 973, 975, 977, 979, 981, 983, 984, 986, 988, 989, 992, 993, 995,
            999, 1000, 1003, 1004, 1007, 1008, 1011, 1013, 1017, 1018, 1021, 1022, 1025,
            1026, 1028, 1030, 1032, 1034, 1036, 1038, 1039, 1041, 1043, 1044, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046, 1046,
            1046, 1046, 1046, 1046, 1046, 1046, 1046,
        ],
        reduce_data: &[
            63, 1, 200, 59, 1, 200, 61, 1, 178, 61, 1, 179, 65, 1, 190, 3, 1, 121, 10, 1,
            121, 12, 1, 121, 13, 1, 121, 16, 1, 121, 59, 1, 121, 3, 1, 121, 10, 1, 121,
            12, 1, 121, 13, 1, 121, 16, 1, 121, 65, 1, 121, 3, 1, 120, 10, 1, 120, 12, 1,
            120, 13, 1, 120, 16, 1, 120, 59, 1, 120, 3, 1, 120, 10, 1, 120, 12, 1, 120,
            13, 1, 120, 16, 1, 120, 65, 1, 120, 2, 1, 117, 3, 1, 117, 10, 1, 117, 12, 1,
            117, 13, 1, 117, 16, 1, 117, 64, 1, 117, 65, 1, 117, 3, 1, 117, 4, 1, 117, 5,
            1, 117, 6, 1, 117, 7, 1, 117, 9, 1, 117, 10, 1, 117, 12, 1, 117, 13, 1, 117,
            16, 1, 117, 59, 1, 117, 65, 1, 117, 2, 1, 117, 3, 1, 117, 10, 1, 117, 12, 1,
            117, 13, 1, 117, 16, 1, 117, 59, 1, 117, 64, 1, 117, 10, 1, 106, 12, 1, 106,
            13, 1, 106, 16, 1, 106, 59, 1, 106, 10, 1, 106, 12, 1, 106, 13, 1, 106, 16,
            1, 106, 65, 1, 106, 65, 1, 106, 65, 1, 106, 31, 1, 99, 32, 1, 99, 38, 1, 99,
            53, 1, 99, 54, 1, 99, 55, 1, 99, 56, 1, 99, 57, 1, 99, 58, 1, 99, 62, 1, 99,
            79, 1, 99, 31, 1, 99, 32, 1, 99, 38, 1, 99, 53, 1, 99, 54, 1, 99, 55, 1, 99,
            56, 1, 99, 57, 1, 99, 58, 1, 99, 62, 1, 99, 79, 1, 99, 85, 1, 97, 31, 1, 185,
            32, 1, 185, 38, 1, 185, 46, 1, 185, 48, 1, 185, 49, 1, 185, 50, 1, 185, 51,
            1, 185, 52, 1, 185, 53, 1, 185, 54, 1, 185, 55, 1, 185, 56, 1, 185, 57, 1,
            185, 58, 1, 185, 61, 1, 185, 62, 1, 185, 3, 1, 104, 10, 1, 104, 12, 1, 104,
            13, 1, 104, 16, 1, 104, 65, 1, 104, 3, 1, 104, 10, 1, 104, 12, 1, 104, 13, 1,
            104, 16, 1, 104, 59, 1, 104, 59, 1, 150, 64, 1, 150, 59, 1, 151, 64, 1, 151,
            12, 1, 108, 13, 1, 108, 16, 1, 108, 59, 1, 108, 12, 1, 108, 13, 1, 108, 16,
            1, 108, 65, 1, 108, 13, 1, 110, 16, 1, 110, 59, 1, 110, 13, 1, 110, 16, 1,
            110, 65, 1, 110, 16, 1, 129, 59, 1, 129, 64, 1, 129, 16, 1, 129, 64, 1, 129,
            65, 1, 129, 16, 1, 112, 59, 1, 112, 16, 1, 112, 65, 1, 112, 41, 1, 195, 42,
            1, 195, 55, 1, 162, 55, 1, 162, 59, 1, 157, 61, 1, 166, 55, 1, 162, 59, 1,
            114, 65, 1, 114, 59, 1, 132, 65, 1, 132, 61, 1, 175, 64, 1, 175, 21, 1, 138,
            27, 1, 153, 60, 1, 160, 70, 1, 182, 32, 1, 192, 42, 1, 198, 2, 1, 92, 3, 1,
            92, 4, 1, 92, 5, 1, 92, 6, 1, 92, 7, 1, 92, 10, 1, 92, 12, 1, 92, 13, 1, 92,
            14, 1, 92, 15, 1, 92, 16, 1, 92, 18, 1, 92, 28, 1, 92, 29, 1, 92, 31, 1, 92,
            33, 1, 92, 34, 1, 92, 35, 1, 92, 36, 1, 92, 37, 1, 92, 39, 1, 92, 40, 1, 92,
            41, 1, 92, 42, 1, 92, 58, 1, 92, 59, 1, 92, 60, 1, 92, 61, 1, 92, 62, 1, 92,
            63, 1, 92, 64, 1, 92, 65, 1, 92, 67, 1, 92, 71, 1, 92, 72, 1, 92, 73, 1, 92,
            74, 1, 92, 75, 1, 92, 76, 1, 92, 77, 1, 92, 78, 1, 92, 79, 1, 92, 80, 1, 92,
            81, 1, 92, 39, 1, 193, 41, 1, 193, 42, 1, 193, 39, 1, 194, 41, 1, 194, 42, 1,
            194, 42, 1, 197, 2, 1, 80, 3, 1, 80, 4, 1, 80, 5, 1, 80, 6, 1, 80, 7, 1, 80,
            10, 1, 80, 12, 1, 80, 13, 1, 80, 14, 1, 80, 15, 1, 80, 16, 1, 80, 18, 1, 80,
            28, 1, 80, 29, 1, 80, 31, 1, 80, 33, 1, 80, 34, 1, 80, 35, 1, 80, 36, 1, 80,
            37, 1, 80, 39, 1, 80, 40, 1, 80, 41, 1, 80, 42, 1, 80, 59, 1, 80, 60, 1, 80,
            61, 1, 80, 63, 1, 80, 64, 1, 80, 65, 1, 80, 71, 1, 80, 72, 1, 80, 73, 1, 80,
            74, 1, 80, 75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1, 80, 79, 1, 80, 80, 1, 80,
            81, 1, 80, 2, 1, 90, 3, 1, 90, 4, 1, 90, 5, 1, 90, 6, 1, 90, 7, 1, 90, 10, 1,
            90, 12, 1, 90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 16, 1, 90, 18, 1, 90, 28, 1,
            90, 29, 1, 90, 31, 1, 90, 33, 1, 90, 34, 1, 90, 35, 1, 90, 36, 1, 90, 37, 1,
            90, 39, 1, 90, 40, 1, 90, 41, 1, 90, 42, 1, 90, 58, 1, 90, 59, 1, 90, 60, 1,
            90, 61, 1, 90, 62, 1, 90, 63, 1, 90, 64, 1, 90, 65, 1, 90, 67, 1, 90, 71, 1,
            90, 72, 1, 90, 73, 1, 90, 74, 1, 90, 75, 1, 90, 76, 1, 90, 77, 1, 90, 78, 1,
            90, 79, 1, 90, 80, 1, 90, 81, 1, 90, 2, 1, 91, 3, 1, 91, 4, 1, 91, 5, 1, 91,
            6, 1, 91, 7, 1, 91, 10, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1, 91, 15, 1, 91,
            16, 1, 91, 18, 1, 91, 28, 1, 91, 29, 1, 91, 31, 1, 91, 33, 1, 91, 34, 1, 91,
            35, 1, 91, 36, 1, 91, 37, 1, 91, 39, 1, 91, 40, 1, 91, 41, 1, 91, 42, 1, 91,
            58, 1, 91, 59, 1, 91, 60, 1, 91, 61, 1, 91, 62, 1, 91, 63, 1, 91, 64, 1, 91,
            65, 1, 91, 67, 1, 91, 71, 1, 91, 72, 1, 91, 73, 1, 91, 74, 1, 91, 75, 1, 91,
            76, 1, 91, 77, 1, 91, 78, 1, 91, 79, 1, 91, 80, 1, 91, 81, 1, 91, 2, 1, 87,
            3, 1, 87, 4, 1, 87, 5, 1, 87, 6, 1, 87, 7, 1, 87, 10, 1, 87, 12, 1, 87, 13,
            1, 87, 14, 1, 87, 15, 1, 87, 16, 1, 87, 18, 1, 87, 28, 1, 87, 29, 1, 87, 31,
            1, 87, 33, 1, 87, 34, 1, 87, 35, 1, 87, 36, 1, 87, 37, 1, 87, 39, 1, 87, 40,
            1, 87, 41, 1, 87, 42, 1, 87, 58, 1, 87, 59, 1, 87, 60, 1, 87, 61, 1, 87, 62,
            1, 87, 63, 1, 87, 64, 1, 87, 65, 1, 87, 67, 1, 87, 71, 1, 87, 72, 1, 87, 73,
            1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1, 87, 78, 1, 87, 79, 1, 87, 80,
            1, 87, 81, 1, 87, 2, 1, 88, 3, 1, 88, 4, 1, 88, 5, 1, 88, 6, 1, 88, 7, 1, 88,
            10, 1, 88, 12, 1, 88, 13, 1, 88, 14, 1, 88, 15, 1, 88, 16, 1, 88, 18, 1, 88,
            28, 1, 88, 29, 1, 88, 31, 1, 88, 33, 1, 88, 34, 1, 88, 35, 1, 88, 36, 1, 88,
            37, 1, 88, 39, 1, 88, 40, 1, 88, 41, 1, 88, 42, 1, 88, 58, 1, 88, 59, 1, 88,
            60, 1, 88, 61, 1, 88, 62, 1, 88, 63, 1, 88, 64, 1, 88, 65, 1, 88, 67, 1, 88,
            71, 1, 88, 72, 1, 88, 73, 1, 88, 74, 1, 88, 75, 1, 88, 76, 1, 88, 77, 1, 88,
            78, 1, 88, 79, 1, 88, 80, 1, 88, 81, 1, 88, 2, 1, 89, 3, 1, 89, 4, 1, 89, 5,
            1, 89, 6, 1, 89, 7, 1, 89, 10, 1, 89, 12, 1, 89, 13, 1, 89, 14, 1, 89, 15, 1,
            89, 16, 1, 89, 18, 1, 89, 28, 1, 89, 29, 1, 89, 31, 1, 89, 33, 1, 89, 34, 1,
            89, 35, 1, 89, 36, 1, 89, 37, 1, 89, 39, 1, 89, 40, 1, 89, 41, 1, 89, 42, 1,
            89, 58, 1, 89, 59, 1, 89, 60, 1, 89, 61, 1, 89, 62, 1, 89, 63, 1, 89, 64, 1,
            89, 65, 1, 89, 67, 1, 89, 71, 1, 89, 72, 1, 89, 73, 1, 89, 74, 1, 89, 75, 1,
            89, 76, 1, 89, 77, 1, 89, 78, 1, 89, 79, 1, 89, 80, 1, 89, 81, 1, 89, 34, 1,
            65, 35, 1, 65, 59, 1, 65, 35, 1, 64, 59, 1, 64, 2, 1, 78, 3, 1, 78, 4, 1, 78,
            5, 1, 78, 6, 1, 78, 7, 1, 78, 10, 1, 78, 12, 1, 78, 13, 1, 78, 14, 1, 78, 15,
            1, 78, 16, 1, 78, 18, 1, 78, 28, 1, 78, 29, 1, 78, 31, 1, 78, 33, 1, 78, 34,
            1, 78, 35, 1, 78, 36, 1, 78, 37, 1, 78, 39, 1, 78, 40, 1, 78, 41, 1, 78, 42,
            1, 78, 59, 1, 78, 60, 1, 78, 61, 1, 78, 63, 1, 78, 64, 1, 78, 65, 1, 78, 71,
            1, 78, 72, 1, 78, 73, 1, 78, 74, 1, 78, 75, 1, 78, 76, 1, 78, 77, 1, 78, 78,
            1, 78, 79, 1, 78, 80, 1, 78, 81, 1, 78, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37,
            1, 66, 59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
            1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72,
            1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 2,
            1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 10, 1, 74, 12, 1,
            74, 13, 1, 74, 14, 1, 74, 15, 1, 74, 16, 1, 74, 18, 1, 74, 28, 1, 74, 29, 1,
            74, 31, 1, 74, 33, 1, 74, 34, 1, 74, 35, 1, 74, 36, 1, 74, 37, 1, 74, 39, 1,
            74, 40, 1, 74, 41, 1, 74, 42, 1, 74, 59, 1, 74, 60, 1, 74, 61, 1, 74, 63, 1,
            74, 64, 1, 74, 65, 1, 74, 71, 1, 74, 72, 1, 74, 73, 1, 74, 74, 1, 74, 75, 1,
            74, 76, 1, 74, 77, 1, 74, 78, 1, 74, 79, 1, 74, 80, 1, 74, 81, 1, 74, 2, 1,
            81, 3, 1, 81, 4, 1, 81, 5, 1, 81, 6, 1, 81, 7, 1, 81, 10, 1, 81, 12, 1, 81,
            13, 1, 81, 14, 1, 81, 15, 1, 81, 16, 1, 81, 18, 1, 81, 28, 1, 81, 29, 1, 81,
            31, 1, 81, 33, 1, 81, 34, 1, 81, 35, 1, 81, 36, 1, 81, 37, 1, 81, 39, 1, 81,
            40, 1, 81, 41, 1, 81, 42, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1, 81, 63, 1, 81,
            64, 1, 81, 65, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74, 1, 81, 75, 1, 81,
            76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1, 81, 81, 1, 81, 63, 1, 122,
            64, 1, 122, 34, 1, 65, 35, 1, 65, 63, 1, 65, 64, 1, 65, 59, 1, 122, 64, 1,
            122, 34, 1, 65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 59, 1, 199, 59, 1, 123, 64,
            1, 123, 35, 1, 64, 59, 1, 64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37,
            1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75,
            1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64,
            1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
            1, 72, 78, 1, 72, 2, 1, 75, 3, 1, 75, 4, 1, 75, 5, 1, 75, 6, 1, 75, 7, 1, 75,
            10, 1, 75, 12, 1, 75, 13, 1, 75, 14, 1, 75, 15, 1, 75, 16, 1, 75, 18, 1, 75,
            28, 1, 75, 29, 1, 75, 31, 1, 75, 33, 1, 75, 34, 1, 75, 35, 1, 75, 36, 1, 75,
            37, 1, 75, 39, 1, 75, 40, 1, 75, 41, 1, 75, 42, 1, 75, 59, 1, 75, 60, 1, 75,
            61, 1, 75, 63, 1, 75, 64, 1, 75, 65, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75,
            74, 1, 75, 75, 1, 75, 76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75,
            81, 1, 75, 2, 1, 76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 10, 1,
            76, 12, 1, 76, 13, 1, 76, 14, 1, 76, 15, 1, 76, 16, 1, 76, 18, 1, 76, 28, 1,
            76, 29, 1, 76, 31, 1, 76, 33, 1, 76, 34, 1, 76, 35, 1, 76, 36, 1, 76, 37, 1,
            76, 39, 1, 76, 40, 1, 76, 41, 1, 76, 42, 1, 76, 59, 1, 76, 60, 1, 76, 61, 1,
            76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 71, 1, 76, 72, 1, 76, 73, 1, 76, 74, 1,
            76, 75, 1, 76, 76, 1, 76, 77, 1, 76, 78, 1, 76, 79, 1, 76, 80, 1, 76, 81, 1,
            76, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1,
            73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1,
            73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1,
            67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
            68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1,
            69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1,
            69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1,
            70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1,
            71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1,
            71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 85, 3, 1, 85, 4, 1, 85,
            5, 1, 85, 6, 1, 85, 7, 1, 85, 10, 1, 85, 12, 1, 85, 13, 1, 85, 14, 1, 85, 15,
            1, 85, 16, 1, 85, 18, 1, 85, 28, 1, 85, 29, 1, 85, 31, 1, 85, 33, 1, 85, 34,
            1, 85, 35, 1, 85, 36, 1, 85, 37, 1, 85, 39, 1, 85, 40, 1, 85, 41, 1, 85, 42,
            1, 85, 58, 1, 85, 59, 1, 85, 60, 1, 85, 61, 1, 85, 62, 1, 85, 63, 1, 85, 64,
            1, 85, 65, 1, 85, 67, 1, 85, 71, 1, 85, 72, 1, 85, 73, 1, 85, 74, 1, 85, 75,
            1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85, 79, 1, 85, 80, 1, 85, 81, 1, 85, 2,
            1, 93, 3, 1, 93, 4, 1, 93, 5, 1, 93, 6, 1, 93, 7, 1, 93, 10, 1, 93, 12, 1,
            93, 13, 1, 93, 14, 1, 93, 15, 1, 93, 16, 1, 93, 18, 1, 93, 28, 1, 93, 29, 1,
            93, 31, 1, 93, 33, 1, 93, 34, 1, 93, 35, 1, 93, 36, 1, 93, 37, 1, 93, 39, 1,
            93, 40, 1, 93, 41, 1, 93, 42, 1, 93, 58, 1, 93, 59, 1, 93, 60, 1, 93, 61, 1,
            93, 62, 1, 93, 63, 1, 93, 64, 1, 93, 65, 1, 93, 67, 1, 93, 71, 1, 93, 72, 1,
            93, 73, 1, 93, 74, 1, 93, 75, 1, 93, 76, 1, 93, 77, 1, 93, 78, 1, 93, 79, 1,
            93, 80, 1, 93, 81, 1, 93, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1,
            67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1,
            73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
            73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1,
            68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1,
            69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1,
            70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
            71, 34, 1, 65, 35, 1, 65, 63, 1, 65, 59, 1, 124, 2, 1, 79, 3, 1, 79, 4, 1,
            79, 5, 1, 79, 6, 1, 79, 7, 1, 79, 10, 1, 79, 12, 1, 79, 13, 1, 79, 14, 1, 79,
            15, 1, 79, 16, 1, 79, 18, 1, 79, 28, 1, 79, 29, 1, 79, 31, 1, 79, 33, 1, 79,
            34, 1, 79, 35, 1, 79, 36, 1, 79, 37, 1, 79, 39, 1, 79, 40, 1, 79, 41, 1, 79,
            42, 1, 79, 59, 1, 79, 60, 1, 79, 61, 1, 79, 63, 1, 79, 64, 1, 79, 65, 1, 79,
            71, 1, 79, 72, 1, 79, 73, 1, 79, 74, 1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79,
            78, 1, 79, 79, 1, 79, 80, 1, 79, 81, 1, 79, 34, 1, 66, 35, 1, 66, 36, 1, 66,
            37, 1, 66, 63, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
            76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 71, 1, 72,
            72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
            35, 1, 64, 63, 1, 64, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 63, 1, 67,
            71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 73,
            35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
            74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 68, 35, 1, 68,
            36, 1, 68, 37, 1, 68, 63, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
            75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69,
            71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70,
            35, 1, 70, 36, 1, 70, 37, 1, 70, 63, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
            74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
            63, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
            2, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84, 10, 1, 84, 12, 1,
            84, 13, 1, 84, 14, 1, 84, 15, 1, 84, 16, 1, 84, 18, 1, 84, 28, 1, 84, 29, 1,
            84, 31, 1, 84, 33, 1, 84, 34, 1, 84, 35, 1, 84, 36, 1, 84, 37, 1, 84, 39, 1,
            84, 40, 1, 84, 41, 1, 84, 42, 1, 84, 58, 1, 84, 59, 1, 84, 60, 1, 84, 61, 1,
            84, 62, 1, 84, 63, 1, 84, 64, 1, 84, 65, 1, 84, 67, 1, 84, 71, 1, 84, 72, 1,
            84, 73, 1, 84, 74, 1, 84, 75, 1, 84, 76, 1, 84, 77, 1, 84, 78, 1, 84, 79, 1,
            84, 80, 1, 84, 81, 1, 84, 2, 1, 83, 3, 1, 83, 4, 1, 83, 5, 1, 83, 6, 1, 83,
            7, 1, 83, 10, 1, 83, 12, 1, 83, 13, 1, 83, 14, 1, 83, 15, 1, 83, 16, 1, 83,
            18, 1, 83, 28, 1, 83, 29, 1, 83, 31, 1, 83, 33, 1, 83, 34, 1, 83, 35, 1, 83,
            36, 1, 83, 37, 1, 83, 39, 1, 83, 40, 1, 83, 41, 1, 83, 42, 1, 83, 58, 1, 83,
            59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64, 1, 83, 65, 1, 83,
            67, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1, 83, 74, 1, 83, 75, 1, 83, 76, 1, 83,
            77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1, 83, 81, 1, 83, 63, 1, 199, 63, 1,
            123, 64, 1, 123, 35, 1, 64, 63, 1, 64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36,
            1, 66, 37, 1, 66, 63, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74,
            1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63,
            1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76,
            1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63,
            1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
            1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 63,
            1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
            1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 63, 1, 68, 64, 1, 68, 71,
            1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35,
            1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73,
            1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
            1, 70, 63, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75,
            1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63, 1, 71, 64,
            1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2,
            1, 94, 3, 1, 94, 4, 1, 94, 5, 1, 94, 6, 1, 94, 7, 1, 94, 10, 1, 94, 12, 1,
            94, 13, 1, 94, 14, 1, 94, 15, 1, 94, 16, 1, 94, 18, 1, 94, 28, 1, 94, 29, 1,
            94, 31, 1, 94, 33, 1, 94, 34, 1, 94, 35, 1, 94, 36, 1, 94, 37, 1, 94, 39, 1,
            94, 40, 1, 94, 41, 1, 94, 42, 1, 94, 58, 1, 94, 59, 1, 94, 60, 1, 94, 61, 1,
            94, 62, 1, 94, 63, 1, 94, 64, 1, 94, 65, 1, 94, 67, 1, 94, 71, 1, 94, 72, 1,
            94, 73, 1, 94, 74, 1, 94, 75, 1, 94, 76, 1, 94, 77, 1, 94, 78, 1, 94, 79, 1,
            94, 80, 1, 94, 81, 1, 94, 2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77,
            7, 1, 77, 10, 1, 77, 12, 1, 77, 13, 1, 77, 14, 1, 77, 15, 1, 77, 16, 1, 77,
            18, 1, 77, 28, 1, 77, 29, 1, 77, 31, 1, 77, 33, 1, 77, 34, 1, 77, 35, 1, 77,
            36, 1, 77, 37, 1, 77, 39, 1, 77, 40, 1, 77, 41, 1, 77, 42, 1, 77, 59, 1, 77,
            60, 1, 77, 61, 1, 77, 63, 1, 77, 64, 1, 77, 65, 1, 77, 71, 1, 77, 72, 1, 77,
            73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77, 77, 1, 77, 78, 1, 77, 79, 1, 77,
            80, 1, 77, 81, 1, 77, 42, 1, 196, 34, 1, 65, 35, 1, 65, 42, 1, 65, 34, 1, 66,
            35, 1, 66, 36, 1, 66, 37, 1, 66, 42, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
            74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72,
            42, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
            77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 42, 1, 73,
            71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73,
            78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 42, 1, 67, 71, 1, 67,
            72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68,
            36, 1, 68, 37, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
            75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 42, 1, 69,
            71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70,
            35, 1, 70, 36, 1, 70, 37, 1, 70, 42, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
            74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
            42, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
            35, 1, 64, 42, 1, 64, 34, 1, 65, 35, 1, 65, 40, 1, 65, 34, 1, 66, 35, 1, 66,
            36, 1, 66, 37, 1, 66, 40, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
            75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 40, 1, 72,
            71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
            78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 40, 1, 73, 71, 1, 73,
            72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73,
            34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 40, 1, 67, 71, 1, 67, 72, 1, 67,
            73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68,
            37, 1, 68, 40, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68,
            76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 40, 1, 69, 71, 1, 69,
            72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70,
            36, 1, 70, 37, 1, 70, 40, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
            75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 40, 1, 71,
            71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64,
            40, 1, 64, 39, 1, 82, 41, 1, 82, 42, 1, 82, 34, 1, 65, 35, 1, 65, 39, 1, 65,
            41, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 39, 1, 66,
            41, 1, 66, 42, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
            76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 39, 1, 72, 41, 1, 72,
            42, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
            77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 39, 1, 73,
            41, 1, 73, 42, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
            76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
            39, 1, 67, 41, 1, 67, 42, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
            75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 39, 1, 68,
            41, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68,
            76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 39, 1, 69, 41, 1, 69,
            42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69,
            34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 39, 1, 70, 41, 1, 70, 42, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71,
            35, 1, 71, 36, 1, 71, 37, 1, 71, 39, 1, 71, 41, 1, 71, 42, 1, 71, 71, 1, 71,
            72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 39, 1, 64,
            41, 1, 64, 42, 1, 64, 2, 1, 11, 3, 1, 11, 10, 1, 11, 12, 1, 11, 13, 1, 11,
            16, 1, 11, 59, 1, 11, 64, 1, 11, 65, 1, 11, 2, 1, 100, 3, 1, 100, 10, 1, 100,
            12, 1, 100, 13, 1, 100, 16, 1, 100, 59, 1, 100, 64, 1, 100, 65, 1, 100, 2, 1,
            115, 3, 1, 115, 4, 1, 115, 5, 1, 115, 6, 1, 115, 7, 1, 115, 9, 1, 115, 10, 1,
            115, 12, 1, 115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 64, 1, 115, 65, 1, 115,
            2, 1, 65, 3, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65,
            34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66,
            12, 1, 66, 13, 1, 66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66,
            37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
            75, 1, 66, 76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72,
            16, 1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72,
            65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
            77, 1, 72, 78, 1, 72, 2, 1, 73, 3, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73,
            16, 1, 73, 18, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73,
            65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73,
            77, 1, 73, 78, 1, 73, 2, 1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67,
            16, 1, 67, 18, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67,
            65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67,
            2, 1, 68, 3, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68,
            34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68,
            72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3, 1, 69,
            10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1, 69, 35, 1, 69,
            36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69,
            74, 1, 69, 75, 1, 69, 76, 1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70,
            13, 1, 70, 16, 1, 70, 18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70,
            64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
            76, 1, 70, 2, 1, 71, 3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71,
            18, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71,
            71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64,
            3, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1, 64,
            64, 1, 64, 65, 1, 64, 2, 1, 116, 3, 1, 116, 4, 1, 116, 5, 1, 116, 6, 1, 116,
            7, 1, 116, 9, 1, 116, 10, 1, 116, 12, 1, 116, 13, 1, 116, 16, 1, 116, 59, 1,
            116, 64, 1, 116, 65, 1, 116, 2, 1, 12, 3, 1, 12, 10, 1, 12, 12, 1, 12, 13, 1,
            12, 16, 1, 12, 59, 1, 12, 64, 1, 12, 65, 1, 12, 2, 1, 102, 3, 1, 102, 10, 1,
            102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 65, 1, 102, 2, 1, 101, 3, 1, 101,
            10, 1, 101, 12, 1, 101, 13, 1, 101, 16, 1, 101, 59, 1, 101, 64, 1, 101, 65,
            1, 101, 3, 1, 14, 4, 1, 14, 5, 1, 14, 6, 1, 14, 7, 1, 14, 9, 1, 14, 10, 1,
            14, 12, 1, 14, 13, 1, 14, 16, 1, 14, 59, 1, 14, 65, 1, 14, 2, 1, 65, 3, 1,
            65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1,
            65, 59, 1, 65, 64, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1,
            66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1,
            66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
            66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 18, 1,
            72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1,
            72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
            72, 2, 1, 73, 3, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1,
            73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1,
            73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1,
            73, 2, 1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1,
            67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1,
            67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3, 1,
            68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
            68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12, 1,
            69, 13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1,
            69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1,
            69, 76, 1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1,
            70, 18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1,
            70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1,
            71, 3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1,
            71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1,
            71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64, 3, 1, 64, 10, 1,
            64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1,
            64, 2, 1, 102, 3, 1, 102, 10, 1, 102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 59,
            1, 102, 3, 1, 15, 4, 1, 15, 5, 1, 15, 6, 1, 15, 7, 1, 15, 9, 1, 15, 10, 1,
            15, 12, 1, 15, 13, 1, 15, 16, 1, 15, 59, 1, 15, 65, 1, 15, 55, 1, 17, 58, 1,
            17, 55, 1, 18, 58, 1, 18, 55, 1, 19, 58, 1, 19, 55, 1, 20, 58, 1, 20, 55, 1,
            21, 58, 1, 21, 55, 1, 22, 58, 1, 22, 3, 1, 118, 4, 1, 118, 5, 1, 118, 6, 1,
            118, 7, 1, 118, 10, 1, 118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 59, 1, 118,
            65, 1, 118, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16, 10, 1, 16, 12,
            1, 16, 13, 1, 16, 16, 1, 16, 59, 1, 16, 3, 1, 65, 4, 1, 65, 5, 1, 65, 6, 1,
            65, 7, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1,
            65, 59, 1, 65, 3, 1, 66, 4, 1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66,
            12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
            59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
            3, 1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72, 13,
            1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71,
            1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78,
            1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 10, 1, 73, 12, 1,
            73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1,
            73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
            73, 78, 1, 73, 3, 1, 67, 4, 1, 67, 5, 1, 67, 6, 1, 67, 7, 1, 67, 10, 1, 67,
            12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
            59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67,
            3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7, 1, 68, 10, 1, 68, 12, 1, 68, 13,
            1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71,
            1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 4, 1,
            69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69,
            34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1, 69, 72, 1, 69,
            73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6,
            1, 70, 7, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35,
            1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
            1, 70, 75, 1, 70, 76, 1, 70, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1,
            71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1,
            71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
            71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1, 64, 10, 1, 64,
            12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 3, 1, 119, 4, 1, 119,
            5, 1, 119, 6, 1, 119, 7, 1, 119, 10, 1, 119, 12, 1, 119, 13, 1, 119, 16, 1,
            119, 59, 1, 119, 65, 1, 119, 3, 1, 13, 10, 1, 13, 12, 1, 13, 13, 1, 13, 16,
            1, 13, 59, 1, 13, 65, 1, 13, 3, 1, 103, 10, 1, 103, 12, 1, 103, 13, 1, 103,
            16, 1, 103, 59, 1, 103, 65, 1, 103, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1,
            23, 59, 1, 23, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1,
            65, 59, 1, 65, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1,
            66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1,
            66, 75, 1, 66, 76, 1, 66, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1,
            72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1,
            72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 10, 1, 73, 12, 1,
            73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1,
            73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
            73, 78, 1, 73, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1,
            67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
            67, 75, 1, 67, 76, 1, 67, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1,
            68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
            68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1,
            69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1, 69, 72, 1,
            69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 10, 1, 70, 12, 1, 70, 13, 1,
            70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1,
            70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 10, 1, 71, 12, 1,
            71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1,
            71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 10, 1,
            64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 10, 1, 105, 12, 1,
            105, 13, 1, 105, 16, 1, 105, 59, 1, 105, 65, 1, 105, 12, 1, 122, 13, 1, 122,
            16, 1, 122, 59, 1, 122, 64, 1, 122, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1,
            65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1,
            66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1,
            66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72, 16, 1,
            72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1,
            72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
            72, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1,
            73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1,
            73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1,
            67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1,
            67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1,
            68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1,
            68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13, 1,
            69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1,
            69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 12, 1,
            70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1,
            70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
            70, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
            71, 76, 1, 71, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1,
            64, 12, 1, 124, 13, 1, 124, 16, 1, 124, 59, 1, 124, 12, 1, 123, 13, 1, 123,
            16, 1, 123, 59, 1, 123, 64, 1, 123, 12, 1, 24, 13, 1, 24, 16, 1, 24, 59, 1,
            24, 65, 1, 24, 12, 1, 107, 13, 1, 107, 16, 1, 107, 59, 1, 107, 65, 1, 107,
            13, 1, 25, 16, 1, 25, 59, 1, 25, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65,
            59, 1, 65, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
            59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
            13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72,
            71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
            78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
            59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73,
            77, 1, 73, 78, 1, 73, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67,
            37, 1, 67, 59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67,
            76, 1, 67, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
            59, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
            13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69,
            71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 13, 1, 70,
            16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1, 70,
            72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 13, 1, 71, 16, 1, 71,
            34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71,
            73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 13, 1, 64, 16, 1, 64, 35, 1, 64,
            59, 1, 64, 13, 1, 109, 16, 1, 109, 59, 1, 109, 65, 1, 109, 16, 1, 125, 59, 1,
            125, 64, 1, 125, 65, 1, 125, 16, 1, 28, 59, 1, 28, 64, 1, 28, 65, 1, 28, 16,
            1, 29, 59, 1, 29, 64, 1, 29, 65, 1, 29, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34,
            1, 65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34,
            1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72,
            1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16,
            1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71,
            1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78,
            1, 72, 14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37,
            1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75,
            1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67, 16, 1, 67, 34,
            1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72,
            1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16,
            1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71,
            1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15,
            1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64,
            1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14,
            1, 70, 15, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59,
            1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
            1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37,
            1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75,
            1, 71, 76, 1, 71, 14, 1, 64, 15, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64,
            1, 64, 16, 1, 128, 59, 1, 128, 64, 1, 128, 65, 1, 128, 16, 1, 27, 59, 1, 27,
            64, 1, 27, 65, 1, 27, 16, 1, 127, 59, 1, 127, 16, 1, 126, 59, 1, 126, 64, 1,
            126, 65, 1, 126, 16, 1, 26, 59, 1, 26, 65, 1, 26, 16, 1, 111, 59, 1, 111, 65,
            1, 111, 59, 1, 130, 65, 1, 130, 59, 1, 131, 65, 1, 131, 59, 1, 30, 65, 1, 30,
            59, 1, 113, 65, 1, 113, 59, 1, 10, 65, 1, 10, 3, 1, 16, 4, 1, 16, 5, 1, 16,
            6, 1, 16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16, 1, 16, 65, 1, 16, 3,
            1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1,
            65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 3, 1, 66, 4, 1, 66, 5, 1, 66,
            6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66,
            35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
            74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7,
            1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36,
            1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75,
            1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1,
            73, 7, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
            73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1,
            73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4, 1, 67, 5, 1, 67,
            6, 1, 67, 7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67,
            35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7,
            1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36,
            1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
            1, 68, 76, 1, 68, 3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 10, 1,
            69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1,
            69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
            69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 10, 1, 70, 12, 1, 70,
            13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1, 71,
            4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16,
            1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72,
            1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1,
            64, 6, 1, 64, 7, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1,
            64, 65, 1, 64, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 65, 1, 23, 10, 1,
            65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 10, 1,
            66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
            66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
            66, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1,
            72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
            72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1,
            73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1,
            73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 10, 1,
            67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
            67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
            67, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1,
            68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1,
            68, 76, 1, 68, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1,
            69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1,
            69, 75, 1, 69, 76, 1, 69, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1,
            70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1,
            71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1,
            71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 10, 1, 64, 12, 1, 64, 13, 1,
            64, 16, 1, 64, 35, 1, 64, 65, 1, 64, 12, 1, 122, 13, 1, 122, 16, 1, 122, 64,
            1, 122, 65, 1, 122, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65,
            64, 1, 65, 65, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
            36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
            74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72,
            35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72,
            73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 12, 1, 73,
            13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73,
            65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73,
            77, 1, 73, 78, 1, 73, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67,
            36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68,
            35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68,
            73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13, 1, 69, 16, 1, 69,
            34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69,
            72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 12, 1, 70, 13, 1, 70,
            16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 12, 1, 71,
            13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71,
            65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
            12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 12, 1, 124,
            13, 1, 124, 16, 1, 124, 65, 1, 124, 12, 1, 123, 13, 1, 123, 16, 1, 123, 64,
            1, 123, 65, 1, 123, 13, 1, 25, 16, 1, 25, 65, 1, 25, 13, 1, 65, 16, 1, 65,
            34, 1, 65, 35, 1, 65, 65, 1, 65, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
            36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
            75, 1, 66, 76, 1, 66, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72,
            37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
            76, 1, 72, 77, 1, 72, 78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73,
            36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73,
            75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 13, 1, 67, 16, 1, 67, 34, 1, 67,
            35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68,
            36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
            75, 1, 68, 76, 1, 68, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69,
            37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
            76, 1, 69, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70,
            65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
            13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71,
            71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 13, 1, 64,
            16, 1, 64, 35, 1, 64, 65, 1, 64, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65,
            35, 1, 65, 64, 1, 65, 65, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66,
            35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66,
            73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72,
            34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72,
            72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
            14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
            64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
            76, 1, 73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67,
            35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67,
            73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68,
            34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68,
            72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69,
            16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69,
            71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70,
            15, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70,
            65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
            14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
            64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
            76, 1, 71, 14, 1, 64, 15, 1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64,
            16, 1, 127, 65, 1, 127, 59, 1, 135, 21, 1, 136, 21, 1, 137, 64, 1, 32, 65, 1,
            32, 64, 1, 139, 65, 1, 139, 65, 1, 141, 64, 1, 140, 65, 1, 140, 65, 1, 31, 3,
            1, 34, 64, 1, 34, 65, 1, 34, 3, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65,
            1, 65, 3, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66, 65,
            1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3,
            1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71,
            1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78,
            1, 72, 3, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65,
            1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77,
            1, 73, 78, 1, 73, 3, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64,
            1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
            1, 67, 3, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65,
            1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 3,
            1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71,
            1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 34,
            1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72,
            1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1, 71, 34, 1, 71, 35,
            1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73,
            1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 3, 1, 64, 35, 1, 64, 64, 1, 64, 65,
            1, 64, 3, 1, 142, 64, 1, 142, 65, 1, 142, 3, 1, 144, 65, 1, 144, 3, 1, 143,
            64, 1, 143, 65, 1, 143, 65, 1, 23, 34, 1, 65, 35, 1, 65, 65, 1, 65, 34, 1,
            66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1,
            66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
            72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
            72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1,
            73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
            73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1,
            67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1,
            68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65, 1,
            69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1,
            70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
            71, 35, 1, 64, 65, 1, 64, 65, 1, 33, 65, 1, 35, 28, 1, 49, 29, 1, 49, 31, 1,
            49, 33, 1, 49, 59, 1, 49, 60, 1, 49, 61, 1, 49, 64, 1, 49, 65, 1, 49, 70, 1,
            49, 59, 1, 170, 64, 1, 170, 59, 1, 172, 59, 1, 171, 64, 1, 171, 28, 1, 51,
            29, 1, 51, 31, 1, 51, 33, 1, 51, 59, 1, 51, 60, 1, 51, 61, 1, 51, 64, 1, 51,
            65, 1, 51, 70, 1, 51, 28, 1, 50, 29, 1, 50, 31, 1, 50, 33, 1, 50, 59, 1, 50,
            60, 1, 50, 61, 1, 50, 64, 1, 50, 65, 1, 50, 70, 1, 50, 28, 1, 40, 29, 1, 40,
            31, 1, 40, 33, 1, 40, 59, 1, 40, 64, 1, 40, 28, 1, 38, 29, 1, 38, 31, 1, 38,
            33, 1, 38, 59, 1, 38, 64, 1, 38, 28, 1, 39, 29, 1, 39, 31, 1, 39, 33, 1, 39,
            59, 1, 39, 64, 1, 39, 28, 1, 41, 29, 1, 41, 31, 1, 41, 33, 1, 41, 59, 1, 41,
            64, 1, 41, 28, 1, 65, 29, 1, 65, 31, 1, 65, 33, 1, 65, 34, 1, 65, 35, 1, 65,
            59, 1, 65, 64, 1, 65, 28, 1, 66, 29, 1, 66, 31, 1, 66, 33, 1, 66, 34, 1, 66,
            35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66,
            73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 28, 1, 72, 29, 1, 72, 31, 1, 72,
            33, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72,
            71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
            78, 1, 72, 28, 1, 73, 29, 1, 73, 31, 1, 73, 33, 1, 73, 34, 1, 73, 35, 1, 73,
            36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
            74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 28, 1, 67, 29, 1, 67,
            31, 1, 67, 33, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67,
            64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67,
            28, 1, 68, 29, 1, 68, 31, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68,
            37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
            75, 1, 68, 76, 1, 68, 28, 1, 69, 29, 1, 69, 31, 1, 69, 33, 1, 69, 34, 1, 69,
            35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69,
            73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 28, 1, 70, 29, 1, 70, 31, 1, 70,
            33, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 28, 1, 71,
            29, 1, 71, 31, 1, 71, 33, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
            59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
            76, 1, 71, 28, 1, 64, 29, 1, 64, 31, 1, 64, 33, 1, 64, 35, 1, 64, 59, 1, 64,
            64, 1, 64, 28, 1, 148, 29, 1, 148, 31, 1, 148, 33, 1, 148, 59, 1, 148, 64, 1,
            148, 28, 1, 149, 29, 1, 149, 31, 1, 149, 33, 1, 149, 59, 1, 149, 64, 1, 149,
            59, 1, 37, 64, 1, 37, 59, 1, 145, 64, 1, 145, 59, 1, 147, 59, 1, 146, 64, 1,
            146, 65, 1, 36, 65, 1, 42, 59, 1, 154, 64, 1, 154, 59, 1, 156, 59, 1, 155,
            64, 1, 155, 59, 1, 44, 64, 1, 44, 60, 1, 158, 60, 1, 159, 70, 1, 180, 70, 1,
            181, 31, 1, 53, 32, 1, 53, 38, 1, 53, 46, 1, 53, 48, 1, 53, 49, 1, 53, 50, 1,
            53, 51, 1, 53, 52, 1, 53, 53, 1, 53, 54, 1, 53, 55, 1, 53, 56, 1, 53, 57, 1,
            53, 58, 1, 53, 61, 1, 53, 62, 1, 53, 34, 1, 65, 35, 1, 65, 60, 1, 65, 34, 1,
            66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 60, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1,
            66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
            72, 60, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
            72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 60, 1,
            73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
            73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 60, 1, 67, 71, 1,
            67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 60, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1,
            68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 60, 1,
            69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1,
            70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 60, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 60, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
            71, 35, 1, 64, 60, 1, 64, 31, 1, 56, 32, 1, 56, 38, 1, 56, 46, 1, 56, 48, 1,
            56, 49, 1, 56, 50, 1, 56, 51, 1, 56, 52, 1, 56, 53, 1, 56, 54, 1, 56, 55, 1,
            56, 56, 1, 56, 57, 1, 56, 58, 1, 56, 61, 1, 56, 62, 1, 56, 65, 1, 189, 31, 1,
            58, 32, 1, 58, 38, 1, 58, 46, 1, 58, 48, 1, 58, 49, 1, 58, 50, 1, 58, 51, 1,
            58, 52, 1, 58, 53, 1, 58, 54, 1, 58, 55, 1, 58, 56, 1, 58, 57, 1, 58, 58, 1,
            58, 61, 1, 58, 62, 1, 58, 69, 1, 61, 82, 1, 61, 69, 1, 62, 82, 1, 62, 61, 1,
            186, 64, 1, 186, 61, 1, 60, 64, 1, 60, 34, 1, 65, 35, 1, 65, 61, 1, 65, 64,
            1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 61, 1, 66, 64, 1, 66, 71,
            1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35,
            1, 72, 36, 1, 72, 37, 1, 72, 61, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73,
            1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35,
            1, 73, 36, 1, 73, 37, 1, 73, 61, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73,
            1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35,
            1, 67, 36, 1, 67, 37, 1, 67, 61, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73,
            1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37,
            1, 68, 61, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
            1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 61, 1, 69, 64,
            1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34,
            1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 61, 1, 70, 64, 1, 70, 71, 1, 70, 72,
            1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36,
            1, 71, 37, 1, 71, 61, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74,
            1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 61, 1, 64, 64, 1, 64, 69, 1, 63, 82,
            1, 63, 61, 1, 188, 61, 1, 187, 64, 1, 187, 31, 1, 57, 32, 1, 57, 38, 1, 57,
            46, 1, 57, 48, 1, 57, 49, 1, 57, 50, 1, 57, 51, 1, 57, 52, 1, 57, 53, 1, 57,
            54, 1, 57, 55, 1, 57, 56, 1, 57, 57, 1, 57, 58, 1, 57, 61, 1, 57, 62, 1, 57,
            31, 1, 176, 32, 1, 176, 38, 1, 176, 46, 1, 176, 48, 1, 176, 49, 1, 176, 50,
            1, 176, 51, 1, 176, 52, 1, 176, 53, 1, 176, 54, 1, 176, 55, 1, 176, 56, 1,
            176, 57, 1, 176, 58, 1, 176, 61, 1, 176, 62, 1, 176, 31, 1, 59, 32, 1, 59,
            38, 1, 59, 46, 1, 59, 48, 1, 59, 49, 1, 59, 50, 1, 59, 51, 1, 59, 52, 1, 59,
            53, 1, 59, 54, 1, 59, 55, 1, 59, 56, 1, 59, 57, 1, 59, 58, 1, 59, 61, 1, 59,
            62, 1, 59, 31, 1, 177, 32, 1, 177, 38, 1, 177, 46, 1, 177, 48, 1, 177, 49, 1,
            177, 50, 1, 177, 51, 1, 177, 52, 1, 177, 53, 1, 177, 54, 1, 177, 55, 1, 177,
            56, 1, 177, 57, 1, 177, 58, 1, 177, 61, 1, 177, 62, 1, 177, 0, 1, 52, 19, 1,
            52, 22, 1, 52, 24, 1, 52, 25, 1, 52, 31, 1, 52, 32, 1, 52, 38, 1, 52, 41, 1,
            52, 43, 1, 52, 44, 1, 52, 45, 1, 52, 46, 1, 52, 48, 1, 52, 49, 1, 52, 50, 1,
            52, 51, 1, 52, 52, 1, 52, 53, 1, 52, 54, 1, 52, 55, 1, 52, 56, 1, 52, 57, 1,
            52, 58, 1, 52, 61, 1, 52, 62, 1, 52, 85, 1, 52, 31, 1, 55, 32, 1, 55, 38, 1,
            55, 46, 1, 55, 48, 1, 55, 49, 1, 55, 50, 1, 55, 51, 1, 55, 52, 1, 55, 53, 1,
            55, 54, 1, 55, 55, 1, 55, 56, 1, 55, 57, 1, 55, 58, 1, 55, 61, 1, 55, 62, 1,
            55, 31, 1, 183, 32, 1, 183, 38, 1, 183, 46, 1, 183, 48, 1, 183, 49, 1, 183,
            50, 1, 183, 51, 1, 183, 52, 1, 183, 53, 1, 183, 54, 1, 183, 55, 1, 183, 56,
            1, 183, 57, 1, 183, 58, 1, 183, 61, 1, 183, 62, 1, 183, 31, 1, 184, 32, 1,
            184, 38, 1, 184, 46, 1, 184, 48, 1, 184, 49, 1, 184, 50, 1, 184, 51, 1, 184,
            52, 1, 184, 53, 1, 184, 54, 1, 184, 55, 1, 184, 56, 1, 184, 57, 1, 184, 58,
            1, 184, 61, 1, 184, 62, 1, 184, 31, 1, 54, 32, 1, 54, 38, 1, 54, 46, 1, 54,
            48, 1, 54, 49, 1, 54, 50, 1, 54, 51, 1, 54, 52, 1, 54, 53, 1, 54, 54, 1, 54,
            55, 1, 54, 56, 1, 54, 57, 1, 54, 58, 1, 54, 61, 1, 54, 62, 1, 54, 0, 1, 43,
            19, 1, 43, 22, 1, 43, 24, 1, 43, 25, 1, 43, 43, 1, 43, 44, 1, 43, 45, 1, 43,
            85, 1, 43, 61, 1, 46, 64, 1, 46, 61, 1, 163, 64, 1, 163, 61, 1, 165, 61, 1,
            164, 64, 1, 164, 0, 1, 45, 19, 1, 45, 22, 1, 45, 24, 1, 45, 25, 1, 45, 43, 1,
            45, 44, 1, 45, 45, 1, 45, 85, 1, 45, 61, 1, 173, 64, 1, 173, 61, 1, 174, 64,
            1, 174, 61, 1, 48, 64, 1, 48, 61, 1, 167, 64, 1, 167, 61, 1, 169, 61, 1, 168,
            64, 1, 168, 0, 1, 47, 19, 1, 47, 22, 1, 47, 24, 1, 47, 25, 1, 47, 43, 1, 47,
            44, 1, 47, 45, 1, 47, 85, 1, 47, 0, 1, 95, 19, 1, 95, 22, 1, 95, 24, 1, 95,
            25, 1, 95, 43, 1, 95, 44, 1, 95, 45, 1, 95, 85, 1, 95, 0, 1, 1, 19, 1, 1, 22,
            1, 1, 24, 1, 1, 25, 1, 1, 43, 1, 1, 44, 1, 1, 45, 1, 1, 85, 1, 1, 0, 1, 2,
            19, 1, 2, 22, 1, 2, 24, 1, 2, 25, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1, 2, 85, 1,
            2, 0, 1, 3, 19, 1, 3, 22, 1, 3, 24, 1, 3, 25, 1, 3, 43, 1, 3, 44, 1, 3, 45,
            1, 3, 85, 1, 3, 0, 1, 4, 19, 1, 4, 22, 1, 4, 24, 1, 4, 25, 1, 4, 43, 1, 4,
            44, 1, 4, 45, 1, 4, 85, 1, 4, 0, 1, 5, 19, 1, 5, 22, 1, 5, 24, 1, 5, 25, 1,
            5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 85, 1, 5, 0, 1, 6, 19, 1, 6, 22, 1, 6, 24,
            1, 6, 25, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 85, 1, 6, 0, 1, 7, 19, 1, 7,
            22, 1, 7, 24, 1, 7, 25, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 85, 1, 7, 0, 1,
            8, 19, 1, 8, 22, 1, 8, 24, 1, 8, 25, 1, 8, 43, 1, 8, 44, 1, 8, 45, 1, 8, 85,
            1, 8, 0, 1, 9, 19, 1, 9, 22, 1, 9, 24, 1, 9, 25, 1, 9, 43, 1, 9, 44, 1, 9,
            45, 1, 9, 85, 1, 9, 0, 1, 96, 19, 1, 96, 22, 1, 96, 24, 1, 96, 25, 1, 96, 43,
            1, 96, 44, 1, 96, 45, 1, 96, 85, 1, 96, 85, 1, 0,
        ],
        reduce_offsets: &[
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0,
            0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 3, 6, 6, 6, 6, 6, 9, 12, 12, 12,
            12, 12, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15, 15,
            15, 15, 33, 51, 69, 87, 111, 147, 171, 186, 201, 204, 207, 240, 273, 273,
            276, 327, 345, 363, 369, 375, 387, 399, 408, 417, 426, 435, 435, 441, 447,
            447, 447, 447, 447, 447, 453, 453, 453, 453, 453, 453, 456, 462, 462, 465,
            465, 465, 468, 474, 480, 480, 480, 486, 489, 492, 495, 498, 501, 504, 639,
            648, 657, 660, 660, 786, 921, 1056, 1191, 1326, 1461, 1461, 1470, 1470, 1476,
            1476, 1602, 1635, 1674, 1800, 1926, 1932, 1944, 1950, 1962, 1965, 1971, 1980,
            2016, 2058, 2184, 2310, 2352, 2388, 2424, 2460, 2496, 2532, 2532, 2667, 2802,
            2835, 2874, 2907, 2940, 2973, 3006, 3006, 3015, 3018, 3018, 3144, 3177, 3216,
            3222, 3255, 3294, 3327, 3360, 3393, 3426, 3561, 3561, 3696, 3699, 3705, 3714,
            3750, 3792, 3834, 3870, 3906, 3942, 3978, 4014, 4014, 4149, 4275, 4278, 4287,
            4320, 4359, 4398, 4431, 4464, 4497, 4530, 4563, 4569, 4569, 4578, 4611, 4650,
            4689, 4722, 4755, 4788, 4821, 4854, 4860, 4869, 4884, 4923, 4968, 5013, 5052,
            5091, 5130, 5169, 5208, 5220, 5247, 5274, 5274, 5316, 5349, 5406, 5469, 5532,
            5589, 5646, 5703, 5760, 5817, 5847, 5889, 5916, 5937, 5964, 6000, 6033, 6090,
            6153, 6216, 6273, 6330, 6387, 6444, 6501, 6531, 6552, 6552, 6588, 6594, 6594,
            6600, 6600, 6606, 6606, 6612, 6612, 6618, 6618, 6624, 6657, 6657, 6687, 6723,
            6783, 6849, 6915, 6975, 7035, 7095, 7155, 7215, 7248, 7281, 7302, 7323, 7338,
            7359, 7404, 7455, 7506, 7551, 7596, 7641, 7686, 7731, 7749, 7767, 7767, 7782,
            7803, 7848, 7899, 7950, 7995, 8040, 8085, 8130, 8175, 8193, 8205, 8220, 8235,
            8250, 8259, 8274, 8313, 8358, 8403, 8442, 8481, 8520, 8559, 8598, 8610, 8622,
            8622, 8634, 8646, 8658, 8679, 8724, 8775, 8826, 8871, 8916, 8961, 9006, 9051,
            9069, 9081, 9093, 9099, 9111, 9120, 9129, 9129, 9129, 9135, 9141, 9147, 9153,
            9159, 9159, 9189, 9225, 9285, 9351, 9417, 9477, 9537, 9597, 9657, 9717, 9750,
            9765, 9786, 9831, 9882, 9933, 9978, 10023, 10068, 10113, 10158, 10176, 10176,
            10191, 10212, 10257, 10308, 10359, 10404, 10449, 10494, 10539, 10584, 10602,
            10614, 10629, 10638, 10653, 10692, 10737, 10782, 10821, 10860, 10899, 10938,
            10977, 10989, 10989, 11010, 11055, 11106, 11157, 11202, 11247, 11292, 11337,
            11382, 11400, 11406, 11406, 11409, 11409, 11409, 11412, 11415, 11415, 11415,
            11421, 11427, 11430, 11436, 11439, 11439, 11439, 11448, 11463, 11502, 11547,
            11592, 11631, 11670, 11709, 11748, 11787, 11799, 11808, 11814, 11823, 11826,
            11835, 11868, 11907, 11946, 11979, 12012, 12045, 12078, 12111, 12117, 12120,
            12120, 12123, 12123, 12153, 12159, 12162, 12168, 12168, 12198, 12198, 12228,
            12246, 12246, 12264, 12264, 12282, 12300, 12324, 12372, 12426, 12480, 12528,
            12576, 12624, 12672, 12720, 12741, 12759, 12777, 12783, 12789, 12792, 12798,
            12798, 12801, 12801, 12801, 12804, 12804, 12810, 12813, 12819, 12819, 12825,
            12825, 12828, 12831, 12831, 12834, 12837, 12837, 12837, 12888, 12897, 12930,
            12969, 13008, 13041, 13074, 13107, 13140, 13173, 13179, 13179, 13230, 13233,
            13233, 13284, 13284, 13290, 13296, 13302, 13302, 13308, 13320, 13356, 13398,
            13440, 13476, 13512, 13548, 13584, 13620, 13629, 13635, 13638, 13644, 13644,
            13695, 13746, 13746, 13797, 13848, 13848, 13929, 13980, 14031, 14082, 14133,
            14160, 14160, 14160, 14166, 14172, 14175, 14181, 14181, 14208, 14208, 14208,
            14214, 14220, 14226, 14232, 14235, 14241, 14241, 14268, 14268, 14268, 14295,
            14295, 14322, 14322, 14349, 14349, 14376, 14376, 14403, 14403, 14430, 14430,
            14457, 14484, 14511, 14538, 14565, 14568,
        ],
    };
}
#[rustfmt::skip]
impl ::rusty_lr::parser::Parser for Parser {
    type Term = DslToken;
    type TermClass = TerminalClasses;
    type NonTerm = NonTerminals;
    type StateIndex = u16;
    type ReduceRules = u8;
    type Tables = Tables;
    const ERROR_USED: bool = false;
    const HAS_CONFLICTS: bool = false;
    const HAS_CHAINS: bool = true;
    const HAS_TERMINAL_FOLDS: bool = true;
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 1676usize] = [
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 7146825580544u64, 0u64, 7146825580544u64,
            0u64, 4398046511104u64, 0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64,
            18158522213136200956u64, 262027u64, 18158522213136200956u64, 262027u64,
            18158522213136200956u64, 262027u64, 18158522213136200956u64, 262027u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64,
            13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            13258605818557101308u64, 262019u64, 13258605818557101308u64, 262019u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 18158522213136200956u64, 262027u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 18158522213136200956u64, 262027u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 18158522213136200956u64, 262027u64,
            13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303502348u64, 3u64,
            576460752303502348u64, 3u64, 0u64, 0u64, 576460752303503100u64, 3u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503100u64, 3u64,
            576460752303502348u64, 3u64, 0u64, 0u64, 576460752303502348u64, 3u64,
            576460752303503096u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 576460752303503096u64, 2u64, 324259173170675712u64, 0u64,
            0u64, 0u64, 324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64,
            0u64, 0u64, 0u64, 324259173170675712u64, 0u64, 0u64, 0u64,
            324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64, 0u64,
            576460752303502584u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 576460752303502584u64, 2u64, 576460752303502344u64, 2u64,
            576460752303502344u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 576460752303502336u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303501312u64, 2u64,
            576460752303501312u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 576460752303497216u64, 2u64, 0u64, 0u64, 576460752303489024u64, 3u64,
            576460752303489024u64, 3u64, 576460752303489024u64, 3u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 576460752303489024u64, 3u64, 576460752303489024u64,
            3u64, 0u64, 0u64, 576460752303489024u64, 3u64, 576460752303489024u64, 2u64,
            576460752303489024u64, 2u64, 0u64, 0u64, 0u64, 0u64, 576460752303423488u64,
            2u64, 576460752303423488u64, 2u64, 576460752303423488u64, 2u64,
            576460752303423488u64, 2u64, 576460752303423488u64, 2u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2097152u64, 0u64, 2097152u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 3u64, 0u64, 3u64, 0u64, 0u64, 0u64, 3u64,
            0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 8u64, 3u64, 0u64, 0u64, 8u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64,
            4035225277666689024u64, 67u64, 576460752303423488u64, 1u64, 0u64, 0u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 4035225277666689024u64, 67u64, 0u64,
            0u64, 4035225277666689024u64, 67u64, 576460763846148096u64, 1u64, 0u64, 0u64,
            576460763846148096u64, 1u64, 0u64, 0u64, 576460763846148096u64, 1u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460763846148096u64, 1u64,
            576460763846148096u64, 1u64, 576460752303423488u64, 1u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 576460752303423488u64, 1u64, 0u64,
            0u64, 0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 576460752303423488u64, 1u64, 0u64,
            0u64, 576460752303423488u64, 1u64, 0u64, 0u64, 1152921504606846976u64, 0u64,
            1152921504606846976u64, 0u64, 0u64, 0u64, 0u64, 64u64, 0u64, 64u64, 0u64,
            0u64, 0u64, 0u64, 7493778955032330240u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 7493778955032330240u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            7493778955032330240u64, 0u64, 0u64, 0u64, 0u64, 262176u64, 0u64, 262176u64,
            2305843009213693952u64, 1u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 262176u64, 0u64, 0u64, 2305843009213693952u64, 1u64,
            0u64, 0u64, 7493778955032330240u64, 0u64, 7493778955032330240u64, 0u64, 0u64,
            0u64, 7493778955032330240u64, 0u64, 7493778955032330240u64, 0u64, 0u64, 0u64,
            7493842726761791489u64, 2097152u64, 7493778955032330240u64, 0u64,
            7493778955032330240u64, 0u64, 7493778955032330240u64, 0u64,
            7493778955032330240u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64,
            0u64, 0u64, 2305843009213693952u64, 1u64, 2305843009213693952u64, 1u64, 0u64,
            0u64, 2305843009213693952u64, 1u64, 0u64, 0u64, 61572706205697u64,
            2097152u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64, 1u64,
            2305843009213693952u64, 1u64, 2305843009213693952u64, 1u64,
            2305843009213693952u64, 1u64, 0u64, 0u64, 2305843009213693952u64, 1u64, 0u64,
            0u64, 61572706205697u64, 2097152u64, 0u64, 0u64, 0u64, 0u64,
            61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64,
            0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64,
            2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64,
            61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64,
            61572706205697u64, 2097152u64, 61572706205697u64, 2097152u64,
            61572706205697u64, 2097152u64, 61572706205697u64, 2097152u64, 0u64,
            2097152u64,
        ];
        static RULES: [u16; 838usize] = [
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 93u16,
            194u16, 195u16, 198u16, 0u16, 81u16, 91u16, 92u16, 88u16, 89u16, 90u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 79u16, 0u16, 0u16, 75u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 76u16, 77u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 86u16, 94u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 80u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 85u16, 0u16, 84u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 95u16, 78u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 12u16, 101u16, 0u16, 116u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 117u16, 13u16, 0u16, 102u16, 15u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 16u16, 18u16, 0u16, 19u16,
            0u16, 20u16, 0u16, 21u16, 0u16, 22u16, 0u16, 23u16, 119u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 120u16, 14u16, 104u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 106u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 25u16, 108u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 110u16, 0u16, 126u16, 29u16, 30u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 129u16, 28u16, 0u16, 127u16, 27u16, 112u16,
            0u16, 0u16, 131u16, 132u16, 31u16, 114u16, 11u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 137u16, 138u16, 0u16, 0u16,
            33u16, 140u16, 0u16, 141u16, 32u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 143u16, 0u16, 144u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 34u16, 0u16, 36u16, 0u16,
            50u16, 171u16, 0u16, 172u16, 0u16, 52u16, 0u16, 51u16, 41u16, 0u16, 39u16,
            0u16, 40u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 149u16, 150u16, 38u16, 146u16, 0u16, 147u16, 0u16, 37u16, 0u16, 0u16,
            43u16, 0u16, 155u16, 0u16, 156u16, 0u16, 45u16, 0u16, 159u16, 160u16, 0u16,
            181u16, 182u16, 0u16, 0u16, 54u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 57u16, 0u16, 0u16, 59u16, 0u16, 62u16, 63u16, 187u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            64u16, 0u16, 188u16, 0u16, 58u16, 177u16, 0u16, 60u16, 178u16, 0u16, 53u16,
            56u16, 184u16, 185u16, 55u16, 44u16, 0u16, 0u16, 47u16, 164u16, 0u16, 165u16,
            0u16, 46u16, 0u16, 0u16, 174u16, 175u16, 49u16, 168u16, 0u16, 169u16, 0u16,
            48u16, 0u16, 0u16, 96u16, 0u16, 2u16, 0u16, 3u16, 0u16, 4u16, 0u16, 5u16,
            0u16, 6u16, 0u16, 7u16, 8u16, 9u16, 10u16, 97u16, 1u16,
        ];
        let rule = RULES[state];
        if rule == 0 {
            return None;
        }
        let t = class as usize;
        if MASKS[state * 2usize + t / 64] & (1 << (t % 64)) != 0 {
            Some((rule - 1) as usize)
        } else {
            None
        }
    }
    const CLASS_CONTINUATIONS: bool = true;
    #[allow(long_running_const_eval)]
    const BATCH_ACTIONS: &'static [u32] = {
        static CELLS: [u32; 72906usize] = <Parser as ::rusty_lr::parser::Parser>::DIRECT
            .unwrap()
            .class_actions::<72906usize, 8961usize>(Parser::__CLASS_OFFSETS);
        &CELLS
    };
    #[allow(long_running_const_eval)]
    const CONTINUATIONS: &'static [u64] = {
        static NEXT: [u64; 25878usize] = <Parser as ::rusty_lr::parser::Parser>::DIRECT
            .unwrap()
            .class_pairs::<
                25878usize,
            >(
                Parser::__CLASS_OFFSETS,
                <Parser as ::rusty_lr::parser::Parser>::BATCH_ACTIONS,
            );
        &NEXT
    };
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 72906usize] = Parser::__ROWS
            .actions::<72906usize>(87usize);
        static GOTOS: [u16; 37286usize] = Parser::__ROWS.gotos::<37286usize>(103usize);
        Some(::rusty_lr::parser::table::DirectTables {
            width: 87usize,
            goto_width: 103usize,
            actions: &ACTIONS,
            gotos: &GOTOS,
            folds: Self::__ROWS.shift_term_folds,
        })
    };
    fn get_tables() -> &'static Tables {
        use ::rusty_lr::parser::table::{ChainStep, RuleInfo, ShiftTarget, StaticState};
        #[allow(long_running_const_eval)]
        static TABLES: Tables = {
            let names = Parser::__ROWS.rule_names;
            let lengths = Parser::__ROWS.rule_lengths;
            let mut rules = [RuleInfo {
                lhs: NonTerminals::from_usize(0),
                len: 0,
            }; 202usize];
            let mut i = 0;
            while i < 202usize {
                rules[i] = RuleInfo {
                    lhs: NonTerminals::from_usize(names[i] as usize),
                    len: lengths[i] as usize,
                };
                i += 1;
            }
            let mut states = [StaticState::Ordinary; 838usize];
            states[819usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[
                503, 504, 3, 659, 356, 2, 672, 334, 2, 700, 314, 2, 702, 343, 2, 709,
                710, 3, 735, 354, 5, 738, 345, 2, 742, 294, 2, 763, 256, 2, 800, 347, 2,
                808, 349, 2,
            ];
            const STEPS: &[u16] = &[
                59, 18, 32823, 20, 32823, 32823, 23, 2, 32823, 32823, 58, 65, 32824, 63,
                27, 32823, 9, 32823, 58, 32823, 58, 32823, 66, 32823, 36, 32823, 60,
                32823, 60,
            ];
            let mut steps = [ChainStep {
                expected: TerminalClasses::from_usize(0),
                target: ShiftTarget::new(0, false),
                next_offset: 0,
            }; 29usize];
            let mut cursor = 0usize;
            i = 0;
            while i < CHAINS.len() {
                let state = CHAINS[i] as usize;
                let exit = CHAINS[i + 1] as usize;
                let len = CHAINS[i + 2] as usize;
                states[state] = StaticState::Chain(cursor as u32);
                let mut offset = 0;
                while offset < len {
                    let raw = STEPS[cursor];
                    offset += 1;
                    steps[cursor] = ChainStep {
                        expected: TerminalClasses::from_usize((raw & 0x7fff) as usize),
                        target: ShiftTarget::new(
                            (if offset == len { exit } else { state }) as u16,
                            raw >> 15 != 0,
                        ),
                        next_offset: if offset == len { 0 } else { offset as u16 },
                    };
                    cursor += 1;
                }
                i += 3;
            }
            Tables {
                actions: ::rusty_lr::parser::table::PackedActions {
                    direct: <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap(),
                    rule_ids: &{
                        let mut ids = [0; 202usize];
                        let mut i = 0;
                        while i < 202usize {
                            ids[i] = i as u8;
                            i += 1;
                        }
                        ids
                    },
                },
                states: &{ states },
                rules: &{ rules },
                steps: &{ steps },
                terminal: TerminalClasses::from_usize,
                nonterminal: NonTerminals::from_usize,
            }
        };
        &TABLES
    }
    #[doc(hidden)]
    fn __rusty_lr_parser_version() -> (usize, usize, usize) {
        (5, 3, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 3, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 3, 0)
    }
}

// ==============================Generated Codes End===============================
        