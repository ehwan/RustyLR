
// ================================User Codes Begin================================
use crate::tokens::DslToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 84
# of states: 592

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
        {
            #[allow(unused_imports)]
            use ::rusty_lr::parser::semantic_value::count::Fallback as _;
            ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY
        },
    > as ::rusty_lr::parser::semantic_value::count::Storage<
        DslToken,
        __RustyLRAllocator,
    >>::List,
    Option<
        <::rusty_lr::parser::semantic_value::count::Select<
            {
                #[allow(unused_imports)]
                use ::rusty_lr::parser::semantic_value::count::Fallback as _;
                ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY
            },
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
        {
            #[allow(unused_imports)]
            use ::rusty_lr::parser::semantic_value::count::Fallback as _;
            ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY
        },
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
            {
                #[allow(unused_imports)]
                use ::rusty_lr::parser::semantic_value::count::Fallback as _;
                ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY
            },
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut alias = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut cond = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut cols = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut items = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut rows = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut cols = Self::__take__variant5::<false>(__data_stack);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(id) = tbl else { unreachable!() };
                let c = cols.map_or(0u64, |v| { v.len() as u64 });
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut w = Self::__take__variant3::<false>(__data_stack);
        let mut assigns = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut w = Self::__take__variant3::<false>(__data_stack);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut cols = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut cols = Self::__take__variant4::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut tbl = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut name = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut u = Self::__take__variant2::<false>(__data_stack);
        debug_assert!(__push_data);
        let __res = (|| -> Result<u64, ::rusty_lr::DefaultReduceActionError> {
            Ok({
                let DslToken::Ident(nid) = name else { unreachable!() };
                let DslToken::Ident(tid) = tbl else { unreachable!() };
                (u.is_some() as u64)
                    .wrapping_add(nid as u64)
                    .wrapping_add(tid as u64)
                    .wrapping_add({ cols.len() as u64 })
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut ret = Self::__take__variant3::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
        let mut params = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut ty = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut fields = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut vars = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut len = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 7);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut val = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        let mut iter = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut arms = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut body = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut p2 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut b = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_) | & __Data:: <
                __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut n = Self::__take__variant2::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut items = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut v = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut field = Self::__take__terminals::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut idx = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        __data_stack.truncate(__data_stack.len() - 1);
        let mut args = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = Self::__take__variant1::<false>(__data_stack);
        __data_stack.truncate(__data_stack.len() - 1);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                __Data:: < __RustyLRAllocator > ::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                __Data:: < __RustyLRAllocator > ::Empty))
            );
        }
        let __rustylr_allocator = *__data_stack.allocator();
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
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
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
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
                        (&::rusty_lr::parser::allocation::Leaf(__value)).copy_value()?,
                    )
                }
                Self::__variant5(__value) => {
                    Self::__variant5(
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
                        {
                            #[allow(unused_imports)]
                            use ::rusty_lr::parser::semantic_value::count::Fallback as _;
                            ::rusty_lr::parser::semantic_value::count::Probe::<
                                DslToken,
                            >::IS_COPY
                        },
                    > as ::rusty_lr::parser::semantic_value::count::Storage<
                        DslToken,
                        __RustyLRAllocator,
                    >>::List = <<::rusty_lr::parser::semantic_value::count::Select<
                        {
                            #[allow(unused_imports)]
                            use ::rusty_lr::parser::semantic_value::count::Fallback as _;
                            ::rusty_lr::parser::semantic_value::count::Probe::<
                                DslToken,
                            >::IS_COPY
                        },
                    > as ::rusty_lr::parser::semantic_value::count::Storage<
                        DslToken,
                        __RustyLRAllocator,
                    >>::List as ::rusty_lr::parser::semantic_value::Column<
                        _,
                    >>::empty_in(__rustylr_allocator);
                    __list.push_value(__elem)?;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
                    let new_len = data_stack.len() - pop_extra;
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
    "WhereClause?"]), (< ::rusty_lr::parser::semantic_value::count::Select < {
    #[allow(unused_imports)] use ::rusty_lr::parser::semantic_value::count::Fallback as
    _; ::rusty_lr::parser::semantic_value::count::Probe:: < DslToken > ::IS_COPY } > as
    ::rusty_lr::parser::semantic_value::count::Storage < DslToken, __RustyLRAllocator >>
    ::List,
    "<::rusty_lr::parser::semantic_value::count::Select<{#[allow(unused_imports)]use::rusty_lr::parser::semantic_value::count::Fallback as _; ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY}>as::rusty_lr::parser::semantic_value::count::Storage<DslToken, $allocator>>::List",
    false, & ["$sep(ident, comma, +)", "(lparen, $sep(ident, comma, +), rparen)"]),
    (Option < < ::rusty_lr::parser::semantic_value::count::Select < {
    #[allow(unused_imports)] use ::rusty_lr::parser::semantic_value::count::Fallback as
    _; ::rusty_lr::parser::semantic_value::count::Probe:: < DslToken > ::IS_COPY } > as
    ::rusty_lr::parser::semantic_value::count::Storage < DslToken, __RustyLRAllocator >>
    ::List >,
    "Option<<::rusty_lr::parser::semantic_value::count::Select<{#[allow(unused_imports)]use::rusty_lr::parser::semantic_value::count::Fallback as _; ::rusty_lr::parser::semantic_value::count::Probe::<DslToken>::IS_COPY}>as::rusty_lr::parser::semantic_value::count::Storage<DslToken, $allocator>>::List>",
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
            2147516502, 65536, 11436051, 12025878, 12386328, 12484633, 14352427,
            17891372, 18251821, 2147581953, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5341263, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            229415, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 229415, 393257, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 491562, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 786466, 917539, 852004, 983077, 2195515, 1081415,
            1769544, 1835081, 1900618, 1966155, 2031692, 1146957, 1704014, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 852004, 983077, 1081415, 1769544,
            1835081, 1900618, 1966155, 2031692, 1146957, 1704014, 1212495, 1572944,
            1638481, 884794, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 786466, 852004,
            983077, 1081415, 1769544, 1835081, 1900618, 1966155, 2031692, 1146957,
            1704014, 1212495, 1572944, 1638481, 2148499487, 1048608, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            1146957, 1704014, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1310778, 2162750, 2981955, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            1376290, 2490403, 852004, 983077, 2359367, 2555976, 2687049, 2752586,
            2818123, 2883660, 2424909, 2621518, 1212495, 1572944, 1638481, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 852004, 983077, 2359367, 2555976, 2687049, 2752586, 2818123, 2883660,
            2424909, 2621518, 1212495, 1572944, 1638481, 786466, 917539, 852004, 983077,
            1081415, 1769544, 1835081, 1900618, 1966155, 2031692, 1146957, 1704014,
            1212495, 1572944, 1638481, 1507392, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 786466, 917539, 852004,
            983077, 1081415, 1769544, 1835081, 1900618, 1966155, 2031692, 1146957,
            1704014, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 1704014,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 1704014,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 1704014,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 1704014,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 1704014,
            1212495, 1572944, 1638481, 2129979, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1376290, 2490403, 852004,
            983077, 2949183, 2359367, 2555976, 2687049, 2752586, 2818123, 2883660,
            2424909, 2621518, 1212495, 1572944, 1638481, 1507392, 2326587, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 2424909, 2621518, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 1376290, 852004, 983077, 2359367,
            2555976, 2687049, 2752586, 2818123, 2883660, 2424909, 2621518, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 2424909, 2621518, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            2424909, 2621518, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 2424909, 2621518,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 2424909, 2621518,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 2424909, 2621518,
            1212495, 1572944, 1638481, 2150498359, 3080256, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1376290,
            2490403, 852004, 983077, 2359367, 2555976, 2687049, 2752586, 2818123,
            2883660, 2424909, 2621518, 1212495, 1572944, 1638481, 3178559, 3276834,
            3866659, 852004, 983077, 3342407, 3539016, 3604553, 3670090, 3735627,
            3801164, 3407949, 3473486, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 852004,
            983077, 3342407, 3539016, 3604553, 3670090, 3735627, 3801164, 3407949,
            3473486, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3407949, 3473486,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            3407949, 3473486, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 3407949, 3473486,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3407949, 3473486,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3407949, 3473486,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3407949, 3473486,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3276834, 852004, 983077,
            3342407, 3539016, 3604553, 3670090, 3735627, 3801164, 3407949, 3473486,
            1212495, 1572944, 1638481, 3964962, 4554787, 852004, 983077, 4620328,
            4030535, 4227144, 4292681, 4358218, 4423755, 4489292, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077, 4030535,
            4227144, 4292681, 4358218, 4423755, 4489292, 4096077, 4161614, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 4096077, 4161614, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 3964962, 852004, 983077,
            4030535, 4227144, 4292681, 4358218, 4423755, 4489292, 4096077, 4161614,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4685858, 5275683, 852004,
            983077, 4751431, 4948040, 5013577, 5079114, 5144651, 5210188, 4816973,
            4882510, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077, 4751431,
            4948040, 5013577, 5079114, 5144651, 5210188, 4816973, 4882510, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 4816973, 4882510, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4816973, 4882510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4816973, 4882510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4816973, 4882510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4816973, 4882510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4816973, 4882510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 4685858, 852004, 983077,
            4751431, 4948040, 5013577, 5079114, 5144651, 5210188, 4816973, 4882510,
            1212495, 1572944, 1638481, 5439506, 5505058, 6094883, 852004, 983077,
            5570631, 5767240, 5832777, 5898314, 5963851, 6029388, 5636173, 5701710,
            1212495, 1572944, 1638481, 2152955959, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
            5570631, 5767240, 5832777, 5898314, 5963851, 6029388, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            5636173, 5701710, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5505058, 852004, 983077,
            5570631, 5767240, 5832777, 5898314, 5963851, 6029388, 5636173, 5701710,
            1212495, 1572944, 1638481, 6258752, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5341263, 6356994,
            2153873463, 6455354, 5439506, 6488064, 2154004481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 5341263,
            5439506, 786466, 917539, 852004, 983077, 1081415, 1769544, 1835081, 1900618,
            1966155, 2031692, 1146957, 1704014, 1212495, 1572944, 1638481, 6619200,
            131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
            688186, 720958, 5341263, 6684674, 2153873463, 6455354, 6815748, 6848517,
            6914054, 7045127, 6881284, 6946820, 6979592, 7012356, 7077892, 7110664,
            7143428, 2153873463, 6455354, 7274505, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 7340066, 7929891,
            852004, 983077, 7405639, 7602248, 7667785, 7733322, 7798859, 7864396,
            7471181, 7536718, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
            7405639, 7602248, 7667785, 7733322, 7798859, 7864396, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            7471181, 7536718, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 7471181, 7536718,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 7340066, 852004, 983077,
            7405639, 7602248, 7667785, 7733322, 7798859, 7864396, 7471181, 7536718,
            1212495, 1572944, 1638481, 6815748, 6848517, 6914054, 7045127, 8159235,
            131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
            688186, 720958, 786466, 917539, 852004, 983077, 1081415, 1769544, 1835081,
            1900618, 1966155, 2031692, 1146957, 1704014, 1212495, 1572944, 1638481,
            8290314, 8323083, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 8454156, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 786466,
            917539, 852004, 983077, 1081415, 1769544, 1835081, 1900618, 1966155, 2031692,
            1146957, 1704014, 1212495, 1572944, 1638481, 8585229, 8617995, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 8716302, 8749071, 8781858, 9371683, 852004, 983077, 8847431, 9044040,
            9109577, 9175114, 9240651, 9306188, 8912973, 8978510, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 852004, 983077, 8847431, 9044040, 9109577,
            9175114, 9240651, 9306188, 8912973, 8978510, 1212495, 1572944, 1638481,
            131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
            688186, 720958, 8912973, 8978510, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 8912973, 8978510, 1212495, 1572944, 1638481,
            131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
            688186, 720958, 8912973, 8978510, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            8912973, 8978510, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 8912973, 8978510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 8912973, 8978510,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 8781858, 852004, 983077,
            8847431, 9044040, 9109577, 9175114, 9240651, 9306188, 8912973, 8978510,
            1212495, 1572944, 1638481, 9535552, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 9699344, 2157215800,
            9764881, 2157281336, 6815748, 6848517, 6914054, 7045127, 2153873463, 6455354,
            10059785, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 7340066, 7929891, 852004, 983077, 7405639,
            7602248, 7667785, 7733322, 7798859, 7864396, 7471181, 7536718, 1212495,
            1572944, 1638481, 6815748, 6848517, 6914054, 7045127, 10190851, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 5505058, 6094883, 852004, 983077, 5570631, 5767240, 5832777, 5898314,
            5963851, 6029388, 5636173, 5701710, 1212495, 1572944, 1638481, 10289162,
            10321931, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 5505058, 6094883, 852004, 983077, 5570631,
            5767240, 5832777, 5898314, 5963851, 6029388, 5636173, 5701710, 1212495,
            1572944, 1638481, 10420288, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 5505058, 6094883, 852004,
            983077, 5570631, 5767240, 5832777, 5898314, 5963851, 6029388, 5636173,
            5701710, 1212495, 1572944, 1638481, 10518540, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 5505058, 6094883,
            852004, 983077, 5570631, 5767240, 5832777, 5898314, 5963851, 6029388,
            5636173, 5701710, 1212495, 1572944, 1638481, 10616845, 10649611, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 8716302, 8749071, 10715170, 11304995, 852004, 983077, 10780743,
            10977352, 11042889, 11108426, 11173963, 11239500, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077, 10780743,
            10977352, 11042889, 11108426, 11173963, 11239500, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            10846285, 10911822, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 10846285,
            10911822, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 10846285, 10911822,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 10715170, 852004, 983077,
            10780743, 10977352, 11042889, 11108426, 11173963, 11239500, 10846285,
            10911822, 1212495, 1572944, 1638481, 11403328, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 11501626,
            2159018039, 11567168, 2159018039, 11632699, 11730965, 11763770, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 11829307, 11927616, 11763770, 2159575095, 12124230, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            5505058, 6094883, 852004, 983077, 5570631, 5767240, 5832777, 5898314,
            5963851, 6029388, 5636173, 5701710, 1212495, 1572944, 1638481, 12255296,
            2159575095, 10190851, 10190851, 12517402, 2161704988, 2160066615, 2160099383,
            12648506, 12681278, 2160099383, 12648506, 12681278, 2160099383, 12648506,
            12681278, 12779584, 2160099383, 12648506, 12681278, 12877883, 13008924,
            13041693, 13107231, 13172769, 13074462, 13140000, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 13238306,
            13828131, 852004, 983077, 13303879, 13500488, 13566025, 13631562, 13697099,
            13762636, 13369421, 13434958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            852004, 983077, 13303879, 13500488, 13566025, 13631562, 13697099, 13762636,
            13369421, 13434958, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 13369421,
            13434958, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            13369421, 13434958, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 13369421,
            13434958, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 13369421, 13434958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 13369421, 13434958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 13369421, 13434958,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 13238306, 852004, 983077,
            13303879, 13500488, 13566025, 13631562, 13697099, 13762636, 13369421,
            13434958, 1212495, 1572944, 1638481, 13008924, 13041693, 13107231, 13172769,
            14090304, 2160066615, 14188603, 2159018039, 14319675, 2162032687, 14483520,
            2162032687, 2160099383, 12648506, 12681278, 14680123, 14712900, 2160099383,
            12648506, 12681278, 14843964, 131103, 163872, 196646, 14876718, 15204400,
            15925297, 15990834, 16121907, 16252980, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 2162393135, 2162425911, 14975042,
            2160099383, 12648506, 12681278, 15106118, 131103, 163872, 196646, 524341,
            557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 5505058, 6094883,
            852004, 983077, 15171649, 5570631, 5767240, 5832777, 5898314, 5963851,
            6029388, 5636173, 5701710, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 15269922,
            15859747, 852004, 983077, 14843964, 15335495, 15532104, 15597641, 15663178,
            15728715, 15794252, 15401037, 15466574, 1212495, 1572944, 1638481, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 852004, 983077, 15335495, 15532104, 15597641, 15663178, 15728715,
            15794252, 15401037, 15466574, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            15401037, 15466574, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
            1572944, 1638481, 131103, 163872, 196646, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103,
            163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
            720958, 15401037, 15466574, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            15401037, 15466574, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 15401037,
            15466574, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 15401037, 15466574,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 15401037, 15466574,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 15269922, 852004, 983077,
            15335495, 15532104, 15597641, 15663178, 15728715, 15794252, 15401037,
            15466574, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 15269922, 15859747,
            852004, 983077, 14843964, 15335495, 15532104, 15597641, 15663178, 15728715,
            15794252, 15401037, 15466574, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            15269922, 15859747, 852004, 983077, 14843964, 15335495, 15532104, 15597641,
            15663178, 15728715, 15794252, 15401037, 15466574, 1212495, 1572944, 1638481,
            131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
            688186, 720958, 5505058, 6094883, 852004, 983077, 5570631, 5767240, 5832777,
            5898314, 5963851, 6029388, 5636173, 5701710, 1212495, 1572944, 1638481,
            16220225, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 15269922, 15859747, 852004, 983077, 16318524,
            15335495, 15532104, 15597641, 15663178, 15728715, 15794252, 15401037,
            15466574, 1212495, 1572944, 1638481, 2163834935, 2163867704, 16482373,
            17203282, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 16547874, 17137699, 852004, 983077, 16613447,
            16810056, 16875593, 16941130, 17006667, 17072204, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077, 16613447,
            16810056, 16875593, 16941130, 17006667, 17072204, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1572944,
            1638481, 131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
            2148139065, 688186, 720958, 1212495, 1572944, 1638481, 131103, 163872,
            196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
            16678989, 16744526, 1212495, 1572944, 1638481, 131103, 163872, 196646,
            524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 16678989,
            16744526, 1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 16678989, 16744526,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 524341, 557110,
            2148073527, 2148106296, 2148139065, 688186, 720958, 16547874, 852004, 983077,
            16613447, 16810056, 16875593, 16941130, 17006667, 17072204, 16678989,
            16744526, 1212495, 1572944, 1638481, 2163834935, 2163867704, 17301568,
            2163834935, 2163867704, 17399869, 5505058, 6094883, 852004, 983077, 17498177,
            5570631, 5767240, 5832777, 5898314, 5963851, 6029388, 5636173, 5701710,
            1212495, 1572944, 1638481, 131103, 163872, 196646, 14876718, 15204400,
            15925297, 15990834, 16121907, 16252980, 524341, 557110, 2148073527,
            2148106296, 2148139065, 688186, 720958, 17629245, 17727529, 14843964,
            2165440567, 17989698, 2160099383, 12648506, 12681278, 18120768, 2165440567,
            18219069, 2165801015, 18350138, 2160099383, 12648506, 12681278, 18415675,
            18579520, 2165801015, 18677821, 2166227029, 18841665, 18907201, 18972737,
            19038273, 19103809, 19169345, 65536, 11436051, 12025878, 12386328, 12484633,
            14352427, 17891372, 18251821,
        ],
        shift_term_offsets: &[
            0, 1, 9, 10, 21, 31, 31, 32, 42, 42, 43, 43, 44, 54, 54, 55, 55, 55, 55, 55,
            55, 55, 65, 75, 91, 101, 114, 115, 125, 135, 149, 150, 151, 151, 161, 166,
            176, 179, 189, 189, 192, 202, 217, 227, 240, 255, 256, 266, 281, 291, 291,
            301, 301, 311, 314, 324, 329, 339, 344, 354, 359, 369, 374, 384, 389, 390,
            390, 400, 400, 416, 417, 418, 418, 428, 433, 443, 446, 456, 470, 480, 485,
            495, 498, 508, 513, 523, 528, 538, 543, 553, 558, 558, 559, 559, 560, 570,
            585, 586, 586, 586, 601, 611, 624, 634, 639, 649, 652, 662, 665, 675, 680,
            690, 695, 705, 710, 720, 725, 735, 740, 750, 764, 780, 790, 803, 813, 818,
            828, 831, 841, 844, 854, 859, 869, 874, 884, 889, 899, 904, 914, 919, 929,
            943, 953, 968, 978, 991, 1001, 1006, 1016, 1019, 1029, 1032, 1042, 1047,
            1057, 1062, 1072, 1077, 1087, 1092, 1102, 1107, 1117, 1131, 1131, 1131, 1147,
            1148, 1148, 1158, 1171, 1181, 1186, 1196, 1199, 1209, 1212, 1222, 1227, 1237,
            1242, 1252, 1257, 1267, 1272, 1282, 1287, 1297, 1311, 1311, 1311, 1312, 1323,
            1323, 1324, 1326, 1327, 1327, 1328, 1329, 1340, 1356, 1357, 1368, 1369, 1371,
            1371, 1371, 1375, 1375, 1376, 1376, 1378, 1378, 1379, 1379, 1381, 1381, 1382,
            1382, 1382, 1384, 1385, 1395, 1410, 1420, 1433, 1443, 1448, 1458, 1461, 1471,
            1474, 1484, 1489, 1499, 1504, 1514, 1519, 1529, 1534, 1544, 1549, 1559, 1573,
            1577, 1577, 1577, 1577, 1578, 1588, 1603, 1603, 1604, 1605, 1615, 1615, 1615,
            1616, 1626, 1641, 1641, 1642, 1643, 1653, 1653, 1670, 1670, 1670, 1680, 1693,
            1703, 1708, 1718, 1721, 1731, 1734, 1744, 1749, 1759, 1764, 1774, 1779, 1789,
            1794, 1804, 1809, 1819, 1833, 1833, 1833, 1834, 1844, 1844, 1844, 1844, 1845,
            1846, 1847, 1848, 1848, 1848, 1848, 1848, 1848, 1852, 1854, 1855, 1865, 1880,
            1884, 1885, 1895, 1910, 1911, 1912, 1922, 1937, 1938, 1948, 1963, 1964, 1974,
            1989, 1990, 1991, 2001, 2018, 2028, 2041, 2051, 2056, 2066, 2069, 2079, 2082,
            2092, 2097, 2107, 2112, 2122, 2127, 2137, 2142, 2152, 2157, 2167, 2181, 2182,
            2192, 2192, 2193, 2194, 2195, 2196, 2197, 2197, 2197, 2198, 2199, 2209, 2210,
            2210, 2210, 2211, 2212, 2212, 2212, 2212, 2213, 2214, 2224, 2239, 2239, 2240,
            2241, 2241, 2242, 2242, 2242, 2243, 2243, 2245, 2245, 2246, 2249, 2249, 2252,
            2255, 2255, 2256, 2259, 2259, 2260, 2260, 2260, 2260, 2264, 2264, 2265, 2265,
            2266, 2266, 2276, 2291, 2301, 2314, 2324, 2329, 2339, 2342, 2352, 2355, 2365,
            2370, 2380, 2385, 2395, 2400, 2410, 2415, 2425, 2430, 2440, 2454, 2454, 2458,
            2458, 2458, 2458, 2459, 2460, 2460, 2461, 2461, 2461, 2462, 2463, 2463, 2463,
            2464, 2464, 2465, 2466, 2466, 2466, 2469, 2469, 2470, 2471, 2474, 2474, 2474,
            2475, 2491, 2492, 2493, 2494, 2497, 2497, 2497, 2498, 2508, 2524, 2524, 2534,
            2550, 2560, 2573, 2583, 2588, 2598, 2601, 2611, 2614, 2624, 2629, 2639, 2644,
            2654, 2659, 2669, 2674, 2684, 2689, 2699, 2713, 2723, 2739, 2739, 2749, 2765,
            2765, 2775, 2790, 2791, 2791, 2801, 2817, 2819, 2819, 2819, 2819, 2821, 2831,
            2846, 2856, 2869, 2879, 2884, 2894, 2897, 2907, 2910, 2920, 2925, 2935, 2940,
            2950, 2955, 2965, 2970, 2980, 2985, 2995, 3009, 3011, 3011, 3012, 3014, 3014,
            3015, 3015, 3015, 3031, 3031, 3047, 3047, 3048, 3048, 3048, 3049, 3050, 3050,
            3050, 3050, 3050, 3050, 3051, 3052, 3055, 3055, 3055, 3056, 3057, 3057, 3058,
            3058, 3058, 3059, 3060, 3063, 3064, 3064, 3064, 3064, 3064, 3065, 3066, 3066,
            3067, 3067, 3068, 3068, 3068, 3069, 3069, 3070, 3070, 3071, 3071, 3072, 3072,
            3073, 3073, 3074, 3074, 3074, 3074, 3074, 3082, 3082, 3082,
        ],
        shift_term_folds: &[
            9, 16777314, 149, 16777407, 1328, 16777314, 2193, 16777349, 2195, 33620102,
            2244, 16777368, 2461, 16777349, 2463, 16777377, 2465, 16777377, 2491,
            16777377,
        ],
        shift_nonterm_data: &[
            2166194176, 2166259713, 2166292482, 2166358031, 2166423569, 2166489107,
            2166554644, 2166620183, 2166685720, 2166718490, 2166751260, 2166784039,
            2166849576, 2147581993, 2152857603, 2152890403, 2148761637, 2148761638,
            2153709610, 2153807915, 2150694947, 2148761637, 2148761638, 2147745828,
            2147778657, 2147844194, 2151415843, 2148761637, 2148761638, 2147811364,
            2147909731, 2147942500, 2150727715, 2148761637, 2148761638, 2148237347,
            2148761637, 2148761638, 2148827171, 2148761637, 2148761638, 2150531126,
            2150629477, 2148302883, 2148761637, 2148761638, 2148925475, 2148761637,
            2148761638, 2149744694, 2149777463, 2148433955, 2148761637, 2148761638,
            2148499552, 2148597795, 2148761637, 2148761638, 2148663331, 2148761637,
            2148761638, 2148728867, 2148761637, 2148761638, 2148925475, 2148761637,
            2148761638, 2148958262, 2149580901, 2148892707, 2148761637, 2148761638,
            2149023779, 2148761637, 2148761638, 2149089315, 2148761637, 2148761638,
            2149154851, 2148761637, 2148761638, 2149220387, 2148761637, 2148761638,
            2149285923, 2148761637, 2148761638, 2149351459, 2148761637, 2148761638,
            2149416995, 2148761637, 2148761638, 2149482531, 2148761637, 2148761638,
            2149548067, 2148761637, 2148761638, 2149711907, 2148761637, 2148761638,
            2149875747, 2148761637, 2148761638, 2149941283, 2148761637, 2148761638,
            2150006819, 2148761637, 2148761638, 2150072355, 2148761637, 2148761638,
            2150137891, 2148761637, 2148761638, 2150203427, 2148761637, 2148761638,
            2150268963, 2148761637, 2148761638, 2150334499, 2148761637, 2148761638,
            2150400035, 2148761637, 2148761638, 2150596643, 2148761637, 2148761638,
            2150793251, 2148761637, 2148761638, 2150858787, 2148761637, 2148761638,
            2150924323, 2148761637, 2148761638, 2150989859, 2148761637, 2148761638,
            2151055395, 2148761637, 2148761638, 2151120931, 2148761637, 2148761638,
            2151186467, 2148761637, 2148761638, 2151252003, 2148761637, 2148761638,
            2151317539, 2148761637, 2148761638, 2151383075, 2148761637, 2148761638,
            2151481379, 2148761637, 2148761638, 2151546915, 2148761637, 2148761638,
            2151612451, 2148761637, 2148761638, 2151677987, 2148761637, 2148761638,
            2151743523, 2148761637, 2148761638, 2151809059, 2148761637, 2148761638,
            2151874595, 2148761637, 2148761638, 2151940131, 2148761637, 2148761638,
            2152005667, 2148761637, 2148761638, 2152071203, 2148761637, 2148761638,
            2152136739, 2148761637, 2148761638, 2152202275, 2148761637, 2148761638,
            2152267811, 2148761637, 2148761638, 2152333347, 2148761637, 2148761638,
            2152398883, 2148761637, 2148761638, 2152464419, 2148761637, 2148761638,
            2152529955, 2148761637, 2148761638, 2152595491, 2148761637, 2148761638,
            2152661027, 2148761637, 2148761638, 2152726563, 2148761637, 2148761638,
            2152792099, 2148761637, 2148761638, 2153644082, 2153676851, 2153021475,
            2148761637, 2148761638, 2153087011, 2148761637, 2148761638, 2153152547,
            2148761637, 2148761638, 2153218083, 2148761637, 2148761638, 2153283619,
            2148761637, 2148761638, 2153349155, 2148761637, 2148761638, 2153414691,
            2148761637, 2148761638, 2153480227, 2148761637, 2148761638, 2153545763,
            2148761637, 2148761638, 2153611299, 2148761637, 2148761638, 2153775107,
            2152890403, 2148761637, 2148761638, 2155577348, 2157641772, 2157445125,
            2153644082, 2153906227, 2154201090, 2154004521, 2152857603, 2154037283,
            2148761637, 2148761638, 2154070058, 2154135595, 2153644082, 2153676851,
            2153775107, 2154037283, 2148761637, 2148761638, 2155577348, 2155610156,
            2154266629, 2154659846, 2154692615, 2155479092, 2155544629, 2154725381,
            2154790947, 2148761637, 2148761638, 2154856483, 2148761637, 2148761638,
            2154922019, 2148761637, 2148761638, 2154987555, 2148761637, 2148761638,
            2155053091, 2148761637, 2148761638, 2155118627, 2148761637, 2148761638,
            2155184163, 2148761637, 2148761638, 2155249699, 2148761637, 2148761638,
            2155315235, 2148761637, 2148761638, 2155380771, 2148761637, 2148761638,
            2155446307, 2148761637, 2148761638, 2155511814, 2154692615, 2155708424,
            2155741229, 2155675683, 2148761637, 2148761638, 2155872265, 2155905070,
            2148925475, 2148761637, 2148761638, 2149744694, 2155839543, 2156003338,
            2156036143, 2155970595, 2148761637, 2148761638, 2157117451, 2157150256,
            2156134412, 2156167203, 2148761637, 2148761638, 2156986424, 2157084729,
            2156920845, 2156953658, 2156298275, 2148761637, 2148761638, 2156363811,
            2148761637, 2148761638, 2156429347, 2148761637, 2148761638, 2156494883,
            2148761637, 2148761638, 2156560419, 2148761637, 2148761638, 2156625955,
            2148761637, 2148761638, 2156691491, 2148761637, 2148761638, 2156757027,
            2148761637, 2148761638, 2156822563, 2148761637, 2148761638, 2156888099,
            2148761637, 2148761638, 2157051916, 2156167203, 2148761637, 2148761638,
            2157379598, 2157412401, 2157314107, 2157346876, 2154659846, 2157477895,
            2157609012, 2155544629, 2157510661, 2157576227, 2148761637, 2148761638,
            2155511814, 2157477895, 2155708424, 2157740077, 2157707299, 2148761637,
            2148761638, 2155872265, 2157969454, 2157838371, 2148761637, 2148761638,
            2157871158, 2155839543, 2157936675, 2148761637, 2148761638, 2156003338,
            2158067759, 2158034979, 2148761637, 2148761638, 2157117451, 2157150256,
            2156134412, 2158166051, 2148761637, 2148761638, 2158854200, 2157084729,
            2156920845, 2156953658, 2158231587, 2148761637, 2148761638, 2158297123,
            2148761637, 2148761638, 2158362659, 2148761637, 2148761638, 2158428195,
            2148761637, 2148761638, 2158493731, 2148761637, 2148761638, 2158559267,
            2148761637, 2148761638, 2158624803, 2148761637, 2148761638, 2158690339,
            2148761637, 2148761638, 2158755875, 2148761637, 2148761638, 2158821411,
            2148761637, 2148761638, 2157051916, 2158166051, 2148761637, 2148761638,
            2159149119, 2159181888, 2159018045, 2159083582, 2159345680, 2159378497,
            2159476802, 2148925475, 2148761637, 2148761638, 2149744694, 2159280183,
            2159443984, 2159673362, 2159706179, 2159804484, 2159640611, 2148761637,
            2148761638, 2159771666, 2155708424, 2159837229, 2155708424, 2159935533,
            2161705033, 2161508373, 2161541189, 2161639494, 2160459806, 2160197662,
            2160230483, 2160328788, 2160394270, 2160295966, 2161377302, 2161410119,
            2161475656, 2160689187, 2148761637, 2148761638, 2160754723, 2148761637,
            2148761638, 2160820259, 2148761637, 2148761638, 2160885795, 2148761637,
            2148761638, 2160951331, 2148761637, 2148761638, 2161016867, 2148761637,
            2148761638, 2161082403, 2148761637, 2148761638, 2161147939, 2148761637,
            2148761638, 2161213475, 2148761637, 2148761638, 2161279011, 2148761637,
            2148761638, 2161344547, 2148761637, 2148761638, 2161442838, 2161606677,
            2159018045, 2161770558, 2161901593, 2161934410, 2162131019, 2162032718,
            2161999897, 2162032718, 2162098206, 2162262092, 2162294861, 2162229278,
            2165342239, 2164916256, 2164949027, 2148761637, 2148761638, 2165014615,
            2165080152, 2162393166, 2162524249, 2162557018, 2162491422, 2162622499,
            2148761637, 2148761638, 2162720803, 2148761637, 2148761638, 2165178399,
            2162786339, 2148761637, 2148761638, 2162851875, 2148761637, 2148761638,
            2162917411, 2148761637, 2148761638, 2162982947, 2148761637, 2148761638,
            2163048483, 2148761637, 2148761638, 2163114019, 2148761637, 2148761638,
            2163179555, 2148761637, 2148761638, 2163245091, 2148761637, 2148761638,
            2163310627, 2148761637, 2148761638, 2163376163, 2148761637, 2148761638,
            2163441699, 2148761637, 2148761638, 2165145631, 2163540003, 2148761637,
            2148761638, 2163572767, 2163638307, 2148761637, 2148761638, 2163671135,
            2163769379, 2148761637, 2148761638, 2163900449, 2163933218, 2164752477,
            2164850782, 2163998755, 2148761637, 2148761638, 2164064291, 2148761637,
            2148761638, 2164129827, 2148761637, 2148761638, 2164195363, 2148761637,
            2148761638, 2164260899, 2148761637, 2148761638, 2164326435, 2148761637,
            2148761638, 2164391971, 2148761637, 2148761638, 2164457507, 2148761637,
            2148761638, 2164523043, 2148761637, 2148761638, 2164588579, 2148761637,
            2148761638, 2164654115, 2148761637, 2148761638, 2164719650, 2164817953,
            2163933218, 2165047328, 2164949027, 2148761637, 2148761638, 2165276763,
            2165309532, 2165243935, 2165538843, 2165571663, 2165669968, 2165506078,
            2165637147, 2165997597, 2166030417, 2166128722, 2165932117, 2165964886,
            2160197662, 2160230483, 2165866580, 2166095901, 2166816769, 2166292482,
            2166358031, 2166423569, 2166489107, 2166554644, 2166620183, 2166685720,
            2166718490, 2166751260,
        ],
        shift_nonterm_offsets: &[
            0, 0, 13, 14, 20, 23, 23, 26, 29, 29, 30, 30, 32, 35, 35, 35, 35, 35, 35, 35,
            35, 35, 38, 43, 43, 46, 46, 46, 51, 54, 54, 55, 55, 55, 58, 58, 61, 61, 64,
            64, 64, 69, 69, 72, 72, 72, 72, 75, 75, 78, 78, 81, 81, 84, 84, 87, 87, 90,
            90, 93, 93, 96, 96, 99, 99, 99, 99, 102, 102, 102, 102, 102, 102, 105, 105,
            108, 108, 111, 111, 114, 114, 117, 117, 120, 120, 123, 123, 126, 126, 129,
            129, 129, 129, 129, 129, 132, 132, 132, 132, 132, 132, 135, 135, 138, 138,
            141, 141, 144, 144, 147, 147, 150, 150, 153, 153, 156, 156, 159, 159, 162,
            162, 162, 165, 165, 168, 168, 171, 171, 174, 174, 177, 177, 180, 180, 183,
            183, 186, 186, 189, 189, 192, 192, 195, 195, 198, 198, 201, 201, 204, 204,
            207, 207, 210, 210, 213, 213, 216, 216, 219, 219, 222, 222, 225, 225, 225,
            225, 227, 227, 227, 230, 230, 233, 233, 236, 236, 239, 239, 242, 242, 245,
            245, 248, 248, 251, 251, 254, 254, 257, 257, 257, 257, 257, 261, 261, 263,
            264, 266, 266, 267, 268, 274, 276, 276, 280, 282, 283, 283, 283, 287, 287,
            287, 287, 287, 287, 287, 287, 287, 287, 287, 287, 287, 288, 288, 291, 291,
            294, 294, 297, 297, 300, 300, 303, 303, 306, 306, 309, 309, 312, 312, 315,
            315, 318, 318, 321, 321, 323, 323, 323, 323, 325, 328, 328, 328, 330, 330,
            335, 335, 335, 337, 340, 340, 340, 342, 342, 348, 348, 350, 350, 350, 353,
            353, 356, 356, 359, 359, 362, 362, 365, 365, 368, 368, 371, 371, 374, 374,
            377, 377, 380, 380, 380, 380, 380, 384, 384, 384, 384, 386, 386, 388, 388,
            388, 388, 388, 388, 388, 392, 393, 393, 396, 396, 398, 400, 403, 403, 405,
            405, 410, 410, 410, 413, 413, 415, 418, 418, 420, 420, 426, 428, 431, 431,
            434, 434, 437, 437, 440, 440, 443, 443, 446, 446, 449, 449, 452, 452, 455,
            455, 458, 458, 458, 462, 462, 464, 466, 466, 466, 466, 466, 466, 466, 469,
            474, 474, 474, 474, 474, 475, 475, 475, 475, 478, 478, 481, 481, 481, 481,
            482, 482, 484, 484, 484, 486, 486, 487, 487, 490, 491, 491, 494, 495, 495,
            495, 496, 496, 496, 496, 496, 496, 499, 499, 499, 499, 499, 499, 502, 502,
            505, 505, 508, 508, 511, 511, 514, 514, 517, 517, 520, 520, 523, 523, 526,
            526, 529, 529, 532, 532, 532, 533, 533, 533, 533, 533, 534, 534, 534, 534,
            534, 536, 536, 536, 536, 540, 540, 540, 542, 542, 542, 543, 543, 543, 545,
            546, 546, 546, 547, 553, 554, 554, 556, 557, 557, 557, 557, 560, 560, 560,
            563, 564, 567, 567, 570, 570, 573, 573, 576, 576, 579, 579, 582, 582, 585,
            585, 588, 588, 591, 591, 594, 594, 597, 598, 598, 601, 602, 602, 606, 606,
            606, 606, 609, 609, 613, 613, 613, 613, 613, 616, 616, 619, 619, 622, 622,
            625, 625, 628, 628, 631, 631, 634, 634, 637, 637, 640, 640, 643, 643, 646,
            646, 647, 647, 647, 649, 649, 649, 649, 649, 649, 649, 653, 653, 653, 653,
            653, 655, 656, 656, 656, 656, 656, 656, 659, 659, 660, 660, 660, 660, 661,
            661, 661, 661, 661, 664, 666, 669, 669, 669, 669, 669, 669, 669, 670, 670,
            670, 670, 670, 670, 670, 670, 670, 670, 670, 670, 670, 670, 670, 670, 670,
            670, 670, 670, 670, 670, 680, 680, 680,
        ],
        reduce_data: &[
            31, 1, 99, 32, 1, 99, 38, 1, 99, 53, 1, 99, 54, 1, 99, 55, 1, 99, 56, 1, 99,
            57, 1, 99, 58, 1, 99, 62, 1, 99, 79, 1, 99, 2, 1, 92, 3, 1, 92, 4, 1, 92, 5,
            1, 92, 6, 1, 92, 7, 1, 92, 10, 1, 92, 12, 1, 92, 13, 1, 92, 14, 1, 92, 15, 1,
            92, 16, 1, 92, 18, 1, 92, 28, 1, 92, 29, 1, 92, 31, 1, 92, 33, 1, 92, 34, 1,
            92, 35, 1, 92, 36, 1, 92, 37, 1, 92, 39, 1, 92, 40, 1, 92, 41, 1, 92, 42, 1,
            92, 58, 1, 92, 59, 1, 92, 60, 1, 92, 61, 1, 92, 62, 1, 92, 63, 1, 92, 64, 1,
            92, 65, 1, 92, 67, 1, 92, 71, 1, 92, 72, 1, 92, 73, 1, 92, 74, 1, 92, 75, 1,
            92, 76, 1, 92, 77, 1, 92, 78, 1, 92, 79, 1, 92, 80, 1, 92, 81, 1, 92, 39, 1,
            193, 41, 1, 193, 42, 1, 193, 41, 1, 195, 42, 1, 195, 39, 1, 194, 41, 1, 194,
            42, 1, 194, 42, 1, 198, 42, 1, 197, 2, 1, 80, 3, 1, 80, 4, 1, 80, 5, 1, 80,
            6, 1, 80, 7, 1, 80, 10, 1, 80, 12, 1, 80, 13, 1, 80, 14, 1, 80, 15, 1, 80,
            16, 1, 80, 18, 1, 80, 28, 1, 80, 29, 1, 80, 31, 1, 80, 33, 1, 80, 34, 1, 80,
            35, 1, 80, 36, 1, 80, 37, 1, 80, 39, 1, 80, 40, 1, 80, 41, 1, 80, 42, 1, 80,
            59, 1, 80, 60, 1, 80, 61, 1, 80, 63, 1, 80, 64, 1, 80, 65, 1, 80, 71, 1, 80,
            72, 1, 80, 73, 1, 80, 74, 1, 80, 75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1, 80,
            79, 1, 80, 80, 1, 80, 81, 1, 80, 2, 1, 90, 3, 1, 90, 4, 1, 90, 5, 1, 90, 6,
            1, 90, 7, 1, 90, 10, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 16,
            1, 90, 18, 1, 90, 28, 1, 90, 29, 1, 90, 31, 1, 90, 33, 1, 90, 34, 1, 90, 35,
            1, 90, 36, 1, 90, 37, 1, 90, 39, 1, 90, 40, 1, 90, 41, 1, 90, 42, 1, 90, 58,
            1, 90, 59, 1, 90, 60, 1, 90, 61, 1, 90, 62, 1, 90, 63, 1, 90, 64, 1, 90, 65,
            1, 90, 67, 1, 90, 71, 1, 90, 72, 1, 90, 73, 1, 90, 74, 1, 90, 75, 1, 90, 76,
            1, 90, 77, 1, 90, 78, 1, 90, 79, 1, 90, 80, 1, 90, 81, 1, 90, 2, 1, 91, 3, 1,
            91, 4, 1, 91, 5, 1, 91, 6, 1, 91, 7, 1, 91, 10, 1, 91, 12, 1, 91, 13, 1, 91,
            14, 1, 91, 15, 1, 91, 16, 1, 91, 18, 1, 91, 28, 1, 91, 29, 1, 91, 31, 1, 91,
            33, 1, 91, 34, 1, 91, 35, 1, 91, 36, 1, 91, 37, 1, 91, 39, 1, 91, 40, 1, 91,
            41, 1, 91, 42, 1, 91, 58, 1, 91, 59, 1, 91, 60, 1, 91, 61, 1, 91, 62, 1, 91,
            63, 1, 91, 64, 1, 91, 65, 1, 91, 67, 1, 91, 71, 1, 91, 72, 1, 91, 73, 1, 91,
            74, 1, 91, 75, 1, 91, 76, 1, 91, 77, 1, 91, 78, 1, 91, 79, 1, 91, 80, 1, 91,
            81, 1, 91, 2, 1, 87, 3, 1, 87, 4, 1, 87, 5, 1, 87, 6, 1, 87, 7, 1, 87, 10, 1,
            87, 12, 1, 87, 13, 1, 87, 14, 1, 87, 15, 1, 87, 16, 1, 87, 18, 1, 87, 28, 1,
            87, 29, 1, 87, 31, 1, 87, 33, 1, 87, 34, 1, 87, 35, 1, 87, 36, 1, 87, 37, 1,
            87, 39, 1, 87, 40, 1, 87, 41, 1, 87, 42, 1, 87, 58, 1, 87, 59, 1, 87, 60, 1,
            87, 61, 1, 87, 62, 1, 87, 63, 1, 87, 64, 1, 87, 65, 1, 87, 67, 1, 87, 71, 1,
            87, 72, 1, 87, 73, 1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1, 87, 78, 1,
            87, 79, 1, 87, 80, 1, 87, 81, 1, 87, 2, 1, 88, 3, 1, 88, 4, 1, 88, 5, 1, 88,
            6, 1, 88, 7, 1, 88, 10, 1, 88, 12, 1, 88, 13, 1, 88, 14, 1, 88, 15, 1, 88,
            16, 1, 88, 18, 1, 88, 28, 1, 88, 29, 1, 88, 31, 1, 88, 33, 1, 88, 34, 1, 88,
            35, 1, 88, 36, 1, 88, 37, 1, 88, 39, 1, 88, 40, 1, 88, 41, 1, 88, 42, 1, 88,
            58, 1, 88, 59, 1, 88, 60, 1, 88, 61, 1, 88, 62, 1, 88, 63, 1, 88, 64, 1, 88,
            65, 1, 88, 67, 1, 88, 71, 1, 88, 72, 1, 88, 73, 1, 88, 74, 1, 88, 75, 1, 88,
            76, 1, 88, 77, 1, 88, 78, 1, 88, 79, 1, 88, 80, 1, 88, 81, 1, 88, 2, 1, 89,
            3, 1, 89, 4, 1, 89, 5, 1, 89, 6, 1, 89, 7, 1, 89, 10, 1, 89, 12, 1, 89, 13,
            1, 89, 14, 1, 89, 15, 1, 89, 16, 1, 89, 18, 1, 89, 28, 1, 89, 29, 1, 89, 31,
            1, 89, 33, 1, 89, 34, 1, 89, 35, 1, 89, 36, 1, 89, 37, 1, 89, 39, 1, 89, 40,
            1, 89, 41, 1, 89, 42, 1, 89, 58, 1, 89, 59, 1, 89, 60, 1, 89, 61, 1, 89, 62,
            1, 89, 63, 1, 89, 64, 1, 89, 65, 1, 89, 67, 1, 89, 71, 1, 89, 72, 1, 89, 73,
            1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78, 1, 89, 79, 1, 89, 80,
            1, 89, 81, 1, 89, 63, 1, 200, 2, 1, 65, 3, 1, 65, 10, 1, 65, 12, 1, 65, 13,
            1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 2,
            1, 64, 3, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35,
            1, 64, 59, 1, 64, 64, 1, 64, 32, 1, 192, 2, 1, 78, 3, 1, 78, 4, 1, 78, 5, 1,
            78, 6, 1, 78, 7, 1, 78, 10, 1, 78, 12, 1, 78, 13, 1, 78, 14, 1, 78, 15, 1,
            78, 16, 1, 78, 18, 1, 78, 28, 1, 78, 29, 1, 78, 31, 1, 78, 33, 1, 78, 34, 1,
            78, 35, 1, 78, 36, 1, 78, 37, 1, 78, 39, 1, 78, 40, 1, 78, 41, 1, 78, 42, 1,
            78, 59, 1, 78, 60, 1, 78, 61, 1, 78, 63, 1, 78, 64, 1, 78, 65, 1, 78, 71, 1,
            78, 72, 1, 78, 73, 1, 78, 74, 1, 78, 75, 1, 78, 76, 1, 78, 77, 1, 78, 78, 1,
            78, 79, 1, 78, 80, 1, 78, 81, 1, 78, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1,
            66, 13, 1, 66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
            66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1,
            66, 76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1,
            72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1,
            72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1,
            72, 78, 1, 72, 2, 1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74,
            10, 1, 74, 12, 1, 74, 13, 1, 74, 14, 1, 74, 15, 1, 74, 16, 1, 74, 18, 1, 74,
            28, 1, 74, 29, 1, 74, 31, 1, 74, 33, 1, 74, 34, 1, 74, 35, 1, 74, 36, 1, 74,
            37, 1, 74, 39, 1, 74, 40, 1, 74, 41, 1, 74, 42, 1, 74, 59, 1, 74, 60, 1, 74,
            61, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1, 74, 71, 1, 74, 72, 1, 74, 73, 1, 74,
            74, 1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74, 78, 1, 74, 79, 1, 74, 80, 1, 74,
            81, 1, 74, 2, 1, 81, 3, 1, 81, 4, 1, 81, 5, 1, 81, 6, 1, 81, 7, 1, 81, 10, 1,
            81, 12, 1, 81, 13, 1, 81, 14, 1, 81, 15, 1, 81, 16, 1, 81, 18, 1, 81, 28, 1,
            81, 29, 1, 81, 31, 1, 81, 33, 1, 81, 34, 1, 81, 35, 1, 81, 36, 1, 81, 37, 1,
            81, 39, 1, 81, 40, 1, 81, 41, 1, 81, 42, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1,
            81, 63, 1, 81, 64, 1, 81, 65, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74, 1,
            81, 75, 1, 81, 76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1, 81, 81, 1,
            81, 59, 1, 200, 63, 1, 122, 64, 1, 122, 34, 1, 65, 35, 1, 65, 63, 1, 65, 64,
            1, 65, 12, 1, 122, 13, 1, 122, 16, 1, 122, 59, 1, 122, 64, 1, 122, 59, 1,
            199, 12, 1, 123, 13, 1, 123, 16, 1, 123, 59, 1, 123, 64, 1, 123, 2, 1, 75, 3,
            1, 75, 4, 1, 75, 5, 1, 75, 6, 1, 75, 7, 1, 75, 10, 1, 75, 12, 1, 75, 13, 1,
            75, 14, 1, 75, 15, 1, 75, 16, 1, 75, 18, 1, 75, 28, 1, 75, 29, 1, 75, 31, 1,
            75, 33, 1, 75, 34, 1, 75, 35, 1, 75, 36, 1, 75, 37, 1, 75, 39, 1, 75, 40, 1,
            75, 41, 1, 75, 42, 1, 75, 59, 1, 75, 60, 1, 75, 61, 1, 75, 63, 1, 75, 64, 1,
            75, 65, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75, 1, 75, 76, 1,
            75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1, 75, 2, 1, 76, 3, 1,
            76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 10, 1, 76, 12, 1, 76, 13, 1, 76,
            14, 1, 76, 15, 1, 76, 16, 1, 76, 18, 1, 76, 28, 1, 76, 29, 1, 76, 31, 1, 76,
            33, 1, 76, 34, 1, 76, 35, 1, 76, 36, 1, 76, 37, 1, 76, 39, 1, 76, 40, 1, 76,
            41, 1, 76, 42, 1, 76, 59, 1, 76, 60, 1, 76, 61, 1, 76, 63, 1, 76, 64, 1, 76,
            65, 1, 76, 71, 1, 76, 72, 1, 76, 73, 1, 76, 74, 1, 76, 75, 1, 76, 76, 1, 76,
            77, 1, 76, 78, 1, 76, 79, 1, 76, 80, 1, 76, 81, 1, 76, 2, 1, 73, 3, 1, 73,
            10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1, 73, 35, 1, 73,
            36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
            74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 2, 1, 67, 3, 1, 67,
            10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1, 67, 34, 1, 67, 35, 1, 67,
            36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3, 1, 68, 10, 1, 68, 12, 1, 68,
            13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
            59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68,
            76, 1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69,
            18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69,
            71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 2, 1, 70,
            3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 18, 1, 70, 34, 1, 70,
            35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70,
            73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1, 71, 3, 1, 71, 10, 1, 71,
            12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71,
            37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
            75, 1, 71, 76, 1, 71, 2, 1, 85, 3, 1, 85, 4, 1, 85, 5, 1, 85, 6, 1, 85, 7, 1,
            85, 10, 1, 85, 12, 1, 85, 13, 1, 85, 14, 1, 85, 15, 1, 85, 16, 1, 85, 18, 1,
            85, 28, 1, 85, 29, 1, 85, 31, 1, 85, 33, 1, 85, 34, 1, 85, 35, 1, 85, 36, 1,
            85, 37, 1, 85, 39, 1, 85, 40, 1, 85, 41, 1, 85, 42, 1, 85, 58, 1, 85, 59, 1,
            85, 60, 1, 85, 61, 1, 85, 62, 1, 85, 63, 1, 85, 64, 1, 85, 65, 1, 85, 67, 1,
            85, 71, 1, 85, 72, 1, 85, 73, 1, 85, 74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1,
            85, 78, 1, 85, 79, 1, 85, 80, 1, 85, 81, 1, 85, 2, 1, 93, 3, 1, 93, 4, 1, 93,
            5, 1, 93, 6, 1, 93, 7, 1, 93, 10, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 93, 15,
            1, 93, 16, 1, 93, 18, 1, 93, 28, 1, 93, 29, 1, 93, 31, 1, 93, 33, 1, 93, 34,
            1, 93, 35, 1, 93, 36, 1, 93, 37, 1, 93, 39, 1, 93, 40, 1, 93, 41, 1, 93, 42,
            1, 93, 58, 1, 93, 59, 1, 93, 60, 1, 93, 61, 1, 93, 62, 1, 93, 63, 1, 93, 64,
            1, 93, 65, 1, 93, 67, 1, 93, 71, 1, 93, 72, 1, 93, 73, 1, 93, 74, 1, 93, 75,
            1, 93, 76, 1, 93, 77, 1, 93, 78, 1, 93, 79, 1, 93, 80, 1, 93, 81, 1, 93, 12,
            1, 124, 13, 1, 124, 16, 1, 124, 59, 1, 124, 2, 1, 79, 3, 1, 79, 4, 1, 79, 5,
            1, 79, 6, 1, 79, 7, 1, 79, 10, 1, 79, 12, 1, 79, 13, 1, 79, 14, 1, 79, 15, 1,
            79, 16, 1, 79, 18, 1, 79, 28, 1, 79, 29, 1, 79, 31, 1, 79, 33, 1, 79, 34, 1,
            79, 35, 1, 79, 36, 1, 79, 37, 1, 79, 39, 1, 79, 40, 1, 79, 41, 1, 79, 42, 1,
            79, 59, 1, 79, 60, 1, 79, 61, 1, 79, 63, 1, 79, 64, 1, 79, 65, 1, 79, 71, 1,
            79, 72, 1, 79, 73, 1, 79, 74, 1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1,
            79, 79, 1, 79, 80, 1, 79, 81, 1, 79, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
            66, 63, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1,
            66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 64, 1,
            72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1,
            72, 78, 1, 72, 35, 1, 64, 63, 1, 64, 64, 1, 64, 34, 1, 67, 35, 1, 67, 36, 1,
            67, 37, 1, 67, 63, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
            67, 75, 1, 67, 76, 1, 67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1,
            73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
            73, 77, 1, 73, 78, 1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 63, 1,
            68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1,
            68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69, 64, 1, 69, 71, 1,
            69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1,
            70, 36, 1, 70, 37, 1, 70, 63, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 63, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
            71, 76, 1, 71, 2, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84,
            10, 1, 84, 12, 1, 84, 13, 1, 84, 14, 1, 84, 15, 1, 84, 16, 1, 84, 18, 1, 84,
            28, 1, 84, 29, 1, 84, 31, 1, 84, 33, 1, 84, 34, 1, 84, 35, 1, 84, 36, 1, 84,
            37, 1, 84, 39, 1, 84, 40, 1, 84, 41, 1, 84, 42, 1, 84, 58, 1, 84, 59, 1, 84,
            60, 1, 84, 61, 1, 84, 62, 1, 84, 63, 1, 84, 64, 1, 84, 65, 1, 84, 67, 1, 84,
            71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1, 84, 75, 1, 84, 76, 1, 84, 77, 1, 84,
            78, 1, 84, 79, 1, 84, 80, 1, 84, 81, 1, 84, 2, 1, 83, 3, 1, 83, 4, 1, 83, 5,
            1, 83, 6, 1, 83, 7, 1, 83, 10, 1, 83, 12, 1, 83, 13, 1, 83, 14, 1, 83, 15, 1,
            83, 16, 1, 83, 18, 1, 83, 28, 1, 83, 29, 1, 83, 31, 1, 83, 33, 1, 83, 34, 1,
            83, 35, 1, 83, 36, 1, 83, 37, 1, 83, 39, 1, 83, 40, 1, 83, 41, 1, 83, 42, 1,
            83, 58, 1, 83, 59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64, 1,
            83, 65, 1, 83, 67, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1, 83, 74, 1, 83, 75, 1,
            83, 76, 1, 83, 77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1, 83, 81, 1, 83, 63, 1,
            199, 63, 1, 123, 64, 1, 123, 2, 1, 94, 3, 1, 94, 4, 1, 94, 5, 1, 94, 6, 1,
            94, 7, 1, 94, 10, 1, 94, 12, 1, 94, 13, 1, 94, 14, 1, 94, 15, 1, 94, 16, 1,
            94, 18, 1, 94, 28, 1, 94, 29, 1, 94, 31, 1, 94, 33, 1, 94, 34, 1, 94, 35, 1,
            94, 36, 1, 94, 37, 1, 94, 39, 1, 94, 40, 1, 94, 41, 1, 94, 42, 1, 94, 58, 1,
            94, 59, 1, 94, 60, 1, 94, 61, 1, 94, 62, 1, 94, 63, 1, 94, 64, 1, 94, 65, 1,
            94, 67, 1, 94, 71, 1, 94, 72, 1, 94, 73, 1, 94, 74, 1, 94, 75, 1, 94, 76, 1,
            94, 77, 1, 94, 78, 1, 94, 79, 1, 94, 80, 1, 94, 81, 1, 94, 2, 1, 77, 3, 1,
            77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 10, 1, 77, 12, 1, 77, 13, 1, 77,
            14, 1, 77, 15, 1, 77, 16, 1, 77, 18, 1, 77, 28, 1, 77, 29, 1, 77, 31, 1, 77,
            33, 1, 77, 34, 1, 77, 35, 1, 77, 36, 1, 77, 37, 1, 77, 39, 1, 77, 40, 1, 77,
            41, 1, 77, 42, 1, 77, 59, 1, 77, 60, 1, 77, 61, 1, 77, 63, 1, 77, 64, 1, 77,
            65, 1, 77, 71, 1, 77, 72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77,
            77, 1, 77, 78, 1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 42, 1, 196, 34, 1, 65,
            35, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 42, 1, 66,
            71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72,
            35, 1, 72, 36, 1, 72, 37, 1, 72, 42, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
            74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73,
            36, 1, 73, 37, 1, 73, 42, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73,
            75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67,
            37, 1, 67, 42, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67,
            76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 42, 1, 68, 71, 1, 68,
            72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69,
            36, 1, 69, 37, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69,
            75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 42, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71,
            35, 1, 71, 36, 1, 71, 37, 1, 71, 42, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71,
            74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 42, 1, 64, 34, 1, 65, 35, 1, 65,
            40, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 40, 1, 66, 71, 1, 66,
            72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72,
            36, 1, 72, 37, 1, 72, 40, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72,
            75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73,
            37, 1, 73, 40, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
            76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
            40, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67,
            34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 40, 1, 68, 71, 1, 68, 72, 1, 68,
            73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
            37, 1, 69, 40, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
            76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 40, 1, 70, 71, 1, 70,
            72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71,
            36, 1, 71, 37, 1, 71, 40, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
            75, 1, 71, 76, 1, 71, 35, 1, 64, 40, 1, 64, 39, 1, 82, 41, 1, 82, 42, 1, 82,
            34, 1, 65, 35, 1, 65, 39, 1, 65, 41, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66,
            36, 1, 66, 37, 1, 66, 39, 1, 66, 41, 1, 66, 42, 1, 66, 71, 1, 66, 72, 1, 66,
            73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72,
            37, 1, 72, 39, 1, 72, 41, 1, 72, 42, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
            74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73,
            36, 1, 73, 37, 1, 73, 39, 1, 73, 41, 1, 73, 42, 1, 73, 71, 1, 73, 72, 1, 73,
            73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
            35, 1, 67, 36, 1, 67, 37, 1, 67, 39, 1, 67, 41, 1, 67, 42, 1, 67, 71, 1, 67,
            72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68,
            36, 1, 68, 37, 1, 68, 39, 1, 68, 41, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68,
            73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
            37, 1, 69, 39, 1, 69, 41, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69,
            74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70,
            39, 1, 70, 41, 1, 70, 42, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
            75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 39, 1, 71,
            41, 1, 71, 42, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
            76, 1, 71, 35, 1, 64, 39, 1, 64, 41, 1, 64, 42, 1, 64, 2, 1, 11, 3, 1, 11,
            10, 1, 11, 12, 1, 11, 13, 1, 11, 16, 1, 11, 59, 1, 11, 64, 1, 11, 65, 1, 11,
            2, 1, 100, 3, 1, 100, 10, 1, 100, 12, 1, 100, 13, 1, 100, 16, 1, 100, 59, 1,
            100, 64, 1, 100, 65, 1, 100, 2, 1, 117, 3, 1, 117, 10, 1, 117, 12, 1, 117,
            13, 1, 117, 16, 1, 117, 64, 1, 117, 65, 1, 117, 2, 1, 115, 3, 1, 115, 4, 1,
            115, 5, 1, 115, 6, 1, 115, 7, 1, 115, 9, 1, 115, 10, 1, 115, 12, 1, 115, 13,
            1, 115, 16, 1, 115, 59, 1, 115, 64, 1, 115, 65, 1, 115, 2, 1, 65, 3, 1, 65,
            10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1, 65,
            64, 1, 65, 65, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66,
            16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66,
            65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
            2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 18, 1, 72,
            34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72,
            72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
            2, 1, 73, 3, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73,
            34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73,
            72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73,
            2, 1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1, 67,
            34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67,
            72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3, 1, 68,
            10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1, 68, 35, 1, 68,
            36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
            74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12, 1, 69,
            13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69,
            64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
            76, 1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70,
            18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1, 71,
            3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1, 71,
            35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71,
            73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64, 3, 1, 64, 10, 1, 64,
            12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64,
            2, 1, 116, 3, 1, 116, 4, 1, 116, 5, 1, 116, 6, 1, 116, 7, 1, 116, 9, 1, 116,
            10, 1, 116, 12, 1, 116, 13, 1, 116, 16, 1, 116, 59, 1, 116, 64, 1, 116, 65,
            1, 116, 2, 1, 12, 3, 1, 12, 10, 1, 12, 12, 1, 12, 13, 1, 12, 16, 1, 12, 59,
            1, 12, 64, 1, 12, 65, 1, 12, 2, 1, 102, 3, 1, 102, 10, 1, 102, 12, 1, 102,
            13, 1, 102, 16, 1, 102, 65, 1, 102, 2, 1, 101, 3, 1, 101, 10, 1, 101, 12, 1,
            101, 13, 1, 101, 16, 1, 101, 59, 1, 101, 64, 1, 101, 65, 1, 101, 3, 1, 104,
            10, 1, 104, 12, 1, 104, 13, 1, 104, 16, 1, 104, 65, 1, 104, 3, 1, 117, 4, 1,
            117, 5, 1, 117, 6, 1, 117, 7, 1, 117, 9, 1, 117, 10, 1, 117, 12, 1, 117, 13,
            1, 117, 16, 1, 117, 59, 1, 117, 65, 1, 117, 3, 1, 14, 4, 1, 14, 5, 1, 14, 6,
            1, 14, 7, 1, 14, 9, 1, 14, 10, 1, 14, 12, 1, 14, 13, 1, 14, 16, 1, 14, 59, 1,
            14, 65, 1, 14, 31, 1, 99, 32, 1, 99, 38, 1, 99, 53, 1, 99, 54, 1, 99, 55, 1,
            99, 56, 1, 99, 57, 1, 99, 58, 1, 99, 62, 1, 99, 79, 1, 99, 2, 1, 117, 3, 1,
            117, 10, 1, 117, 12, 1, 117, 13, 1, 117, 16, 1, 117, 59, 1, 117, 64, 1, 117,
            2, 1, 102, 3, 1, 102, 10, 1, 102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 59, 1,
            102, 3, 1, 104, 10, 1, 104, 12, 1, 104, 13, 1, 104, 16, 1, 104, 59, 1, 104,
            3, 1, 15, 4, 1, 15, 5, 1, 15, 6, 1, 15, 7, 1, 15, 9, 1, 15, 10, 1, 15, 12, 1,
            15, 13, 1, 15, 16, 1, 15, 59, 1, 15, 65, 1, 15, 3, 1, 121, 10, 1, 121, 12, 1,
            121, 13, 1, 121, 16, 1, 121, 59, 1, 121, 55, 1, 17, 58, 1, 17, 55, 1, 18, 58,
            1, 18, 55, 1, 19, 58, 1, 19, 55, 1, 20, 58, 1, 20, 55, 1, 21, 58, 1, 21, 55,
            1, 22, 58, 1, 22, 3, 1, 118, 4, 1, 118, 5, 1, 118, 6, 1, 118, 7, 1, 118, 10,
            1, 118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 59, 1, 118, 65, 1, 118, 3, 1, 16,
            4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16,
            1, 16, 59, 1, 16, 3, 1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1,
            65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 65, 1,
            65, 3, 1, 66, 4, 1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1, 66,
            13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66,
            65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
            3, 1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72, 13,
            1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 65,
            1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
            1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 10, 1,
            73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1,
            73, 59, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1,
            73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4, 1, 67, 5, 1, 67, 6, 1, 67,
            7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67,
            36, 1, 67, 37, 1, 67, 59, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7,
            1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36,
            1, 68, 37, 1, 68, 59, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74,
            1, 68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1,
            69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1,
            69, 37, 1, 69, 59, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1,
            69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70,
            10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
            37, 1, 70, 59, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
            75, 1, 70, 76, 1, 70, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10,
            1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37,
            1, 71, 59, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75,
            1, 71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1, 64, 10, 1,
            64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 65, 1, 64, 3, 1,
            120, 10, 1, 120, 12, 1, 120, 13, 1, 120, 16, 1, 120, 59, 1, 120, 3, 1, 119,
            4, 1, 119, 5, 1, 119, 6, 1, 119, 7, 1, 119, 10, 1, 119, 12, 1, 119, 13, 1,
            119, 16, 1, 119, 59, 1, 119, 65, 1, 119, 3, 1, 13, 10, 1, 13, 12, 1, 13, 13,
            1, 13, 16, 1, 13, 59, 1, 13, 65, 1, 13, 3, 1, 103, 10, 1, 103, 12, 1, 103,
            13, 1, 103, 16, 1, 103, 59, 1, 103, 65, 1, 103, 10, 1, 106, 12, 1, 106, 13,
            1, 106, 16, 1, 106, 59, 1, 106, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23,
            59, 1, 23, 10, 1, 105, 12, 1, 105, 13, 1, 105, 16, 1, 105, 59, 1, 105, 65, 1,
            105, 12, 1, 108, 13, 1, 108, 16, 1, 108, 59, 1, 108, 12, 1, 24, 13, 1, 24,
            16, 1, 24, 59, 1, 24, 65, 1, 24, 12, 1, 107, 13, 1, 107, 16, 1, 107, 59, 1,
            107, 65, 1, 107, 13, 1, 110, 16, 1, 110, 59, 1, 110, 13, 1, 25, 16, 1, 25,
            59, 1, 25, 13, 1, 109, 16, 1, 109, 59, 1, 109, 65, 1, 109, 16, 1, 112, 59, 1,
            112, 16, 1, 125, 59, 1, 125, 64, 1, 125, 65, 1, 125, 16, 1, 129, 59, 1, 129,
            64, 1, 129, 16, 1, 28, 59, 1, 28, 64, 1, 28, 65, 1, 28, 16, 1, 29, 59, 1, 29,
            64, 1, 29, 65, 1, 29, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65,
            59, 1, 65, 64, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
            36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
            74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72, 34, 1, 72,
            35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72,
            73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 14, 1, 73,
            15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73,
            64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73,
            77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67,
            36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68,
            35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
            73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69, 16, 1, 69,
            34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69,
            72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70, 15, 1, 70,
            16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70,
            71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 14, 1, 71,
            15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71,
            64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
            14, 1, 64, 15, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 16, 1, 128,
            59, 1, 128, 64, 1, 128, 65, 1, 128, 16, 1, 27, 59, 1, 27, 64, 1, 27, 65, 1,
            27, 16, 1, 127, 59, 1, 127, 16, 1, 126, 59, 1, 126, 64, 1, 126, 65, 1, 126,
            16, 1, 26, 59, 1, 26, 65, 1, 26, 16, 1, 111, 59, 1, 111, 65, 1, 111, 59, 1,
            114, 65, 1, 114, 59, 1, 132, 65, 1, 132, 59, 1, 130, 65, 1, 130, 59, 1, 131,
            65, 1, 131, 59, 1, 30, 65, 1, 30, 59, 1, 113, 65, 1, 113, 59, 1, 10, 65, 1,
            10, 3, 1, 121, 10, 1, 121, 12, 1, 121, 13, 1, 121, 16, 1, 121, 65, 1, 121, 3,
            1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1,
            16, 16, 1, 16, 65, 1, 16, 3, 1, 120, 10, 1, 120, 12, 1, 120, 13, 1, 120, 16,
            1, 120, 65, 1, 120, 10, 1, 106, 12, 1, 106, 13, 1, 106, 16, 1, 106, 65, 1,
            106, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 65, 1, 23, 12, 1, 108, 13,
            1, 108, 16, 1, 108, 65, 1, 108, 12, 1, 122, 13, 1, 122, 16, 1, 122, 64, 1,
            122, 65, 1, 122, 12, 1, 124, 13, 1, 124, 16, 1, 124, 65, 1, 124, 12, 1, 123,
            13, 1, 123, 16, 1, 123, 64, 1, 123, 65, 1, 123, 13, 1, 110, 16, 1, 110, 65,
            1, 110, 13, 1, 25, 16, 1, 25, 65, 1, 25, 16, 1, 112, 65, 1, 112, 16, 1, 129,
            64, 1, 129, 65, 1, 129, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1,
            65, 64, 1, 65, 65, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1,
            66, 36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1,
            66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72, 34, 1,
            72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1,
            72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 14, 1,
            73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1,
            73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
            73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1,
            67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1,
            67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1,
            68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1,
            68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69, 16, 1,
            69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1,
            69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70, 15, 1,
            70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1,
            70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 14, 1,
            71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1,
            71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
            71, 14, 1, 64, 15, 1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 16, 1,
            127, 65, 1, 127, 21, 1, 138, 59, 1, 135, 21, 1, 136, 21, 1, 137, 64, 1, 32,
            65, 1, 32, 64, 1, 139, 65, 1, 139, 65, 1, 141, 64, 1, 140, 65, 1, 140, 65, 1,
            31, 3, 1, 34, 64, 1, 34, 65, 1, 34, 3, 1, 142, 64, 1, 142, 65, 1, 142, 3, 1,
            144, 65, 1, 144, 3, 1, 143, 64, 1, 143, 65, 1, 143, 65, 1, 106, 65, 1, 33,
            65, 1, 106, 65, 1, 35, 27, 1, 153, 28, 1, 49, 29, 1, 49, 31, 1, 49, 33, 1,
            49, 59, 1, 49, 60, 1, 49, 61, 1, 49, 64, 1, 49, 65, 1, 49, 70, 1, 49, 59, 1,
            170, 64, 1, 170, 59, 1, 172, 59, 1, 171, 64, 1, 171, 28, 1, 51, 29, 1, 51,
            31, 1, 51, 33, 1, 51, 59, 1, 51, 60, 1, 51, 61, 1, 51, 64, 1, 51, 65, 1, 51,
            70, 1, 51, 28, 1, 50, 29, 1, 50, 31, 1, 50, 33, 1, 50, 59, 1, 50, 60, 1, 50,
            61, 1, 50, 64, 1, 50, 65, 1, 50, 70, 1, 50, 59, 1, 151, 64, 1, 151, 28, 1,
            40, 29, 1, 40, 31, 1, 40, 33, 1, 40, 59, 1, 40, 64, 1, 40, 28, 1, 38, 29, 1,
            38, 31, 1, 38, 33, 1, 38, 59, 1, 38, 64, 1, 38, 28, 1, 39, 29, 1, 39, 31, 1,
            39, 33, 1, 39, 59, 1, 39, 64, 1, 39, 28, 1, 41, 29, 1, 41, 31, 1, 41, 33, 1,
            41, 59, 1, 41, 64, 1, 41, 28, 1, 65, 29, 1, 65, 31, 1, 65, 33, 1, 65, 34, 1,
            65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 28, 1, 66, 29, 1, 66, 31, 1, 66, 33, 1,
            66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1,
            66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 28, 1, 72, 29, 1,
            72, 31, 1, 72, 33, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1,
            72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
            72, 77, 1, 72, 78, 1, 72, 28, 1, 73, 29, 1, 73, 31, 1, 73, 33, 1, 73, 34, 1,
            73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1,
            73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 28, 1,
            67, 29, 1, 67, 31, 1, 67, 33, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
            67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1,
            67, 76, 1, 67, 28, 1, 68, 29, 1, 68, 31, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1,
            68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
            68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 28, 1, 69, 29, 1, 69, 31, 1, 69, 33, 1,
            69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1,
            69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 28, 1, 70, 29, 1,
            70, 31, 1, 70, 33, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1,
            70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
            70, 28, 1, 71, 29, 1, 71, 31, 1, 71, 33, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1,
            71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1,
            71, 75, 1, 71, 76, 1, 71, 28, 1, 64, 29, 1, 64, 31, 1, 64, 33, 1, 64, 35, 1,
            64, 59, 1, 64, 64, 1, 64, 28, 1, 148, 29, 1, 148, 31, 1, 148, 33, 1, 148, 59,
            1, 148, 64, 1, 148, 59, 1, 150, 64, 1, 150, 28, 1, 149, 29, 1, 149, 31, 1,
            149, 33, 1, 149, 59, 1, 149, 64, 1, 149, 59, 1, 37, 64, 1, 37, 59, 1, 145,
            64, 1, 145, 59, 1, 147, 59, 1, 146, 64, 1, 146, 65, 1, 36, 65, 1, 42, 55, 1,
            162, 59, 1, 157, 59, 1, 154, 64, 1, 154, 59, 1, 156, 55, 1, 162, 59, 1, 155,
            64, 1, 155, 59, 1, 44, 64, 1, 44, 60, 1, 160, 60, 1, 158, 60, 1, 159, 61, 1,
            179, 55, 1, 162, 70, 1, 182, 70, 1, 180, 70, 1, 181, 31, 1, 53, 32, 1, 53,
            38, 1, 53, 46, 1, 53, 48, 1, 53, 49, 1, 53, 50, 1, 53, 51, 1, 53, 52, 1, 53,
            53, 1, 53, 54, 1, 53, 55, 1, 53, 56, 1, 53, 57, 1, 53, 58, 1, 53, 61, 1, 53,
            62, 1, 53, 34, 1, 65, 35, 1, 65, 60, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66,
            37, 1, 66, 60, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
            76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 60, 1, 72, 71, 1, 72,
            72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
            34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 60, 1, 73, 71, 1, 73, 72, 1, 73,
            73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
            35, 1, 67, 36, 1, 67, 37, 1, 67, 60, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
            74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
            60, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
            34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 60, 1, 69, 71, 1, 69, 72, 1, 69,
            73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70,
            37, 1, 70, 60, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
            76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 60, 1, 71, 71, 1, 71,
            72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 60, 1, 64,
            31, 1, 56, 32, 1, 56, 38, 1, 56, 46, 1, 56, 48, 1, 56, 49, 1, 56, 50, 1, 56,
            51, 1, 56, 52, 1, 56, 53, 1, 56, 54, 1, 56, 55, 1, 56, 56, 1, 56, 57, 1, 56,
            58, 1, 56, 61, 1, 56, 62, 1, 56, 65, 1, 190, 65, 1, 189, 31, 1, 58, 32, 1,
            58, 38, 1, 58, 46, 1, 58, 48, 1, 58, 49, 1, 58, 50, 1, 58, 51, 1, 58, 52, 1,
            58, 53, 1, 58, 54, 1, 58, 55, 1, 58, 56, 1, 58, 57, 1, 58, 58, 1, 58, 61, 1,
            58, 62, 1, 58, 69, 1, 61, 82, 1, 61, 69, 1, 62, 82, 1, 62, 61, 1, 186, 64, 1,
            186, 61, 1, 60, 64, 1, 60, 34, 1, 65, 35, 1, 65, 61, 1, 65, 64, 1, 65, 34, 1,
            66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 61, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1,
            66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1,
            72, 37, 1, 72, 61, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1,
            72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1,
            73, 37, 1, 73, 61, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1,
            73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1,
            67, 37, 1, 67, 61, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
            67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 61, 1,
            68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1,
            68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 61, 1, 69, 64, 1, 69, 71, 1,
            69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1,
            70, 36, 1, 70, 37, 1, 70, 61, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
            70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
            71, 61, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
            71, 76, 1, 71, 35, 1, 64, 61, 1, 64, 64, 1, 64, 69, 1, 63, 82, 1, 63, 61, 1,
            188, 61, 1, 187, 64, 1, 187, 31, 1, 57, 32, 1, 57, 38, 1, 57, 46, 1, 57, 48,
            1, 57, 49, 1, 57, 50, 1, 57, 51, 1, 57, 52, 1, 57, 53, 1, 57, 54, 1, 57, 55,
            1, 57, 56, 1, 57, 57, 1, 57, 58, 1, 57, 61, 1, 57, 62, 1, 57, 31, 1, 176, 32,
            1, 176, 38, 1, 176, 46, 1, 176, 48, 1, 176, 49, 1, 176, 50, 1, 176, 51, 1,
            176, 52, 1, 176, 53, 1, 176, 54, 1, 176, 55, 1, 176, 56, 1, 176, 57, 1, 176,
            58, 1, 176, 61, 1, 176, 62, 1, 176, 31, 1, 59, 32, 1, 59, 38, 1, 59, 46, 1,
            59, 48, 1, 59, 49, 1, 59, 50, 1, 59, 51, 1, 59, 52, 1, 59, 53, 1, 59, 54, 1,
            59, 55, 1, 59, 56, 1, 59, 57, 1, 59, 58, 1, 59, 61, 1, 59, 62, 1, 59, 61, 1,
            178, 31, 1, 177, 32, 1, 177, 38, 1, 177, 46, 1, 177, 48, 1, 177, 49, 1, 177,
            50, 1, 177, 51, 1, 177, 52, 1, 177, 53, 1, 177, 54, 1, 177, 55, 1, 177, 56,
            1, 177, 57, 1, 177, 58, 1, 177, 61, 1, 177, 62, 1, 177, 0, 1, 52, 19, 1, 52,
            22, 1, 52, 24, 1, 52, 25, 1, 52, 31, 1, 52, 32, 1, 52, 38, 1, 52, 41, 1, 52,
            43, 1, 52, 44, 1, 52, 45, 1, 52, 46, 1, 52, 48, 1, 52, 49, 1, 52, 50, 1, 52,
            51, 1, 52, 52, 1, 52, 53, 1, 52, 54, 1, 52, 55, 1, 52, 56, 1, 52, 57, 1, 52,
            58, 1, 52, 61, 1, 52, 62, 1, 52, 85, 1, 52, 31, 1, 55, 32, 1, 55, 38, 1, 55,
            46, 1, 55, 48, 1, 55, 49, 1, 55, 50, 1, 55, 51, 1, 55, 52, 1, 55, 53, 1, 55,
            54, 1, 55, 55, 1, 55, 56, 1, 55, 57, 1, 55, 58, 1, 55, 61, 1, 55, 62, 1, 55,
            31, 1, 185, 32, 1, 185, 38, 1, 185, 46, 1, 185, 48, 1, 185, 49, 1, 185, 50,
            1, 185, 51, 1, 185, 52, 1, 185, 53, 1, 185, 54, 1, 185, 55, 1, 185, 56, 1,
            185, 57, 1, 185, 58, 1, 185, 61, 1, 185, 62, 1, 185, 31, 1, 183, 32, 1, 183,
            38, 1, 183, 46, 1, 183, 48, 1, 183, 49, 1, 183, 50, 1, 183, 51, 1, 183, 52,
            1, 183, 53, 1, 183, 54, 1, 183, 55, 1, 183, 56, 1, 183, 57, 1, 183, 58, 1,
            183, 61, 1, 183, 62, 1, 183, 31, 1, 184, 32, 1, 184, 38, 1, 184, 46, 1, 184,
            48, 1, 184, 49, 1, 184, 50, 1, 184, 51, 1, 184, 52, 1, 184, 53, 1, 184, 54,
            1, 184, 55, 1, 184, 56, 1, 184, 57, 1, 184, 58, 1, 184, 61, 1, 184, 62, 1,
            184, 31, 1, 54, 32, 1, 54, 38, 1, 54, 46, 1, 54, 48, 1, 54, 49, 1, 54, 50, 1,
            54, 51, 1, 54, 52, 1, 54, 53, 1, 54, 54, 1, 54, 55, 1, 54, 56, 1, 54, 57, 1,
            54, 58, 1, 54, 61, 1, 54, 62, 1, 54, 0, 1, 43, 19, 1, 43, 22, 1, 43, 24, 1,
            43, 25, 1, 43, 43, 1, 43, 44, 1, 43, 45, 1, 43, 85, 1, 43, 61, 1, 166, 61, 1,
            46, 64, 1, 46, 61, 1, 163, 64, 1, 163, 61, 1, 165, 61, 1, 164, 64, 1, 164, 0,
            1, 45, 19, 1, 45, 22, 1, 45, 24, 1, 45, 25, 1, 45, 43, 1, 45, 44, 1, 45, 45,
            1, 45, 85, 1, 45, 61, 1, 175, 64, 1, 175, 61, 1, 173, 64, 1, 173, 61, 1, 174,
            64, 1, 174, 61, 1, 48, 64, 1, 48, 61, 1, 167, 64, 1, 167, 61, 1, 169, 61, 1,
            168, 64, 1, 168, 0, 1, 47, 19, 1, 47, 22, 1, 47, 24, 1, 47, 25, 1, 47, 43, 1,
            47, 44, 1, 47, 45, 1, 47, 85, 1, 47, 0, 1, 95, 19, 1, 95, 22, 1, 95, 24, 1,
            95, 25, 1, 95, 43, 1, 95, 44, 1, 95, 45, 1, 95, 85, 1, 95, 0, 1, 1, 19, 1, 1,
            22, 1, 1, 24, 1, 1, 25, 1, 1, 43, 1, 1, 44, 1, 1, 45, 1, 1, 85, 1, 1, 0, 1,
            2, 19, 1, 2, 22, 1, 2, 24, 1, 2, 25, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1, 2, 85,
            1, 2, 0, 1, 3, 19, 1, 3, 22, 1, 3, 24, 1, 3, 25, 1, 3, 43, 1, 3, 44, 1, 3,
            45, 1, 3, 85, 1, 3, 0, 1, 4, 19, 1, 4, 22, 1, 4, 24, 1, 4, 25, 1, 4, 43, 1,
            4, 44, 1, 4, 45, 1, 4, 85, 1, 4, 0, 1, 5, 19, 1, 5, 22, 1, 5, 24, 1, 5, 25,
            1, 5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 85, 1, 5, 0, 1, 6, 19, 1, 6, 22, 1, 6,
            24, 1, 6, 25, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 85, 1, 6, 0, 1, 7, 19, 1,
            7, 22, 1, 7, 24, 1, 7, 25, 1, 7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 85, 1, 7, 0,
            1, 8, 19, 1, 8, 22, 1, 8, 24, 1, 8, 25, 1, 8, 43, 1, 8, 44, 1, 8, 45, 1, 8,
            85, 1, 8, 0, 1, 9, 19, 1, 9, 22, 1, 9, 24, 1, 9, 25, 1, 9, 43, 1, 9, 44, 1,
            9, 45, 1, 9, 85, 1, 9, 85, 1, 97, 0, 1, 96, 19, 1, 96, 22, 1, 96, 24, 1, 96,
            25, 1, 96, 43, 1, 96, 44, 1, 96, 45, 1, 96, 85, 1, 96, 85, 1, 0,
        ],
        reduce_offsets: &[
            0, 0, 0, 33, 33, 33, 168, 168, 168, 177, 183, 192, 195, 195, 198, 198, 324,
            459, 594, 729, 864, 999, 999, 1002, 1002, 1002, 1035, 1035, 1035, 1035, 1065,
            1068, 1068, 1194, 1194, 1251, 1251, 1314, 1314, 1440, 1566, 1569, 1575, 1575,
            1587, 1602, 1605, 1605, 1620, 1620, 1746, 1746, 1872, 1872, 1935, 1935, 1992,
            1992, 2049, 2049, 2106, 2106, 2163, 2163, 2220, 2220, 2355, 2355, 2490, 2490,
            2502, 2502, 2628, 2628, 2664, 2664, 2706, 2706, 2715, 2715, 2751, 2751, 2793,
            2793, 2829, 2829, 2865, 2865, 2901, 2901, 2937, 3072, 3072, 3207, 3210, 3210,
            3216, 3216, 3351, 3477, 3480, 3480, 3489, 3489, 3522, 3522, 3561, 3561, 3600,
            3600, 3633, 3633, 3666, 3666, 3699, 3699, 3732, 3732, 3765, 3765, 3771, 3771,
            3771, 3780, 3780, 3813, 3813, 3852, 3852, 3891, 3891, 3924, 3924, 3957, 3957,
            3990, 3990, 4023, 4023, 4056, 4056, 4062, 4062, 4071, 4071, 4086, 4086, 4125,
            4125, 4170, 4170, 4215, 4215, 4254, 4254, 4293, 4293, 4332, 4332, 4371, 4371,
            4410, 4410, 4422, 4449, 4476, 4500, 4500, 4542, 4542, 4575, 4575, 4632, 4632,
            4695, 4695, 4758, 4758, 4815, 4815, 4872, 4872, 4929, 4929, 4986, 4986, 5043,
            5043, 5073, 5115, 5142, 5163, 5163, 5190, 5208, 5208, 5244, 5280, 5280, 5313,
            5313, 5337, 5358, 5358, 5376, 5376, 5376, 5412, 5430, 5436, 5436, 5442, 5442,
            5448, 5448, 5454, 5454, 5460, 5460, 5466, 5499, 5499, 5499, 5499, 5529, 5529,
            5568, 5568, 5631, 5631, 5700, 5700, 5769, 5769, 5832, 5832, 5895, 5895, 5958,
            5958, 6021, 6021, 6084, 6084, 6120, 6138, 6171, 6192, 6213, 6228, 6228, 6243,
            6261, 6273, 6273, 6273, 6288, 6303, 6312, 6312, 6321, 6333, 6339, 6339, 6339,
            6351, 6360, 6372, 6384, 6384, 6405, 6405, 6450, 6450, 6501, 6501, 6552, 6552,
            6597, 6597, 6642, 6642, 6687, 6687, 6732, 6732, 6777, 6777, 6795, 6807, 6819,
            6825, 6825, 6837, 6846, 6855, 6861, 6861, 6867, 6867, 6873, 6879, 6885, 6891,
            6897, 6915, 6915, 6915, 6915, 6945, 6963, 6978, 6978, 6993, 7005, 7005, 7005,
            7020, 7032, 7032, 7047, 7056, 7056, 7065, 7071, 7071, 7071, 7080, 7080, 7101,
            7101, 7146, 7146, 7197, 7197, 7248, 7248, 7293, 7293, 7338, 7338, 7383, 7383,
            7428, 7428, 7473, 7473, 7491, 7497, 7497, 7497, 7500, 7500, 7503, 7503, 7503,
            7506, 7509, 7509, 7509, 7509, 7509, 7515, 7521, 7524, 7524, 7530, 7533, 7533,
            7533, 7533, 7533, 7542, 7551, 7557, 7557, 7566, 7569, 7572, 7572, 7575, 7578,
            7581, 7581, 7581, 7581, 7611, 7611, 7611, 7617, 7620, 7620, 7626, 7626, 7656,
            7656, 7686, 7692, 7710, 7710, 7728, 7728, 7746, 7746, 7764, 7764, 7788, 7788,
            7836, 7836, 7890, 7890, 7944, 7944, 7992, 7992, 8040, 8040, 8088, 8088, 8136,
            8136, 8184, 8184, 8205, 8223, 8229, 8247, 8253, 8259, 8262, 8262, 8268, 8268,
            8271, 8271, 8271, 8271, 8274, 8274, 8280, 8286, 8289, 8292, 8298, 8298, 8298,
            8304, 8304, 8307, 8307, 8310, 8313, 8313, 8316, 8319, 8319, 8322, 8322, 8325,
            8328, 8328, 8328, 8328, 8379, 8379, 8379, 8379, 8388, 8388, 8421, 8421, 8460,
            8460, 8499, 8499, 8532, 8532, 8565, 8565, 8598, 8598, 8631, 8631, 8664, 8664,
            8670, 8670, 8670, 8670, 8670, 8670, 8721, 8724, 8727, 8727, 8778, 8778, 8778,
            8778, 8784, 8790, 8796, 8796, 8796, 8802, 8802, 8814, 8814, 8850, 8850, 8892,
            8892, 8934, 8934, 8970, 8970, 9006, 9006, 9042, 9042, 9078, 9078, 9114, 9114,
            9123, 9123, 9129, 9132, 9132, 9138, 9138, 9189, 9240, 9240, 9291, 9294, 9345,
            9345, 9426, 9477, 9528, 9528, 9579, 9630, 9681, 9708, 9708, 9711, 9711, 9711,
            9717, 9723, 9726, 9726, 9732, 9732, 9759, 9759, 9759, 9765, 9765, 9765, 9771,
            9777, 9783, 9789, 9792, 9792, 9798, 9798, 9825, 9825, 9825, 9852, 9852, 9879,
            9879, 9906, 9906, 9933, 9933, 9960, 9960, 9987, 9987, 10014, 10041, 10068,
            10095, 10098, 10125, 10128,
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
    const PLAN_REDUCTIONS: bool = true;
    #[inline(always)]
    fn plan_reduction(state: usize, class: usize) -> bool {
        const STATES: &[u16] = &[
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 1u16,
            0u16, 0u16, 0u16, 1u16, 0u16, 0u16, 0u16, 0u16, 1u16, 0u16, 1u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 16u16, 4u16, 0u16, 0u16, 4u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 4u16, 0u16, 0u16, 0u16, 16u16, 0u16, 16u16,
            0u16, 16u16, 0u16, 16u16, 0u16, 16u16, 0u16, 16u16, 0u16, 16u16, 0u16, 16u16,
            0u16, 16u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16,
            0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 1u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 8u16, 0u16, 8u16, 0u16, 8u16,
            0u16, 8u16, 0u16, 8u16, 0u16, 8u16, 0u16, 8u16, 0u16, 8u16, 0u16, 8u16, 0u16,
            8u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 2u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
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
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
        ];
        const CLASSES: &[u16] = &[
            0u16, 0u16, 1u16, 1u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 3u16, 0u16, 7u16,
            7u16, 0u16, 0u16, 7u16, 0u16, 1u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 8u16, 0u16, 0u16, 0u16, 0u16,
            17u16, 8u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
        ];
        STATES[state] & CLASSES[class] != 0
    }
    #[inline(always)]
    fn default_reduction(state: usize, class: Self::TermClass) -> Option<usize> {
        static MASKS: [u64; 1184usize] = [
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 7146825580544u64,
            0u64, 0u64, 0u64, 7146825580544u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            4398046511104u64, 0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64,
            18158522213136200956u64, 262027u64, 18158522213136200956u64, 262027u64,
            18158522213136200956u64, 262027u64, 18158522213136200956u64, 262027u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64, 0u64,
            13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 18158522213136200956u64, 262027u64, 0u64,
            0u64, 18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 18158522213136200956u64, 262027u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 18158522213136200956u64, 262027u64, 13258605818557101308u64, 262019u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303502348u64, 3u64, 576460752303502348u64, 3u64, 0u64, 0u64, 0u64,
            0u64, 576460752303503100u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503100u64, 3u64,
            576460752303502348u64, 3u64, 0u64, 0u64, 0u64, 0u64, 576460752303502348u64,
            3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503096u64, 2u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 576460752303503096u64, 2u64, 0u64, 0u64,
            324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64, 0u64, 0u64,
            0u64, 324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64, 0u64,
            0u64, 0u64, 324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64,
            0u64, 576460752303502584u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 576460752303502584u64, 2u64, 576460752303502344u64,
            2u64, 576460752303502344u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303502336u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303501312u64, 2u64, 576460752303501312u64, 2u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 576460752303497216u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 576460752303489024u64, 3u64, 0u64, 0u64, 576460752303489024u64, 3u64,
            576460752303489024u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303489024u64, 3u64,
            576460752303489024u64, 3u64, 0u64, 0u64, 0u64, 0u64, 576460752303489024u64,
            3u64, 576460752303489024u64, 2u64, 576460752303489024u64, 2u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303423488u64, 2u64,
            576460752303423488u64, 2u64, 576460752303423488u64, 2u64,
            576460752303423488u64, 2u64, 576460752303423488u64, 2u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2097152u64, 0u64, 2097152u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 3u64, 0u64, 3u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 3u64, 0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 8u64, 3u64, 0u64, 0u64, 0u64, 0u64, 8u64, 3u64,
            0u64, 0u64, 0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 4035225277666689024u64, 67u64, 0u64, 0u64,
            0u64, 0u64, 576460752303423488u64, 1u64, 0u64, 0u64, 0u64, 0u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 4035225277666689024u64, 67u64, 0u64,
            0u64, 4035225277666689024u64, 67u64, 0u64, 0u64, 576460763846148096u64, 1u64,
            0u64, 0u64, 576460763846148096u64, 1u64, 0u64, 0u64, 576460763846148096u64,
            1u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460763846148096u64, 1u64, 0u64, 0u64,
            576460763846148096u64, 1u64, 576460752303423488u64, 1u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 0u64, 0u64, 576460752303423488u64,
            1u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2u64,
            0u64, 0u64, 0u64, 0u64, 576460752303423488u64, 1u64, 0u64, 0u64, 0u64, 0u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 0u64, 0u64, 576460752303423488u64,
            1u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 1152921504606846976u64, 0u64,
            1152921504606846976u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 64u64, 0u64, 64u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 7493778955032330240u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 7493778955032330240u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 7493778955032330240u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 262176u64, 0u64, 262176u64,
            2305843009213693952u64, 1u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 262176u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64, 1u64,
            0u64, 0u64, 7493778955032330240u64, 0u64, 7493778955032330240u64, 0u64, 0u64,
            0u64, 7493778955032330240u64, 0u64, 0u64, 0u64, 7493778955032330240u64, 0u64,
            0u64, 0u64, 7493842726761791489u64, 2097152u64, 7493778955032330240u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 7493778955032330240u64, 0u64, 7493778955032330240u64,
            0u64, 7493778955032330240u64, 0u64, 61572706205697u64, 2097152u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64, 1u64,
            2305843009213693952u64, 1u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64,
            1u64, 0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64, 1u64,
            2305843009213693952u64, 1u64, 2305843009213693952u64, 1u64,
            2305843009213693952u64, 1u64, 0u64, 0u64, 0u64, 0u64, 2305843009213693952u64,
            1u64, 0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64, 0u64, 0u64,
            61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64,
            0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64,
            2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64, 0u64, 0u64,
            61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64,
            61572706205697u64, 2097152u64, 61572706205697u64, 2097152u64,
            61572706205697u64, 2097152u64, 0u64, 0u64, 61572706205697u64, 2097152u64,
            0u64, 2097152u64,
        ];
        static RULES: [u16; 592usize] = [
            0u16, 0u16, 0u16, 0u16, 0u16, 93u16, 0u16, 0u16, 194u16, 0u16, 195u16, 0u16,
            0u16, 198u16, 0u16, 81u16, 91u16, 92u16, 88u16, 89u16, 90u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 79u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 75u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 76u16, 0u16, 77u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 86u16, 0u16, 94u16, 0u16, 0u16, 0u16,
            80u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 85u16, 0u16, 84u16, 0u16, 0u16,
            0u16, 0u16, 95u16, 78u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 12u16, 101u16, 0u16, 0u16, 116u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 117u16, 13u16, 0u16, 0u16, 102u16, 0u16, 0u16, 0u16,
            15u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 16u16, 0u16,
            18u16, 0u16, 19u16, 0u16, 20u16, 0u16, 21u16, 0u16, 22u16, 0u16, 23u16,
            119u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 120u16, 14u16, 104u16, 0u16, 0u16, 0u16, 106u16, 0u16, 0u16, 0u16,
            25u16, 108u16, 0u16, 0u16, 0u16, 110u16, 0u16, 0u16, 0u16, 126u16, 0u16,
            29u16, 30u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 129u16, 28u16,
            0u16, 0u16, 127u16, 27u16, 112u16, 0u16, 0u16, 0u16, 0u16, 131u16, 132u16,
            31u16, 114u16, 11u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 137u16, 138u16, 0u16, 0u16, 0u16, 0u16, 33u16, 140u16,
            0u16, 0u16, 141u16, 32u16, 0u16, 0u16, 0u16, 0u16, 0u16, 143u16, 0u16, 0u16,
            144u16, 0u16, 34u16, 0u16, 0u16, 36u16, 0u16, 0u16, 0u16, 0u16, 50u16, 0u16,
            0u16, 171u16, 0u16, 0u16, 172u16, 0u16, 52u16, 0u16, 51u16, 0u16, 41u16,
            0u16, 39u16, 0u16, 40u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 149u16, 0u16, 150u16, 38u16, 146u16, 0u16, 0u16, 147u16, 0u16, 37u16,
            0u16, 0u16, 0u16, 43u16, 0u16, 0u16, 155u16, 0u16, 0u16, 156u16, 0u16, 0u16,
            45u16, 0u16, 0u16, 0u16, 159u16, 160u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            181u16, 182u16, 0u16, 0u16, 0u16, 54u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 57u16, 0u16, 0u16, 0u16,
            59u16, 0u16, 0u16, 0u16, 62u16, 63u16, 187u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 64u16, 0u16, 0u16, 188u16, 0u16, 58u16,
            177u16, 0u16, 60u16, 0u16, 178u16, 0u16, 53u16, 56u16, 0u16, 0u16, 184u16,
            185u16, 55u16, 44u16, 0u16, 0u16, 0u16, 0u16, 47u16, 164u16, 0u16, 0u16,
            165u16, 0u16, 46u16, 0u16, 0u16, 0u16, 0u16, 0u16, 174u16, 175u16, 49u16,
            168u16, 0u16, 0u16, 169u16, 0u16, 48u16, 0u16, 0u16, 96u16, 0u16, 2u16, 0u16,
            3u16, 0u16, 4u16, 0u16, 5u16, 0u16, 6u16, 0u16, 7u16, 8u16, 9u16, 10u16,
            0u16, 97u16, 1u16,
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
    const XOR_CONTINUATIONS: bool = true;
    const BATCH_ACTIONS: &'static [u32] = {
        static CELLS: [u32; 51504usize] = {
            let direct = <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap();
            let offsets = [
                31u16, 8u16, 1u16, 2u16, 2u16, 0u16, 0u16, 53u16, 14u16, 49u16, 32u16,
                1u16, 6u16, 34u16, 0u16, 9u16, 3u16, 10u16, 8u16, 11u16, 14u16, 0u16,
                0u16, 15u16, 16u16, 1u16, 17u16, 0u16, 18u16, 0u16, 0u16, 84u16, 2u16,
                1u16, 0u16, 0u16, 208u16, 1u16, 1u16, 38u16, 68u16, 29u16, 97u16, 98u16,
                19u16, 15u16, 50u16, 40u16, 40u16, 1u16, 25u16, 229u16, 24u16, 26u16,
                412u16, 90u16, 40u16, 41u16, 37u16, 9u16, 13u16, 1u16, 34u16, 1u16, 5u16,
                8u16, 12u16, 0u16, 1u16, 3u16, 4u16, 1u16, 2u16, 4u16, 2u16, 6u16, 0u16,
                2u16, 0u16, 1u16, 2u16, 1u16, 2u16, 3u16, 6u16, 2u16, 4u16, 6u16, 10u16,
                0u16, 2u16, 0u16, 1u16, 6u16, 7u16, 2u16, 66u16, 64u16, 65u16, 79u16,
                80u16, 4u16, 0u16,
            ];
            let mut cells = [0; 51504usize];
            let mut i = 0;
            while i < 51504usize {
                let raw = direct.actions[i];
                cells[i] = if raw >> 31 != 0 {
                    (raw & !(0x3ff << 12))
                        | (offsets[(raw >> 12 & 0x3ff) as usize] as u32) << 12
                } else {
                    raw
                };
                i += 1;
            }
            let guarded = [
                2177usize, 2178usize, 2185usize, 2187usize, 2188usize, 2191usize,
                2193usize, 2239usize, 2525usize, 2526usize, 2533usize, 2535usize,
                2536usize, 2539usize, 2541usize, 2587usize, 2960usize, 2961usize,
                2968usize, 2970usize, 2971usize, 2974usize, 2976usize, 3022usize,
                3134usize, 3135usize, 3142usize, 3144usize, 3145usize, 3148usize,
                3150usize, 3196usize, 3805usize, 3840usize, 3841usize, 3844usize,
                4101usize, 4102usize, 4105usize, 4613usize, 4614usize, 4621usize,
                4623usize, 4624usize, 4627usize, 4629usize, 4675usize, 4787usize,
                4788usize, 4795usize, 4797usize, 4798usize, 4801usize, 4803usize,
                4849usize, 4961usize, 4962usize, 4969usize, 4971usize, 4972usize,
                4975usize, 4977usize, 5023usize, 5135usize, 5136usize, 5143usize,
                5145usize, 5146usize, 5149usize, 5151usize, 5197usize, 5309usize,
                5310usize, 5317usize, 5319usize, 5320usize, 5323usize, 5325usize,
                5371usize, 5483usize, 5484usize, 5491usize, 5493usize, 5494usize,
                5497usize, 5499usize, 5545usize, 6015usize, 6016usize, 6019usize,
                6415usize, 6589usize, 6763usize, 6937usize, 7111usize, 7285usize,
                7459usize, 7633usize, 7807usize, 14705usize, 14706usize, 14713usize,
                14715usize, 14716usize, 14719usize, 14721usize, 14767usize, 14879usize,
                14880usize, 14887usize, 14889usize, 14890usize, 14893usize, 14895usize,
                14941usize, 15053usize, 15054usize, 15061usize, 15063usize, 15064usize,
                15067usize, 15069usize, 15115usize, 15227usize, 15228usize, 15235usize,
                15237usize, 15238usize, 15241usize, 15243usize, 15289usize, 15401usize,
                15402usize, 15409usize, 15411usize, 15412usize, 15415usize, 15417usize,
                15463usize, 15575usize, 15576usize, 15583usize, 15585usize, 15586usize,
                15589usize, 15591usize, 15637usize, 15749usize, 15750usize, 15757usize,
                15759usize, 15760usize, 15763usize, 15765usize, 15811usize, 15923usize,
                15924usize, 15931usize, 15933usize, 15934usize, 15937usize, 15939usize,
                15985usize, 16097usize, 16098usize, 16105usize, 16107usize, 16108usize,
                16111usize, 16113usize, 16159usize, 16271usize, 16272usize, 16279usize,
                16281usize, 16282usize, 16285usize, 16287usize, 16333usize, 19634usize,
                19640usize, 19808usize, 19814usize, 19982usize, 19988usize, 20156usize,
                20162usize, 20330usize, 20336usize, 20504usize, 20510usize, 20678usize,
                20684usize, 20852usize, 20858usize, 21026usize, 21032usize, 21200usize,
                21206usize, 27154usize, 27156usize, 27157usize, 27160usize,
            ];
            let mut i = 0;
            while i < guarded.len() {
                let at = guarded[i];
                assert!(cells[at] >> 31 == 1);
                cells[at] = 0;
                i += 1;
            }
            cells
        };
        &CELLS
    };
    #[allow(long_running_const_eval)]
    const CONTINUATIONS: &'static [u64] = {
        static NEXT: [u64; 52896usize] = {
            let direct = <Parser as ::rusty_lr::parser::Parser>::DIRECT.unwrap();
            let sources = [
                105usize, 312usize, 347usize, 344usize, 447usize, 450usize, 759usize,
                756usize, 118usize, 104usize, 122usize, 120usize, 1271usize, 1274usize,
                126usize, 123usize, 129usize, 127usize, 2367usize, 131usize, 2201usize,
                2198usize, 2301usize, 2304usize, 2507usize, 2510usize, 2819usize,
                2816usize, 2919usize, 2922usize, 103usize, 247usize, 3437usize,
                3434usize, 3643usize, 3640usize, 3849usize, 3846usize, 20136usize,
                142usize, 4155usize, 4158usize, 4361usize, 4364usize, 4221usize,
                20651usize, 4773usize, 4776usize, 4979usize, 4982usize, 5185usize,
                5188usize, 5391usize, 5394usize, 5597usize, 5600usize, 5803usize,
                5806usize, 6009usize, 6012usize, 6215usize, 6218usize, 6421usize,
                6424usize, 17046usize, 2836usize, 6833usize, 6836usize, 1232usize,
                143usize, 715usize, 716usize, 7451usize, 7454usize, 7657usize, 7660usize,
                7863usize, 7866usize, 8069usize, 8072usize, 8275usize, 8278usize,
                8481usize, 8484usize, 8687usize, 8690usize, 8893usize, 8896usize,
                9099usize, 9102usize, 0usize, 1233usize, 3186usize, 0usize, 9717usize,
                9720usize, 0usize, 352usize, 351usize, 0usize, 10335usize, 10338usize,
                10541usize, 10544usize, 10747usize, 10750usize, 10953usize, 10956usize,
                11159usize, 11162usize, 11365usize, 11368usize, 11571usize, 11574usize,
                11777usize, 11780usize, 11983usize, 11986usize, 12189usize, 12192usize,
                12501usize, 12498usize, 12707usize, 12704usize, 12913usize, 12910usize,
                13119usize, 13116usize, 13325usize, 13322usize, 13531usize, 13528usize,
                13737usize, 13734usize, 13943usize, 13940usize, 14149usize, 14146usize,
                14355usize, 14352usize, 14561usize, 14558usize, 14767usize, 14764usize,
                14973usize, 14970usize, 15179usize, 15176usize, 15385usize, 15382usize,
                15591usize, 15588usize, 15797usize, 15794usize, 16003usize, 16000usize,
                16209usize, 16206usize, 16415usize, 16412usize, 16621usize, 16618usize,
                0usize, 0usize, 26217usize, 20540usize, 20539usize, 32499usize,
                17339usize, 17342usize, 17545usize, 17548usize, 17751usize, 17754usize,
                17957usize, 17960usize, 18163usize, 18166usize, 18369usize, 18372usize,
                18575usize, 18578usize, 18781usize, 18784usize, 18987usize, 18990usize,
                19193usize, 19196usize, 17045usize, 19676usize, 19711usize, 19708usize,
                0usize, 25139usize, 19987usize, 19883usize, 20293usize, 20500usize,
                20535usize, 20532usize, 20809usize, 20913usize, 20841usize, 20844usize,
                21017usize, 25965usize, 26002usize, 21327usize, 0usize, 20650usize,
                19923usize, 0usize, 0usize, 21374usize, 654usize, 21373usize, 20953usize,
                963usize, 20135usize, 20435usize, 22665usize, 0usize, 22901usize,
                22904usize, 23107usize, 23110usize, 23313usize, 23316usize, 23519usize,
                23522usize, 23725usize, 23728usize, 23931usize, 23934usize, 24137usize,
                24140usize, 24343usize, 24346usize, 24549usize, 24552usize, 24755usize,
                24758usize, 24961usize, 24964usize, 25138usize, 0usize, 25552usize,
                25589usize, 25685usize, 25682usize, 21328usize, 37031usize, 0usize,
                0usize, 26197usize, 26200usize, 31834usize, 27101usize, 26609usize,
                26612usize, 26894usize, 31319usize, 27127usize, 27124usize, 32248usize,
                0usize, 0usize, 32285usize, 27639usize, 27642usize, 27845usize,
                27848usize, 28051usize, 28054usize, 28257usize, 28260usize, 28463usize,
                28466usize, 28669usize, 28672usize, 28875usize, 28878usize, 29081usize,
                29084usize, 29287usize, 29290usize, 29493usize, 29496usize, 30650usize,
                26481usize, 30011usize, 30008usize, 30651usize, 29985usize, 30434usize,
                30399usize, 31364usize, 26518usize, 31365usize, 27308usize, 27353usize,
                26931usize, 27146usize, 27145usize, 31318usize, 31420usize, 31659usize,
                31656usize, 0usize, 31833usize, 32071usize, 32068usize, 31938usize,
                31975usize, 32483usize, 32480usize, 0usize, 37032usize, 32789usize,
                32792usize, 33101usize, 33098usize, 33280usize, 33487usize, 33513usize,
                33510usize, 33719usize, 33716usize, 33925usize, 33922usize, 34131usize,
                34128usize, 34337usize, 34334usize, 34543usize, 34540usize, 34749usize,
                34746usize, 34955usize, 34952usize, 35161usize, 35158usize, 35367usize,
                35364usize, 35573usize, 35570usize, 35856usize, 36114usize, 35879usize,
                35882usize, 36214usize, 36113usize, 32970usize, 32500usize, 26216usize,
                33636usize, 33591usize, 36890usize, 37015usize, 37012usize, 33007usize,
                0usize, 36940usize, 33317usize, 33532usize, 33531usize, 36939usize,
                37508usize, 37971usize, 37972usize, 38145usize, 38148usize, 39082usize,
                39045usize, 38736usize, 38773usize, 37922usize, 39316usize, 0usize,
                39519usize, 39518usize, 36215usize, 38540usize, 39470usize, 39582usize,
                39841usize, 39788usize, 39891usize, 39842usize, 47926usize, 40200usize,
                2835usize, 0usize, 0usize, 2320usize, 0usize, 40810usize, 40859usize,
                40860usize, 0usize, 46587usize, 44867usize, 41441usize, 41444usize,
                41647usize, 41650usize, 41853usize, 41856usize, 42059usize, 42062usize,
                42265usize, 42268usize, 42471usize, 42474usize, 42677usize, 42680usize,
                42883usize, 42886usize, 43089usize, 43092usize, 43295usize, 43298usize,
                43501usize, 43504usize, 0usize, 43797usize, 0usize, 0usize, 0usize,
                0usize, 44311usize, 0usize, 0usize, 45292usize, 44866usize, 50192usize,
                4174usize, 45291usize, 45242usize, 45295usize, 0usize, 0usize,
                45604usize, 45551usize, 0usize, 45865usize, 50501usize, 0usize,
                46220usize, 46277usize, 46221usize, 46746usize, 46697usize, 46694usize,
                46840usize, 46691usize, 47057usize, 47101usize, 47058usize, 0usize,
                47521usize, 47518usize, 0usize, 46747usize, 47827usize, 47830usize,
                48033usize, 48036usize, 48239usize, 48242usize, 48445usize, 48448usize,
                48651usize, 48654usize, 48857usize, 48860usize, 49063usize, 49066usize,
                49269usize, 49272usize, 49475usize, 49478usize, 49681usize, 49684usize,
                49887usize, 49890usize, 50093usize, 50096usize, 50405usize, 50402usize,
                0usize, 0usize, 50711usize, 50714usize, 50771usize, 0usize, 51123usize,
                51126usize, 51328usize, 51327usize, 51387usize, 51388usize, 51847usize,
                51844usize, 52053usize, 52050usize, 52259usize, 52256usize, 52465usize,
                52462usize, 52671usize, 52668usize, 52877usize, 52874usize, 53083usize,
                53080usize, 53289usize, 53286usize, 53495usize, 53492usize, 53701usize,
                53698usize, 53907usize, 53904usize, 0usize, 54109usize, 0usize, 0usize,
                54418usize, 54417usize, 0usize, 0usize, 0usize, 55137usize, 55143usize,
                55140usize, 0usize, 0usize, 0usize, 0usize, 55711usize, 55712usize,
                0usize, 0usize, 0usize, 56421usize, 56420usize, 56368usize, 0usize,
                56577usize, 0usize, 0usize, 0usize, 56986usize, 0usize, 57663usize,
                57556usize, 57662usize, 57503usize, 57555usize, 57710usize, 0usize,
                0usize, 57763usize, 0usize, 0usize, 57764usize, 58430usize, 0usize,
                0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize,
                60690usize, 60687usize, 60682usize, 60668usize, 60686usize, 60684usize,
                0usize, 55754usize, 0usize, 0usize, 60669usize, 0usize, 0usize, 0usize,
                0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize, 0usize,
                0usize, 0usize, 0usize, 60693usize, 60691usize, 0usize, 60695usize,
            ];
            let mut rows = [0; 52896usize];
            let mut i = 0;
            while i < 52896usize {
                let target = direct.gotos[sources[i / 87usize]];
                let action = <Parser as ::rusty_lr::parser::Parser>::BATCH_ACTIONS[(target
                    as usize & 0x7fff) * 87usize + i % 87usize];
                rows[i] = (action as u64) << 16 | target as u64;
                i += 1;
            }
            rows
        };
        &NEXT
    };
    const DIRECT: Option<::rusty_lr::parser::table::DirectTables> = {
        static ACTIONS: [u32; 51504usize] = Parser::__ROWS
            .actions::<51504usize>(87usize);
        static GOTOS: [u16; 60976usize] = Parser::__ROWS.gotos::<60976usize>(103usize);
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
            let mut states = [StaticState::Ordinary; 592usize];
            states[572usize] = StaticState::Accept;
            const CHAINS: &[u16] = &[
                205, 206, 3, 349, 350, 2, 367, 368, 2, 378, 379, 2, 382, 383, 2, 394,
                395, 3, 434, 435, 5, 438, 439, 2, 444, 445, 2, 488, 489, 2, 546, 547, 2,
                557, 558, 2,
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
        (5, 2, 0)
    }
    #[doc(hidden)]
    fn __rustylr_version() -> (usize, usize, usize) {
        (2, 2, 0)
    }
    #[doc(hidden)]
    fn __rusty_lr_version() -> (usize, usize, usize) {
        (5, 2, 0)
    }
}

// ==============================Generated Codes End===============================
        