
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
///Alias of [`ScriptDfsContext`].
#[allow(non_camel_case_types, dead_code)]
pub type ScriptContext = ScriptDfsContext;
#[allow(non_camel_case_types, dead_code)]
pub type ScriptDfsContext = ::rusty_lr::parser::nondeterministic::DfsContext<
    Parser,
    Data,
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
pub type Tables = ::rusty_lr::parser::table::SparseFlatTables<
    TerminalClasses,
    NonTerminals,
    u8,
    u16,
>;
#[allow(non_camel_case_types, dead_code)]
pub type ParseError = ::rusty_lr::parser::nondeterministic::ParseError<
    DslToken,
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
#[repr(u8)]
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 87usize, "Terminal class index {} is out of bounds (max {})", value,
            87usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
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
#[repr(u8)]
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
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 103usize, "Non-terminal index {} is out of bounds (max {})", value,
            103usize
        );
        unsafe { ::std::mem::transmute(value as u8) }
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
    __RustyLRData0,
    __RustyLRData1,
    __RustyLRData2,
    __RustyLRData3,
    __RustyLRData4,
    __RustyLRData5,
    __RustyLRData6,
    __RustyLRData7,
> {
    __terminals(__RustyLRData0),
    __variant1(__RustyLRData1),
    __variant2(__RustyLRData2),
    __variant3(__RustyLRData3),
    __variant4(__RustyLRData4),
    __variant5(__RustyLRData5),
    __variant6(__RustyLRData6),
    __variant7(__RustyLRData7),
    Empty,
}
pub type Data = __RustyLRData<
    DslToken,
    u64,
    Vec<u64>,
    Option<DslToken>,
    Option<u64>,
    Vec<DslToken>,
    Option<Vec<DslToken>>,
    Option<Vec<u64>>,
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
            Self::Empty => f.write_str("Empty"),
        }
    }
}
#[doc(hidden)]
#[allow(non_camel_case_types, dead_code)]
pub struct ScriptExtracter;
impl ::rusty_lr::parser::semantic_value::StartExtractor<Data> for ScriptExtracter {
    type StartType = u64;
    const BRANCH_INDEX: u32 = 0u32;
    fn extract(value: Data) -> Option<Self::StartType> {
        #[allow(unreachable_patterns, unused_variables)]
        match value {
            Data::__variant1(val) => Some(val),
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
    ///Script -> TopItem+
    #[inline]
    fn reduce_Script_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            items.into_iter().fold(0u64, |acc, v| acc.wrapping_mul(31).wrapping_add(v))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> SelectStmt semi
    #[inline]
    fn reduce_TopItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut q = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { q.wrapping_add(11) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> InsertStmt semi
    #[inline]
    fn reduce_TopItem_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ins = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { ins.wrapping_add(13) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> UpdateStmt semi
    #[inline]
    fn reduce_TopItem_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut upd = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { upd.wrapping_add(17) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> DeleteStmt semi
    #[inline]
    fn reduce_TopItem_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut del = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { del.wrapping_add(19) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> CreateTableStmt semi
    #[inline]
    fn reduce_TopItem_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut ddl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { ddl.wrapping_add(23) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> CreateIndexStmt semi
    #[inline]
    fn reduce_TopItem_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut idx = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { idx.wrapping_add(29) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> FnDecl
    #[inline]
    fn reduce_TopItem_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut f = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { f.wrapping_add(31) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> StructDecl
    #[inline]
    fn reduce_TopItem_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut s = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { s.wrapping_add(37) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem -> EnumDecl
    #[inline]
    fn reduce_TopItem_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(41) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///SelectStmt -> kw_select kw_distinct? $sep(ProjItem, comma, +) FromClause? WhereClause? GroupClause? HavingClause? OrderClause? LimitClause?
    #[inline]
    fn reduce_SelectStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        let mut limit_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut order_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut having_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut group_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut where_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut from_c = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut projs = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut dist = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let p = projs.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (dist.is_some() as u64)
                .wrapping_add(p)
                .wrapping_add(from_c.unwrap_or(0))
                .wrapping_add(where_c.unwrap_or(0))
                .wrapping_add(group_c.unwrap_or(0))
                .wrapping_add(having_c.unwrap_or(0))
                .wrapping_add(order_c.unwrap_or(0))
                .wrapping_add(limit_c.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ProjItem -> star
    #[inline]
    fn reduce_ProjItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ProjItem -> Expr (kw_as, ident)?
    #[inline]
    fn reduce_ProjItem_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let a = match alias {
                Some(DslToken::Ident(id)) => id as u64,
                _ => 0,
            };
            e.wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FromClause -> kw_from TableRef JoinClause*
    #[inline]
    fn reduce_FromClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut joins = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { joins.into_iter().fold(tbl, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TableRef -> ident (kw_as, ident)?
    #[inline]
    fn reduce_TableRef_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let a = match alias {
                Some(DslToken::Ident(aid)) => aid as u64,
                _ => 0,
            };
            (id as u64).wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TableRef -> lparen SelectStmt rparen kw_as ident
    #[inline]
    fn reduce_TableRef_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut alias = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut sub = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(aid) = alias else { unreachable!() };
            sub.wrapping_add(aid as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause -> JoinKind TableRef kw_on Expr
    #[inline]
    fn reduce_JoinClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut kind = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { kind.wrapping_add(tbl).wrapping_add(cond) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_join
    #[inline]
    fn reduce_JoinKind_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_inner kw_join
    #[inline]
    fn reduce_JoinKind_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_left kw_join
    #[inline]
    fn reduce_JoinKind_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 3 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_left kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { 4 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_right kw_join
    #[inline]
    fn reduce_JoinKind_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 5 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinKind -> kw_right kw_outer kw_join
    #[inline]
    fn reduce_JoinKind_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        __data_stack.truncate(__data_stack.len() - 3);
        let __res = { 6 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhereClause -> kw_where Expr
    #[inline]
    fn reduce_WhereClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(101) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///GroupClause -> kw_group kw_by $sep(Expr, comma, +)
    #[inline]
    fn reduce_GroupClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { cols.into_iter().fold(202u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///HavingClause -> kw_having Expr
    #[inline]
    fn reduce_HavingClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(303) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderClause -> kw_order kw_by $sep(OrderItem, comma, +)
    #[inline]
    fn reduce_OrderClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { items.into_iter().fold(404u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderItem -> Expr OrderDir?
    #[inline]
    fn reduce_OrderItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut dir = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(dir.unwrap_or(0)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir -> kw_asc
    #[inline]
    fn reduce_OrderDir_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir -> kw_desc
    #[inline]
    fn reduce_OrderDir_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LimitClause -> kw_limit int_lit (kw_offset, int_lit)?
    #[inline]
    fn reduce_LimitClause_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut off = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let mut lim = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Int(l) = lim else { unreachable!() };
            let o = match off {
                Some(DslToken::Int(v)) => v,
                _ => 0,
            };
            l.wrapping_add(o)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///InsertStmt -> kw_insert kw_into ident (lparen, $sep(ident, comma, +), rparen)? kw_values $sep(ValueRow, comma, +)
    #[inline]
    fn reduce_InsertStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant6(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        let mut rows = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant6(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            let c = cols.map_or(0u64, |v| v.len() as u64);
            let r = rows.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(c).wrapping_add(r)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ValueRow -> lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_ValueRow_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
        let mut vals = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { vals.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///UpdateStmt -> kw_update ident kw_set $sep(AssignItem, comma, +) WhereClause?
    #[inline]
    fn reduce_UpdateStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut w = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut assigns = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            let a = assigns.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
            (id as u64).wrapping_add(a).wrapping_add(w.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///AssignItem -> ident eq Expr
    #[inline]
    fn reduce_AssignItem_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut col = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = col else { unreachable!() };
            (id as u64).wrapping_add(val)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///DeleteStmt -> kw_delete kw_from ident WhereClause?
    #[inline]
    fn reduce_DeleteStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__terminals(_)))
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
        let mut w = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = tbl else { unreachable!() };
            (id as u64).wrapping_add(w.unwrap_or(0))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///CreateTableStmt -> kw_create kw_table ident lparen $sep(ColDef, comma, +) rparen
    #[inline]
    fn reduce_CreateTableStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 6);
        }
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let c = cols.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(c)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColDef -> ident TypeExpr ColConstraint*
    #[inline]
    fn reduce_ColDef_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut cons = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let c = cons.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(ty).wrapping_add(c)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_primary kw_key
    #[inline]
    fn reduce_ColConstraint_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_not kw_null
    #[inline]
    fn reduce_ColConstraint_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.truncate(__data_stack.len() - 2);
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_unique
    #[inline]
    fn reduce_ColConstraint_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 3 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint -> kw_default Expr
    #[inline]
    fn reduce_ColConstraint_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { e.wrapping_add(4) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///CreateIndexStmt -> kw_create kw_unique? kw_index ident kw_on ident lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce_CreateIndexStmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant5(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 6usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 7usize), Some(&
                Data::__variant3(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 8usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 9);
        }
        __data_stack.pop();
        let mut cols = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut tbl = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut u = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(nid) = name else { unreachable!() };
            let DslToken::Ident(tid) = tbl else { unreachable!() };
            (u.is_some() as u64)
                .wrapping_add(nid as u64)
                .wrapping_add(tid as u64)
                .wrapping_add(cols.len() as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FnDecl -> kw_fn ident lparen $sep(FnParam, comma, *) rparen (arrow, TypeExpr)? Block
    #[inline]
    fn reduce_FnDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 5usize), Some(&
                Data::__terminals(_)))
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut ret = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut params = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let p = params.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(p).wrapping_add(ret.unwrap_or(0)).wrapping_add(body)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FnParam -> kw_mut? ident colon TypeExpr
    #[inline]
    fn reduce_FnParam_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant3(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut m = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (m.is_some() as u64).wrapping_add(id as u64).wrapping_add(ty)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///StructDecl -> kw_struct ident lbrace $sep(StructField, comma, *) rbrace
    #[inline]
    fn reduce_StructDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut fields = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let f = fields.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(f)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///StructField -> ident colon TypeExpr
    #[inline]
    fn reduce_StructField_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (id as u64).wrapping_add(ty)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///EnumDecl -> kw_enum ident lbrace $sep(EnumVariant, comma, +) rbrace
    #[inline]
    fn reduce_EnumDecl_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut vars = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let v = vars.into_iter().fold(0u64, |a, b| a.wrapping_add(b));
            (id as u64).wrapping_add(v)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///EnumVariant -> ident (lparen, $sep(TypeExpr, comma, +), rparen)?
    #[inline]
    fn reduce_EnumVariant_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant7(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut payload = match __data_stack.pop().unwrap() {
            Data::__variant7(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            let p = payload
                .map_or(0u64, |vs| vs.into_iter().fold(0u64, |a, b| a.wrapping_add(b)));
            (id as u64).wrapping_add(p)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> ident
    #[inline]
    fn reduce_TypeExpr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> lbracket TypeExpr semi int_lit rbracket
    #[inline]
    fn reduce_TypeExpr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut len = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut inner = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Int(n) = len else { unreachable!() };
            inner.wrapping_add(n)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TypeExpr -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce_TypeExpr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
        let mut elems = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { elems.into_iter().fold(0u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Block -> lbrace Stmt* rbrace
    #[inline]
    fn reduce_Block_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
        let mut stmts = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            stmts.into_iter().fold(1u64, |a, b| a.wrapping_mul(13).wrapping_add(b))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_let kw_mut? ident (colon, TypeExpr)? eq Expr semi
    #[inline]
    fn reduce_Stmt_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::__terminals(_)))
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
        __data_stack.pop();
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut ty = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let mut m = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            (m.is_some() as u64)
                .wrapping_add(id as u64)
                .wrapping_add(ty.unwrap_or(0))
                .wrapping_add(val)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_if Expr Block (kw_else, Block)?
    #[inline]
    fn reduce_Stmt_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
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
        let mut else_b = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut then_b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(then_b).wrapping_add(else_b.unwrap_or(0)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_while Expr Block
    #[inline]
    fn reduce_Stmt_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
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
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut cond = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { cond.wrapping_add(body).wrapping_add(19) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_for ident kw_in Expr Block
    #[inline]
    fn reduce_Stmt_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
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
                Data::__terminals(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let mut iter = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut var = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let DslToken::Ident(id) = var else { unreachable!() };
            (id as u64).wrapping_add(iter).wrapping_add(body)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_match Expr lbrace $sep(MatchArm, comma, +) rbrace
    #[inline]
    fn reduce_Stmt_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 3usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 4usize), Some(&
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 5);
        }
        __data_stack.pop();
        let mut arms = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut scrut = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            let a = arms.into_iter().fold(0u64, |x, y| x.wrapping_add(y));
            scrut.wrapping_add(a)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> kw_return Expr? semi
    #[inline]
    fn reduce_Stmt_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant4(_)))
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
        let mut val = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { val.unwrap_or(0).wrapping_add(47) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt -> Expr semi
    #[inline]
    fn reduce_Stmt_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant1(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(7) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///MatchArm -> Pattern fat_arrow Expr
    #[inline]
    fn reduce_MatchArm_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut body = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut pat = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { pat.wrapping_add(body) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> ident
    #[inline]
    fn reduce_Pattern_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> int_lit
    #[inline]
    fn reduce_Pattern_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Int(v) = n else { unreachable!() };
            v
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Pattern -> Pattern pipe Pattern
    #[inline]
    fn reduce_Pattern_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut p2 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut p1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { p1.wrapping_add(p2) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_or Expr
    #[inline]
    fn reduce_Expr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(1) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_and Expr
    #[inline]
    fn reduce_Expr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(2) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr eqeq Expr
    #[inline]
    fn reduce_Expr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(3) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr neq Expr
    #[inline]
    fn reduce_Expr_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(4) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr lt Expr
    #[inline]
    fn reduce_Expr_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(5) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr le Expr
    #[inline]
    fn reduce_Expr_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(6) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr gt Expr
    #[inline]
    fn reduce_Expr_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(7) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr ge Expr
    #[inline]
    fn reduce_Expr_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b).wrapping_add(8) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr plus Expr
    #[inline]
    fn reduce_Expr_8(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_add(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr minus Expr
    #[inline]
    fn reduce_Expr_9(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_sub(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr star Expr
    #[inline]
    fn reduce_Expr_10(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { a.wrapping_mul(b) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr slash Expr
    #[inline]
    fn reduce_Expr_11(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { if b == 0 { a } else { a / b } };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr percent Expr
    #[inline]
    fn reduce_Expr_12(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        let mut b = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut a = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { if b == 0 { a } else { a % b } };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> kw_not Expr
    #[inline]
    fn reduce_Expr_13(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)]
        {
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 0usize), Some(&
                Data::__variant1(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 1usize), Some(&
                Data::__terminals(_) | & Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { !e };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_is kw_not? kw_null
    #[inline]
    fn reduce_Expr_14(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant3(_)))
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
        let mut n = match __data_stack.pop().unwrap() {
            Data::__variant3(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { e.wrapping_add(n.is_some() as u64) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> Expr kw_in lparen $sep(Expr, comma, +) rparen
    #[inline]
    fn reduce_Expr_15(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::Empty))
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
        __data_stack.pop();
        let mut items = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.truncate(__data_stack.len() - 2);
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { items.into_iter().fold(e, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> kw_case WhenBranch+ (kw_else, Expr)? kw_end
    #[inline]
    fn reduce_Expr_16(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant4(_)))
            );
            debug_assert!(
                matches!(__data_stack.get(__data_stack.len() - 1 - 2usize), Some(&
                Data::__variant2(_)))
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
        let mut els = match __data_stack.pop().unwrap() {
            Data::__variant4(val) => val,
            _ => unreachable!(),
        };
        let mut whens = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = {
            whens.into_iter().fold(els.unwrap_or(0), |a, b| a.wrapping_add(b))
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr -> PostfixExpr
    #[inline]
    fn reduce_Expr_17(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut p = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = p;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhenBranch -> kw_when Expr kw_then Expr
    #[inline]
    fn reduce_WhenBranch_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 4);
        }
        let mut v = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut c = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { c.wrapping_add(v) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr dot ident
    #[inline]
    fn reduce_PostfixExpr_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut field = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = field else { unreachable!() };
            base.wrapping_mul(7).wrapping_add(id as u64)
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lbracket Expr rbracket
    #[inline]
    fn reduce_PostfixExpr_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut idx = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { base.wrapping_add(idx).wrapping_add(3) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///PostfixExpr -> PostfixExpr lparen $sep(Expr, comma, *) rparen
    #[inline]
    fn reduce_PostfixExpr_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut base = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = { args.into_iter().fold(base, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> ident
    #[inline]
    fn reduce_Atom_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut name = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Ident(id) = name else { unreachable!() };
            id as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> int_lit
    #[inline]
    fn reduce_Atom_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut n = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Int(v) = n else { unreachable!() };
            v
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> str_lit
    #[inline]
    fn reduce_Atom_2(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut s = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            let DslToken::Str(v) = s else { unreachable!() };
            v as u64
        };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_true
    #[inline]
    fn reduce_Atom_3(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 1 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_false
    #[inline]
    fn reduce_Atom_4(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 0 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> kw_null
    #[inline]
    fn reduce_Atom_5(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = { 2 };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> lparen Expr rparen
    #[inline]
    fn reduce_Atom_6(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut e = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = e;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Atom -> lbracket $sep(Expr, comma, *) rbracket
    #[inline]
    fn reduce_Atom_7(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
        let mut elems = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = { elems.into_iter().fold(5u64, |a, b| a.wrapping_add(b)) };
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem+ -> TopItem
    #[inline]
    fn reduce__TopItemPlusInner39_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///TopItem+ -> TopItem+ TopItem
    #[inline]
    fn reduce__TopItemPlusInner39_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///TopItem+ -> TopItem+
    #[inline]
    fn reduce__TopItemPlus40_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_distinct? ->
    #[inline]
    fn reduce__kw_distinctQuestion41_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ProjItem, comma, +) -> ProjItem
    #[inline]
    fn reduce__ProjItemSepPlusInner42_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +) comma ProjItem
    #[inline]
    fn reduce__ProjItemSepPlusInner42_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +)
    #[inline]
    fn reduce__ProjItemSepPlus43_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FromClause? -> FromClause
    #[inline]
    fn reduce__FromClauseQuestion44_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///FromClause? ->
    #[inline]
    fn reduce__FromClauseQuestion44_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhereClause? -> WhereClause
    #[inline]
    fn reduce__WhereClauseQuestion45_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhereClause? ->
    #[inline]
    fn reduce__WhereClauseQuestion45_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///GroupClause? -> GroupClause
    #[inline]
    fn reduce__GroupClauseQuestion46_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///GroupClause? ->
    #[inline]
    fn reduce__GroupClauseQuestion46_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///HavingClause? -> HavingClause
    #[inline]
    fn reduce__HavingClauseQuestion47_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///HavingClause? ->
    #[inline]
    fn reduce__HavingClauseQuestion47_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderClause? -> OrderClause
    #[inline]
    fn reduce__OrderClauseQuestion48_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderClause? ->
    #[inline]
    fn reduce__OrderClauseQuestion48_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LimitClause? -> LimitClause
    #[inline]
    fn reduce__LimitClauseQuestion49_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///LimitClause? ->
    #[inline]
    fn reduce__LimitClauseQuestion49_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_as, ident) -> kw_as ident
    #[inline]
    fn reduce__Group50_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_as, ident)? -> (kw_as, ident)
    #[inline]
    fn reduce___Group50Question51_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_as, ident)? ->
    #[inline]
    fn reduce___Group50Question51_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause+ -> JoinClause
    #[inline]
    fn reduce__JoinClausePlusInner52_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause+ -> JoinClause+ JoinClause
    #[inline]
    fn reduce__JoinClausePlusInner52_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///JoinClause* -> JoinClause+
    #[inline]
    fn reduce__JoinClauseStar53_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///JoinClause* ->
    #[inline]
    fn reduce__JoinClauseStar53_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> Expr
    #[inline]
    fn reduce__ExprSepPlusInner54_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
    #[inline]
    fn reduce__ExprSepPlusInner54_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(Expr, comma, +) -> $sep(Expr, comma, +)
    #[inline]
    fn reduce__ExprSepPlus55_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(OrderItem, comma, +) -> OrderItem
    #[inline]
    fn reduce__OrderItemSepPlusInner56_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +) comma OrderItem
    #[inline]
    fn reduce__OrderItemSepPlusInner56_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +)
    #[inline]
    fn reduce__OrderItemSepPlus57_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir? -> OrderDir
    #[inline]
    fn reduce__OrderDirQuestion58_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir? ->
    #[inline]
    fn reduce__OrderDirQuestion58_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_offset, int_lit) -> kw_offset int_lit
    #[inline]
    fn reduce__Group59_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::Empty))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__terminals(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_offset, int_lit)? -> (kw_offset, int_lit)
    #[inline]
    fn reduce___Group59Question60_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_offset, int_lit)? ->
    #[inline]
    fn reduce___Group59Question60_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ident, comma, +) -> $sep(ident, comma, +)
    #[inline]
    fn reduce__identSepPlus62_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
    ///(lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce__Group63_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen)? -> (lparen, $sep(ident, comma, +), rparen)
    #[inline]
    fn reduce___Group63Question64_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group63Question64_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant6(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ValueRow, comma, +) -> ValueRow
    #[inline]
    fn reduce__ValueRowSepPlusInner65_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +) comma ValueRow
    #[inline]
    fn reduce__ValueRowSepPlusInner65_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +)
    #[inline]
    fn reduce__ValueRowSepPlus66_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(AssignItem, comma, +) -> AssignItem
    #[inline]
    fn reduce__AssignItemSepPlusInner67_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +) comma AssignItem
    #[inline]
    fn reduce__AssignItemSepPlusInner67_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +)
    #[inline]
    fn reduce__AssignItemSepPlus68_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ColDef, comma, +) -> ColDef
    #[inline]
    fn reduce__ColDefSepPlusInner69_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(ColDef, comma, +) -> $sep(ColDef, comma, +) comma ColDef
    #[inline]
    fn reduce__ColDefSepPlusInner69_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(ColDef, comma, +) -> $sep(ColDef, comma, +)
    #[inline]
    fn reduce__ColDefSepPlus70_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint+ -> ColConstraint
    #[inline]
    fn reduce__ColConstraintPlusInner71_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint+ -> ColConstraint+ ColConstraint
    #[inline]
    fn reduce__ColConstraintPlusInner71_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///ColConstraint* -> ColConstraint+
    #[inline]
    fn reduce__ColConstraintStar72_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///ColConstraint* ->
    #[inline]
    fn reduce__ColConstraintStar72_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_unique? ->
    #[inline]
    fn reduce__kw_uniqueQuestion73_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(FnParam, comma, +) -> FnParam
    #[inline]
    fn reduce__FnParamSepPlusInner74_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(FnParam, comma, +) -> $sep(FnParam, comma, +) comma FnParam
    #[inline]
    fn reduce__FnParamSepPlusInner74_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
    #[inline]
    fn reduce__FnParamSepStar75_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(FnParam, comma, *) ->
    #[inline]
    fn reduce__FnParamSepStar75_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, TypeExpr) -> arrow TypeExpr
    #[inline]
    fn reduce__Group76_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, TypeExpr)? -> (arrow, TypeExpr)
    #[inline]
    fn reduce___Group76Question77_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(arrow, TypeExpr)? ->
    #[inline]
    fn reduce___Group76Question77_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_mut? ->
    #[inline]
    fn reduce__kw_mutQuestion78_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(StructField, comma, +) -> StructField
    #[inline]
    fn reduce__StructFieldSepPlusInner79_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(StructField, comma, +) -> $sep(StructField, comma, +) comma StructField
    #[inline]
    fn reduce__StructFieldSepPlusInner79_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(StructField, comma, *) -> $sep(StructField, comma, +)
    #[inline]
    fn reduce__StructFieldSepStar80_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(StructField, comma, *) ->
    #[inline]
    fn reduce__StructFieldSepStar80_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(EnumVariant, comma, +) -> EnumVariant
    #[inline]
    fn reduce__EnumVariantSepPlusInner81_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +) comma EnumVariant
    #[inline]
    fn reduce__EnumVariantSepPlusInner81_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +)
    #[inline]
    fn reduce__EnumVariantSepPlus82_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(TypeExpr, comma, +) -> TypeExpr
    #[inline]
    fn reduce__TypeExprSepPlusInner83_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
    #[inline]
    fn reduce__TypeExprSepPlusInner83_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +)
    #[inline]
    fn reduce__TypeExprSepPlus84_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce__Group85_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
                Data::__variant2(_)))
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
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? -> (lparen, $sep(TypeExpr, comma, +), rparen)
    #[inline]
    fn reduce___Group85Question86_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group85Question86_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant7(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt+ -> Stmt
    #[inline]
    fn reduce__StmtPlusInner87_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt+ -> Stmt+ Stmt
    #[inline]
    fn reduce__StmtPlusInner87_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///Stmt* -> Stmt+
    #[inline]
    fn reduce__StmtStar88_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Stmt* ->
    #[inline]
    fn reduce__StmtStar88_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, TypeExpr) -> colon TypeExpr
    #[inline]
    fn reduce__Group89_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, TypeExpr)? -> (colon, TypeExpr)
    #[inline]
    fn reduce___Group89Question90_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(colon, TypeExpr)? ->
    #[inline]
    fn reduce___Group89Question90_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block) -> kw_else Block
    #[inline]
    fn reduce__Group91_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block)? -> (kw_else, Block)
    #[inline]
    fn reduce___Group91Question92_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group91Question92_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(MatchArm, comma, +) -> MatchArm
    #[inline]
    fn reduce__MatchArmSepPlusInner93_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let __res = vec![__token0];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +) comma MatchArm
    #[inline]
    fn reduce__MatchArmSepPlusInner93_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
                Data::__variant2(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(__token1),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///$sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +)
    #[inline]
    fn reduce__MatchArmSepPlus94_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion95_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///Expr? ->
    #[inline]
    fn reduce__ExprQuestion95_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///kw_not? ->
    #[inline]
    fn reduce__kw_notQuestion96_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant3(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhenBranch+ -> WhenBranch
    #[inline]
    fn reduce__WhenBranchPlusInner97_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = vec![A];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///WhenBranch+ -> WhenBranch+ WhenBranch
    #[inline]
    fn reduce__WhenBranchPlusInner97_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 2);
        }
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __rustylr_slot = __data_stack.last_mut().unwrap();
        match __rustylr_slot {
            Self::__variant2(__rustylr_items) => __rustylr_items.push(A),
            _ => unreachable!(),
        }
        if !__push_data {
            *__rustylr_slot = Self::Empty;
        }
        Ok(())
    }
    ///WhenBranch+ -> WhenBranch+
    #[inline]
    fn reduce__WhenBranchPlus98_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Expr) -> kw_else Expr
    #[inline]
    fn reduce__Group99_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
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
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let __res = __token1;
        if __push_data {
            __data_stack.push(Self::__variant1(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Expr)? -> (kw_else, Expr)
    #[inline]
    fn reduce___Group99Question100_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut A = match __data_stack.pop().unwrap() {
            Data::__variant1(val) => val,
            _ => unreachable!(),
        };
        let __res = Some(A);
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(kw_else, Expr)? ->
    #[inline]
    fn reduce___Group99Question100_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = None;
        if __push_data {
            __data_stack.push(Self::__variant4(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) -> $sep(Expr, comma, +)
    #[inline]
    fn reduce__ExprSepStar101_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = __token0;
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///$sep(Expr, comma, *) ->
    #[inline]
    fn reduce__ExprSepStar101_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        lookahead: &::rusty_lr::TerminalSymbol<DslToken>,
        data: &mut (),
        __rustylr_location0: &mut ::rusty_lr::DefaultLocation,
    ) -> Result<(), ::rusty_lr::DefaultReduceActionError> {
        #[cfg(debug_assertions)] {}
        let __res = vec![];
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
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
    type Term = DslToken;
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
        lookahead: &::rusty_lr::TerminalSymbol<Self::Term>,
        user_data: &mut Self::UserData,
        location0: &mut Self::Location,
    ) -> Result<(), Self::ReduceActionError> {
        match rule_index {
            0usize => {
                Self::reduce_Script_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            1usize => {
                Self::reduce_TopItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            2usize => {
                Self::reduce_TopItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            3usize => {
                Self::reduce_TopItem_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            4usize => {
                Self::reduce_TopItem_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            5usize => {
                Self::reduce_TopItem_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            6usize => {
                Self::reduce_TopItem_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            7usize => {
                Self::reduce_TopItem_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            8usize => {
                Self::reduce_TopItem_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            9usize => {
                Self::reduce_TopItem_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            10usize => {
                Self::reduce_SelectStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            11usize => {
                Self::reduce_ProjItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            12usize => {
                Self::reduce_ProjItem_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            13usize => {
                Self::reduce_FromClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            14usize => {
                Self::reduce_TableRef_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            15usize => {
                Self::reduce_TableRef_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            16usize => {
                Self::reduce_JoinClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            17usize => {
                Self::reduce_JoinKind_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            18usize => {
                Self::reduce_JoinKind_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            19usize => {
                Self::reduce_JoinKind_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            20usize => {
                Self::reduce_JoinKind_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            21usize => {
                Self::reduce_JoinKind_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            22usize => {
                Self::reduce_JoinKind_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            23usize => {
                Self::reduce_WhereClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            24usize => {
                Self::reduce_GroupClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            25usize => {
                Self::reduce_HavingClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            26usize => {
                Self::reduce_OrderClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            27usize => {
                Self::reduce_OrderItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            28usize => {
                Self::reduce_OrderDir_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            29usize => {
                Self::reduce_OrderDir_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            30usize => {
                Self::reduce_LimitClause_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            31usize => {
                Self::reduce_InsertStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            32usize => {
                Self::reduce_ValueRow_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            33usize => {
                Self::reduce_UpdateStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            34usize => {
                Self::reduce_AssignItem_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            35usize => {
                Self::reduce_DeleteStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            36usize => {
                Self::reduce_CreateTableStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            37usize => {
                Self::reduce_ColDef_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            38usize => {
                Self::reduce_ColConstraint_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            39usize => {
                Self::reduce_ColConstraint_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            40usize => {
                Self::reduce_ColConstraint_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            41usize => {
                Self::reduce_ColConstraint_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            42usize => {
                Self::reduce_CreateIndexStmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            43usize => {
                Self::reduce_FnDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            44usize => {
                Self::reduce_FnParam_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            45usize => {
                Self::reduce_StructDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            46usize => {
                Self::reduce_StructField_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            47usize => {
                Self::reduce_EnumDecl_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            48usize => {
                Self::reduce_EnumVariant_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            49usize => {
                Self::reduce_TypeExpr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            50usize => {
                Self::reduce_TypeExpr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            51usize => {
                Self::reduce_TypeExpr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            52usize => {
                Self::reduce_Block_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            53usize => {
                Self::reduce_Stmt_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            54usize => {
                Self::reduce_Stmt_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            55usize => {
                Self::reduce_Stmt_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            56usize => {
                Self::reduce_Stmt_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            57usize => {
                Self::reduce_Stmt_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            58usize => {
                Self::reduce_Stmt_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            59usize => {
                Self::reduce_Stmt_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            60usize => {
                Self::reduce_MatchArm_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            61usize => {
                Self::reduce_Pattern_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            62usize => {
                Self::reduce_Pattern_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            63usize => {
                Self::reduce_Pattern_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            64usize => {
                Self::reduce_Expr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            65usize => {
                Self::reduce_Expr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            66usize => {
                Self::reduce_Expr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            67usize => {
                Self::reduce_Expr_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            68usize => {
                Self::reduce_Expr_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            69usize => {
                Self::reduce_Expr_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            70usize => {
                Self::reduce_Expr_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            71usize => {
                Self::reduce_Expr_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            72usize => {
                Self::reduce_Expr_8(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            73usize => {
                Self::reduce_Expr_9(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            74usize => {
                Self::reduce_Expr_10(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            75usize => {
                Self::reduce_Expr_11(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            76usize => {
                Self::reduce_Expr_12(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            77usize => {
                Self::reduce_Expr_13(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            78usize => {
                Self::reduce_Expr_14(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            79usize => {
                Self::reduce_Expr_15(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            80usize => {
                Self::reduce_Expr_16(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            81usize => {
                Self::reduce_Expr_17(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            82usize => {
                Self::reduce_WhenBranch_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            83usize => {
                Self::reduce_PostfixExpr_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            84usize => {
                Self::reduce_PostfixExpr_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            85usize => {
                Self::reduce_PostfixExpr_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            87usize => {
                Self::reduce_Atom_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            88usize => {
                Self::reduce_Atom_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            89usize => {
                Self::reduce_Atom_2(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            90usize => {
                Self::reduce_Atom_3(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            91usize => {
                Self::reduce_Atom_4(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            92usize => {
                Self::reduce_Atom_5(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            93usize => {
                Self::reduce_Atom_6(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            94usize => {
                Self::reduce_Atom_7(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            95usize => {
                Self::reduce__TopItemPlusInner39_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            96usize => {
                Self::reduce__TopItemPlusInner39_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            97usize => {
                Self::reduce__TopItemPlus40_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            99usize => {
                Self::reduce__kw_distinctQuestion41_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            100usize => {
                Self::reduce__ProjItemSepPlusInner42_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            101usize => {
                Self::reduce__ProjItemSepPlusInner42_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            102usize => {
                Self::reduce__ProjItemSepPlus43_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            103usize => {
                Self::reduce__FromClauseQuestion44_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            104usize => {
                Self::reduce__FromClauseQuestion44_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            105usize => {
                Self::reduce__WhereClauseQuestion45_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            106usize => {
                Self::reduce__WhereClauseQuestion45_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            107usize => {
                Self::reduce__GroupClauseQuestion46_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            108usize => {
                Self::reduce__GroupClauseQuestion46_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            109usize => {
                Self::reduce__HavingClauseQuestion47_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            110usize => {
                Self::reduce__HavingClauseQuestion47_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            111usize => {
                Self::reduce__OrderClauseQuestion48_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            112usize => {
                Self::reduce__OrderClauseQuestion48_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            113usize => {
                Self::reduce__LimitClauseQuestion49_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            114usize => {
                Self::reduce__LimitClauseQuestion49_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            115usize => {
                Self::reduce__Group50_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            116usize => {
                Self::reduce___Group50Question51_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            117usize => {
                Self::reduce___Group50Question51_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            118usize => {
                Self::reduce__JoinClausePlusInner52_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            119usize => {
                Self::reduce__JoinClausePlusInner52_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            120usize => {
                Self::reduce__JoinClauseStar53_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            121usize => {
                Self::reduce__JoinClauseStar53_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            122usize => {
                Self::reduce__ExprSepPlusInner54_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            123usize => {
                Self::reduce__ExprSepPlusInner54_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            124usize => {
                Self::reduce__ExprSepPlus55_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            125usize => {
                Self::reduce__OrderItemSepPlusInner56_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            126usize => {
                Self::reduce__OrderItemSepPlusInner56_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            127usize => {
                Self::reduce__OrderItemSepPlus57_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            128usize => {
                Self::reduce__OrderDirQuestion58_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            129usize => {
                Self::reduce__OrderDirQuestion58_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            130usize => {
                Self::reduce__Group59_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            131usize => {
                Self::reduce___Group59Question60_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            132usize => {
                Self::reduce___Group59Question60_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            135usize => {
                Self::reduce__identSepPlus62_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            136usize => {
                Self::reduce__Group63_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            137usize => {
                Self::reduce___Group63Question64_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            138usize => {
                Self::reduce___Group63Question64_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            139usize => {
                Self::reduce__ValueRowSepPlusInner65_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            140usize => {
                Self::reduce__ValueRowSepPlusInner65_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            141usize => {
                Self::reduce__ValueRowSepPlus66_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            142usize => {
                Self::reduce__AssignItemSepPlusInner67_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            143usize => {
                Self::reduce__AssignItemSepPlusInner67_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            144usize => {
                Self::reduce__AssignItemSepPlus68_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            145usize => {
                Self::reduce__ColDefSepPlusInner69_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            146usize => {
                Self::reduce__ColDefSepPlusInner69_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            147usize => {
                Self::reduce__ColDefSepPlus70_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            148usize => {
                Self::reduce__ColConstraintPlusInner71_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            149usize => {
                Self::reduce__ColConstraintPlusInner71_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            150usize => {
                Self::reduce__ColConstraintStar72_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            151usize => {
                Self::reduce__ColConstraintStar72_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            153usize => {
                Self::reduce__kw_uniqueQuestion73_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            154usize => {
                Self::reduce__FnParamSepPlusInner74_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            155usize => {
                Self::reduce__FnParamSepPlusInner74_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            156usize => {
                Self::reduce__FnParamSepStar75_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            157usize => {
                Self::reduce__FnParamSepStar75_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            158usize => {
                Self::reduce__Group76_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            159usize => {
                Self::reduce___Group76Question77_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            160usize => {
                Self::reduce___Group76Question77_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            162usize => {
                Self::reduce__kw_mutQuestion78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            163usize => {
                Self::reduce__StructFieldSepPlusInner79_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            164usize => {
                Self::reduce__StructFieldSepPlusInner79_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            165usize => {
                Self::reduce__StructFieldSepStar80_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            166usize => {
                Self::reduce__StructFieldSepStar80_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            167usize => {
                Self::reduce__EnumVariantSepPlusInner81_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            168usize => {
                Self::reduce__EnumVariantSepPlusInner81_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            169usize => {
                Self::reduce__EnumVariantSepPlus82_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__TypeExprSepPlusInner83_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            171usize => {
                Self::reduce__TypeExprSepPlusInner83_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            172usize => {
                Self::reduce__TypeExprSepPlus84_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            173usize => {
                Self::reduce__Group85_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            174usize => {
                Self::reduce___Group85Question86_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            175usize => {
                Self::reduce___Group85Question86_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            176usize => {
                Self::reduce__StmtPlusInner87_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            177usize => {
                Self::reduce__StmtPlusInner87_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            178usize => {
                Self::reduce__StmtStar88_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            179usize => {
                Self::reduce__StmtStar88_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            180usize => {
                Self::reduce__Group89_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            181usize => {
                Self::reduce___Group89Question90_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            182usize => {
                Self::reduce___Group89Question90_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            183usize => {
                Self::reduce__Group91_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            184usize => {
                Self::reduce___Group91Question92_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            185usize => {
                Self::reduce___Group91Question92_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            186usize => {
                Self::reduce__MatchArmSepPlusInner93_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            187usize => {
                Self::reduce__MatchArmSepPlusInner93_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            188usize => {
                Self::reduce__MatchArmSepPlus94_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            189usize => {
                Self::reduce__ExprQuestion95_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            190usize => {
                Self::reduce__ExprQuestion95_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            192usize => {
                Self::reduce__kw_notQuestion96_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            193usize => {
                Self::reduce__WhenBranchPlusInner97_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            194usize => {
                Self::reduce__WhenBranchPlusInner97_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            195usize => {
                Self::reduce__WhenBranchPlus98_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            196usize => {
                Self::reduce__Group99_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            197usize => {
                Self::reduce___Group99Question100_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            198usize => {
                Self::reduce___Group99Question100_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            199usize => {
                Self::reduce__ExprSepStar101_0(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            200usize => {
                Self::reduce__ExprSepStar101_1(
                    data_stack,
                    location_stack,
                    push_data,
                    lookahead,
                    user_data,
                    location0,
                )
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
    fn fold_init(data_stack: &mut Vec<Self>, rule_index: usize) {
        match rule_index {
            95usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            98usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            100usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            118usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            122usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            125usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            133usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant5(__res));
            }
            139usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            142usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            145usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            148usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            152usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            154usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            161usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            163usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            167usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            170usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            176usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            186usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            191usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            193usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            _ => unreachable!("Invalid fold_init rule: {}", rule_index),
        }
    }
    #[inline]
    fn fold_append(data_stack: &mut Vec<Self>, rule_index: usize, pop_extra: usize) {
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant5(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
                    Self::__variant2(__vec) => __vec.push(__elem),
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
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 13258605818557101308u64,
            262019u64, 0u64, 0u64, 13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 18158522213136200956u64,
            262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            13258605818557101308u64, 262019u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 18158522213136200956u64, 262027u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            18158522213136200956u64, 262027u64, 13258605818557101308u64, 262019u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303502348u64, 3u64, 576460752303502348u64, 3u64, 0u64, 0u64, 0u64,
            0u64, 576460752303503100u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503100u64, 3u64,
            576460752303502348u64, 3u64, 0u64, 0u64, 0u64, 0u64, 576460752303502348u64,
            3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503096u64, 2u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 576460752303503096u64, 2u64, 0u64, 0u64,
            324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64, 0u64, 0u64,
            0u64, 324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64, 0u64,
            0u64, 0u64, 324259173170675712u64, 0u64, 0u64, 0u64, 324259173170675712u64,
            0u64, 576460752303502584u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 576460752303502584u64, 2u64, 576460752303502344u64,
            2u64, 576460752303502344u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303502336u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 576460752303501312u64, 2u64,
            576460752303501312u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303497216u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            576460752303489024u64, 3u64, 0u64, 0u64, 576460752303489024u64, 3u64,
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
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            2097152u64, 0u64, 2097152u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 3u64, 0u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 3u64, 0u64, 2u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 8u64, 3u64,
            0u64, 0u64, 0u64, 0u64, 8u64, 3u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64, 2u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 4035225277666689024u64, 67u64, 0u64, 0u64, 0u64, 0u64,
            576460752303423488u64, 1u64, 0u64, 0u64, 0u64, 0u64, 576460752303423488u64,
            1u64, 0u64, 0u64, 4035225277666689024u64, 67u64, 0u64, 0u64,
            4035225277666689024u64, 67u64, 0u64, 0u64, 576460763846148096u64, 1u64, 0u64,
            0u64, 576460763846148096u64, 1u64, 0u64, 0u64, 576460763846148096u64, 1u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64, 0u64,
            0u64, 0u64, 0u64, 0u64, 0u64, 576460763846148096u64, 1u64, 0u64, 0u64,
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
        static RULES: [u16; 838usize] = [
            0u16, 0u16, 0u16, 0u16, 0u16, 93u16, 0u16, 0u16, 194u16, 0u16, 195u16, 0u16,
            0u16, 198u16, 0u16, 81u16, 91u16, 92u16, 88u16, 89u16, 90u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 79u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 75u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 76u16, 0u16,
            77u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 86u16, 0u16, 94u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 80u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 85u16, 0u16, 84u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 95u16, 78u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 12u16, 101u16, 0u16, 0u16, 116u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 117u16, 13u16, 0u16, 0u16, 102u16, 0u16,
            0u16, 0u16, 15u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 16u16, 0u16, 18u16, 0u16, 19u16,
            0u16, 20u16, 0u16, 21u16, 0u16, 22u16, 0u16, 23u16, 119u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 120u16, 14u16, 104u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 106u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            25u16, 108u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            110u16, 0u16, 0u16, 0u16, 126u16, 0u16, 29u16, 30u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 129u16, 28u16, 0u16, 0u16, 127u16, 27u16, 112u16, 0u16,
            0u16, 0u16, 0u16, 131u16, 132u16, 31u16, 114u16, 11u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 137u16,
            138u16, 0u16, 0u16, 0u16, 0u16, 33u16, 140u16, 0u16, 0u16, 141u16, 32u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            143u16, 0u16, 0u16, 144u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16, 0u16,
            0u16, 0u16, 34u16, 0u16, 0u16, 36u16, 0u16, 0u16, 0u16, 0u16, 50u16, 0u16,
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
    fn get_tables() -> &'static Tables {
        static TABLES: std::sync::OnceLock<Tables> = std::sync::OnceLock::new();
        TABLES
            .get_or_init(|| {
                static RULE_NAMES: &[u32] = &[
                    0, 1, 1, 1, 1, 1, 1, 1, 1, 1, 2, 3, 3, 4, 5, 5, 6, 7, 7, 7, 7, 7, 7,
                    8, 9, 10, 11, 12, 13, 13, 14, 15, 16, 17, 18, 19, 20, 21, 22, 22, 22,
                    22, 23, 24, 25, 26, 27, 28, 29, 30, 30, 30, 31, 32, 32, 32, 32, 32,
                    32, 32, 33, 34, 34, 34, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35, 35,
                    35, 35, 35, 35, 35, 35, 35, 36, 37, 37, 37, 37, 38, 38, 38, 38, 38,
                    38, 38, 38, 39, 39, 40, 41, 41, 42, 42, 43, 44, 44, 45, 45, 46, 46,
                    47, 47, 48, 48, 49, 49, 50, 51, 51, 52, 52, 53, 53, 54, 54, 55, 56,
                    56, 57, 58, 58, 59, 60, 60, 61, 61, 62, 63, 64, 64, 65, 65, 66, 67,
                    67, 68, 69, 69, 70, 71, 71, 72, 72, 73, 73, 74, 74, 75, 75, 76, 77,
                    77, 78, 78, 79, 79, 80, 80, 81, 81, 82, 83, 83, 84, 85, 86, 86, 87,
                    87, 88, 88, 89, 90, 90, 91, 92, 92, 93, 93, 94, 95, 95, 96, 96, 97,
                    97, 98, 99, 100, 100, 101, 101, 102,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 2, 2, 2, 2, 2, 2, 1, 1, 1, 9, 1, 2, 3, 2, 5, 4, 1, 2, 2, 3, 2, 3,
                    2, 3, 2, 3, 2, 1, 1, 3, 6, 3, 5, 3, 4, 6, 3, 2, 2, 1, 2, 9, 7, 4, 5,
                    3, 5, 2, 1, 5, 3, 3, 7, 4, 3, 5, 5, 3, 2, 3, 1, 1, 3, 3, 3, 3, 3, 3,
                    3, 3, 3, 3, 3, 3, 3, 3, 2, 4, 5, 4, 1, 4, 3, 4, 4, 1, 1, 1, 1, 1, 1,
                    1, 3, 3, 1, 2, 1, 1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0,
                    2, 1, 0, 1, 2, 1, 0, 1, 3, 1, 1, 3, 1, 1, 0, 2, 1, 0, 1, 3, 1, 3, 1,
                    0, 1, 3, 1, 1, 3, 1, 1, 3, 1, 1, 2, 1, 0, 1, 0, 1, 3, 1, 0, 2, 1, 0,
                    1, 0, 1, 3, 1, 0, 1, 3, 1, 1, 3, 1, 3, 1, 0, 1, 2, 1, 0, 2, 1, 0, 2,
                    1, 0, 1, 3, 1, 1, 0, 1, 0, 1, 2, 1, 2, 1, 0, 1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516502, 65536, 18120723, 18710550, 20447256, 20545561, 22413355,
                    25952300, 26312749, 2147581953, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 6651983,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 229415, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 229415,
                    393257, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 491562, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 786466, 917539, 852004,
                    983077, 2457659, 1081415, 2490440, 2621513, 2687050, 2752587,
                    2818124, 1146957, 2555982, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 852004, 983077, 1081415, 2490440, 2621513, 2687050, 2752587,
                    2818124, 1146957, 2555982, 1212495, 1835088, 1900625, 884794, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 786466, 852004, 983077,
                    1081415, 2490440, 2621513, 2687050, 2752587, 2818124, 1146957,
                    2555982, 1212495, 1835088, 1900625, 2148499487, 1048608, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1146957, 2555982, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    1310778, 2424894, 3702851, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 1376290, 3866659,
                    852004, 983077, 3932231, 4128840, 4194377, 4259914, 4325451, 4390988,
                    3997773, 4063310, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    852004, 983077, 3932231, 4128840, 4194377, 4259914, 4325451, 4390988,
                    3997773, 4063310, 1212495, 1835088, 1900625, 1474594, 1638435,
                    852004, 983077, 1704007, 2031688, 2097225, 2162762, 2228299, 2293836,
                    1769549, 1966158, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    852004, 983077, 1704007, 2031688, 2097225, 2162762, 2228299, 2293836,
                    1769549, 1966158, 1212495, 1835088, 1900625, 1572928, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 1474594, 1638435, 852004, 983077, 1704007, 2031688, 2097225,
                    2162762, 2228299, 2293836, 1769549, 1966158, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1474594, 852004, 983077,
                    1704007, 2031688, 2097225, 2162762, 2228299, 2293836, 1769549,
                    1966158, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1769549,
                    1966158, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1769549, 1966158, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1769549, 1966158, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1769549, 1966158, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1769549, 1966158, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1769549, 1966158, 1212495, 1835088, 1900625, 2392123,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 1146957, 2555982,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1146957, 2555982, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1146957, 2555982, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1146957, 2555982, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1146957, 2555982, 1212495,
                    1835088, 1900625, 2916386, 3211299, 852004, 983077, 3670079, 3080263,
                    3276872, 3407945, 3473482, 3539019, 3604556, 3145805, 3342414,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
                    3080263, 3276872, 3407945, 3473482, 3539019, 3604556, 3145805,
                    3342414, 1212495, 1835088, 1900625, 1572928, 3047483, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 3145805, 3342414, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 2916386,
                    852004, 983077, 3080263, 3276872, 3407945, 3473482, 3539019, 3604556,
                    3145805, 3342414, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    3145805, 3342414, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 3145805, 3342414,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 3145805, 3342414,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 3145805, 3342414,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 3145805, 3342414,
                    1212495, 1835088, 1900625, 2151219255, 3801152, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 1376290, 3866659, 852004, 983077, 3932231, 4128840, 4194377,
                    4259914, 4325451, 4390988, 3997773, 4063310, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1376290, 852004, 983077,
                    3932231, 4128840, 4194377, 4259914, 4325451, 4390988, 3997773,
                    4063310, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 3997773,
                    4063310, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 3997773, 4063310, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 3997773, 4063310, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 3997773, 4063310, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 3997773, 4063310, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 3997773, 4063310, 1212495,
                    1835088, 1900625, 4489279, 4587554, 5177379, 852004, 983077, 4653127,
                    4849736, 4915273, 4980810, 5046347, 5111884, 4718669, 4784206,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
                    4653127, 4849736, 4915273, 4980810, 5046347, 5111884, 4718669,
                    4784206, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 4718669,
                    4784206, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 4718669, 4784206, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 4718669, 4784206, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 4718669, 4784206, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 4718669, 4784206, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 4718669, 4784206, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 4587554, 852004, 983077,
                    4653127, 4849736, 4915273, 4980810, 5046347, 5111884, 4718669,
                    4784206, 1212495, 1835088, 1900625, 5275682, 5865507, 852004, 983077,
                    5931048, 5341255, 5537864, 5603401, 5668938, 5734475, 5800012,
                    5406797, 5472334, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    852004, 983077, 5341255, 5537864, 5603401, 5668938, 5734475, 5800012,
                    5406797, 5472334, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    5406797, 5472334, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5406797, 5472334, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5406797, 5472334, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5406797, 5472334, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5406797, 5472334, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5406797, 5472334, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5275682, 852004, 983077,
                    5341255, 5537864, 5603401, 5668938, 5734475, 5800012, 5406797,
                    5472334, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 5996578,
                    6586403, 852004, 983077, 6062151, 6258760, 6324297, 6389834, 6455371,
                    6520908, 6127693, 6193230, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 852004, 983077, 6062151, 6258760, 6324297, 6389834, 6455371,
                    6520908, 6127693, 6193230, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 6127693, 6193230, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6127693, 6193230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6127693, 6193230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6127693, 6193230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6127693, 6193230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6127693, 6193230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 5996578, 852004, 983077,
                    6062151, 6258760, 6324297, 6389834, 6455371, 6520908, 6127693,
                    6193230, 1212495, 1835088, 1900625, 6750226, 6815778, 7405603,
                    852004, 983077, 6881351, 7077960, 7143497, 7209034, 7274571, 7340108,
                    6946893, 7012430, 1212495, 1835088, 1900625, 2154266679, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 852004, 983077, 6881351, 7077960, 7143497, 7209034,
                    7274571, 7340108, 6946893, 7012430, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 6946893, 7012430, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6946893, 7012430, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6946893, 7012430, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6946893, 7012430, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6946893, 7012430, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6946893, 7012430, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 6815778, 852004, 983077, 6881351, 7077960, 7143497,
                    7209034, 7274571, 7340108, 6946893, 7012430, 1212495, 1835088,
                    1900625, 7569472, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 6651983, 7667714, 2155184183,
                    7766074, 6750226, 7798784, 2155315201, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    6651983, 6750226, 7897122, 8486947, 852004, 983077, 7962695, 8159304,
                    8224841, 8290378, 8355915, 8421452, 8028237, 8093774, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 852004, 983077, 7962695,
                    8159304, 8224841, 8290378, 8355915, 8421452, 8028237, 8093774,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 8028237, 8093774,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 8028237, 8093774, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 8028237, 8093774, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 8028237, 8093774, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 8028237, 8093774, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 8028237, 8093774, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 7897122, 852004, 983077,
                    7962695, 8159304, 8224841, 8290378, 8355915, 8421452, 8028237,
                    8093774, 1212495, 1835088, 1900625, 8585280, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    6651983, 8650754, 2155184183, 7766074, 8781828, 8814597, 8880134,
                    9011207, 8847364, 8912900, 8945672, 8978436, 9043972, 9076744,
                    9109508, 2155184183, 7766074, 9240585, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    9306146, 9895971, 852004, 983077, 9371719, 9568328, 9633865, 9699402,
                    9764939, 9830476, 9437261, 9502798, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 852004, 983077, 9371719, 9568328,
                    9633865, 9699402, 9764939, 9830476, 9437261, 9502798, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 9437261, 9502798, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9437261, 9502798, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9437261, 9502798, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9437261, 9502798, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9437261, 9502798, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9437261, 9502798, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 9306146, 852004, 983077, 9371719, 9568328, 9633865,
                    9699402, 9764939, 9830476, 9437261, 9502798, 1212495, 1835088,
                    1900625, 8781828, 8814597, 8880134, 9011207, 10125315, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 10190882, 10780707, 852004, 983077, 10256455,
                    10453064, 10518601, 10584138, 10649675, 10715212, 10321997, 10387534,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
                    10256455, 10453064, 10518601, 10584138, 10649675, 10715212, 10321997,
                    10387534, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 10321997,
                    10387534, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 10321997, 10387534, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 10321997, 10387534, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 10321997, 10387534, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 10321997, 10387534, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 10321997, 10387534, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 10190882, 852004, 983077,
                    10256455, 10453064, 10518601, 10584138, 10649675, 10715212, 10321997,
                    10387534, 1212495, 1835088, 1900625, 10911754, 10944523, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 11010082, 11599907, 852004, 983077, 11075655,
                    11272264, 11337801, 11403338, 11468875, 11534412, 11141197, 11206734,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
                    11075655, 11272264, 11337801, 11403338, 11468875, 11534412, 11141197,
                    11206734, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 11141197,
                    11206734, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 11141197, 11206734, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11141197, 11206734, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11141197, 11206734, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11141197, 11206734, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11141197, 11206734, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11010082, 852004, 983077,
                    11075655, 11272264, 11337801, 11403338, 11468875, 11534412, 11141197,
                    11206734, 1212495, 1835088, 1900625, 11698240, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 11010082, 11599907, 852004, 983077, 11075655, 11272264,
                    11337801, 11403338, 11468875, 11534412, 11141197, 11206734, 1212495,
                    1835088, 1900625, 11862028, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 11927586,
                    12517411, 852004, 983077, 11993159, 12189768, 12255305, 12320842,
                    12386379, 12451916, 12058701, 12124238, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 852004, 983077, 11993159, 12189768,
                    12255305, 12320842, 12386379, 12451916, 12058701, 12124238, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12058701, 12124238, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 12058701, 12124238, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 12058701, 12124238, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12058701, 12124238, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12058701, 12124238, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12058701, 12124238, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 11927586, 852004, 983077,
                    11993159, 12189768, 12255305, 12320842, 12386379, 12451916, 12058701,
                    12124238, 1212495, 1835088, 1900625, 12648461, 12681227, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 12779534, 12812303, 12845090, 13434915, 852004,
                    983077, 12910663, 13107272, 13172809, 13238346, 13303883, 13369420,
                    12976205, 13041742, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 852004, 983077, 12910663, 13107272, 13172809, 13238346,
                    13303883, 13369420, 12976205, 13041742, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 12976205, 13041742, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 12976205, 13041742, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 12976205, 13041742, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12976205, 13041742, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12976205, 13041742, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12976205, 13041742, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 12845090, 852004, 983077,
                    12910663, 13107272, 13172809, 13238346, 13303883, 13369420, 12976205,
                    13041742, 1212495, 1835088, 1900625, 13598784, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 13762576, 2161279032, 13828113, 2161344568, 8781828, 8814597,
                    8880134, 9011207, 2155184183, 7766074, 14123017, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 14188578, 14778403, 852004, 983077, 14254151, 14450760,
                    14516297, 14581834, 14647371, 14712908, 14319693, 14385230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 852004, 983077, 14254151,
                    14450760, 14516297, 14581834, 14647371, 14712908, 14319693, 14385230,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 14319693,
                    14385230, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 14319693, 14385230, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14319693, 14385230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14319693, 14385230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14319693, 14385230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14319693, 14385230, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14188578, 852004, 983077,
                    14254151, 14450760, 14516297, 14581834, 14647371, 14712908, 14319693,
                    14385230, 1212495, 1835088, 1900625, 8781828, 8814597, 8880134,
                    9011207, 14909443, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 14975010,
                    15564835, 852004, 983077, 15040583, 15237192, 15302729, 15368266,
                    15433803, 15499340, 15106125, 15171662, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 852004, 983077, 15040583, 15237192,
                    15302729, 15368266, 15433803, 15499340, 15106125, 15171662, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15106125, 15171662, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 15106125, 15171662, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 15106125, 15171662, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15106125, 15171662, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15106125, 15171662, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15106125, 15171662, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 14975010, 852004, 983077,
                    15040583, 15237192, 15302729, 15368266, 15433803, 15499340, 15106125,
                    15171662, 1212495, 1835088, 1900625, 15663114, 15695883, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 15761442, 16351267, 852004, 983077, 15827015,
                    16023624, 16089161, 16154698, 16220235, 16285772, 15892557, 15958094,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 852004, 983077,
                    15827015, 16023624, 16089161, 16154698, 16220235, 16285772, 15892557,
                    15958094, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 15892557,
                    15958094, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 15892557, 15958094, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15892557, 15958094, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15892557, 15958094, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15892557, 15958094, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15892557, 15958094, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 15761442, 852004, 983077,
                    15827015, 16023624, 16089161, 16154698, 16220235, 16285772, 15892557,
                    15958094, 1212495, 1835088, 1900625, 16449600, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 15761442, 16351267, 852004, 983077, 15827015, 16023624,
                    16089161, 16154698, 16220235, 16285772, 15892557, 15958094, 1212495,
                    1835088, 1900625, 16547852, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 16613410,
                    17203235, 852004, 983077, 16678983, 16875592, 16941129, 17006666,
                    17072203, 17137740, 16744525, 16810062, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 852004, 983077, 16678983, 16875592,
                    16941129, 17006666, 17072203, 17137740, 16744525, 16810062, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 16744525, 16810062, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 16744525, 16810062, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 16744525, 16810062, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 16744525, 16810062, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 16744525, 16810062, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 16744525, 16810062, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 16613410, 852004, 983077,
                    16678983, 16875592, 16941129, 17006666, 17072203, 17137740, 16744525,
                    16810062, 1212495, 1835088, 1900625, 17301517, 17334283, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 12779534, 12812303, 17399842, 17989667, 852004,
                    983077, 17465415, 17662024, 17727561, 17793098, 17858635, 17924172,
                    17530957, 17596494, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 852004, 983077, 17465415, 17662024, 17727561, 17793098,
                    17858635, 17924172, 17530957, 17596494, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 17530957, 17596494, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 17530957, 17596494, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 17530957, 17596494, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 17530957, 17596494, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 17530957, 17596494, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 17530957, 17596494, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 17399842, 852004, 983077,
                    17465415, 17662024, 17727561, 17793098, 17858635, 17924172, 17530957,
                    17596494, 1212495, 1835088, 1900625, 18088000, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 18186298, 2165702711, 18251840, 2165702711, 18317371,
                    18415637, 18448442, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 18513979,
                    18612288, 18448442, 2166259767, 18808902, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    18874402, 19464227, 852004, 983077, 18939975, 19136584, 19202121,
                    19267658, 19333195, 19398732, 19005517, 19071054, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 852004, 983077, 18939975,
                    19136584, 19202121, 19267658, 19333195, 19398732, 19005517, 19071054,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 19005517,
                    19071054, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 19005517, 19071054, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 19005517, 19071054, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 19005517, 19071054, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 19005517, 19071054, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 19005517, 19071054, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 18874402, 852004, 983077,
                    18939975, 19136584, 19202121, 19267658, 19333195, 19398732, 19005517,
                    19071054, 1212495, 1835088, 1900625, 19595328, 2166259767, 19693571,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 19759138, 20348963, 852004, 983077,
                    19824711, 20021320, 20086857, 20152394, 20217931, 20283468, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 852004,
                    983077, 19824711, 20021320, 20086857, 20152394, 20217931, 20283468,
                    19890253, 19955790, 1212495, 1835088, 1900625, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 19890253, 19955790, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 1212495, 1835088, 1900625, 131103, 163872, 196646,
                    524341, 557110, 2148073527, 2148106296, 2148139065, 688186, 720958,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 19890253,
                    19955790, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 19759138,
                    852004, 983077, 19824711, 20021320, 20086857, 20152394, 20217931,
                    20283468, 19890253, 19955790, 1212495, 1835088, 1900625, 19693571,
                    20578330, 2169765916, 2168127543, 2168160311, 20709434, 20742206,
                    2168160311, 20709434, 20742206, 2168160311, 20709434, 20742206,
                    20840512, 2168160311, 20709434, 20742206, 20938811, 21069852,
                    21102621, 21168159, 21233697, 21135390, 21200928, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 21299234, 21889059, 852004, 983077, 21364807, 21561416,
                    21626953, 21692490, 21758027, 21823564, 21430349, 21495886, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 852004, 983077, 21364807,
                    21561416, 21626953, 21692490, 21758027, 21823564, 21430349, 21495886,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 21430349,
                    21495886, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 21430349, 21495886, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 21430349, 21495886, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 21430349, 21495886, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 21430349, 21495886, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 21430349, 21495886, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 21299234, 852004, 983077,
                    21364807, 21561416, 21626953, 21692490, 21758027, 21823564, 21430349,
                    21495886, 1212495, 1835088, 1900625, 21069852, 21102621, 21168159,
                    21233697, 22151232, 2168127543, 22249531, 2165702711, 22380603,
                    2170093615, 22544448, 2170093615, 2168160311, 20709434, 20742206,
                    22741051, 22773828, 2168160311, 20709434, 20742206, 22904892, 131103,
                    163872, 196646, 22937646, 23265328, 23986225, 24051762, 24182835,
                    24313908, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 2170454063, 2170486839, 23035970, 2168160311, 20709434,
                    20742206, 23167046, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 19759138,
                    20348963, 852004, 983077, 23232577, 19824711, 20021320, 20086857,
                    20152394, 20217931, 20283468, 19890253, 19955790, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23330850, 23920675, 852004,
                    983077, 22904892, 23396423, 23593032, 23658569, 23724106, 23789643,
                    23855180, 23461965, 23527502, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 852004, 983077, 23396423, 23593032, 23658569,
                    23724106, 23789643, 23855180, 23461965, 23527502, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23461965, 23527502, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 23461965, 23527502, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 23461965, 23527502, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23461965, 23527502, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23461965, 23527502, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23461965, 23527502, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23330850, 852004, 983077,
                    23396423, 23593032, 23658569, 23724106, 23789643, 23855180, 23461965,
                    23527502, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 23330850,
                    23920675, 852004, 983077, 22904892, 23396423, 23593032, 23658569,
                    23724106, 23789643, 23855180, 23461965, 23527502, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 23330850, 23920675, 852004,
                    983077, 22904892, 23396423, 23593032, 23658569, 23724106, 23789643,
                    23855180, 23461965, 23527502, 1212495, 1835088, 1900625, 131103,
                    163872, 196646, 524341, 557110, 2148073527, 2148106296, 2148139065,
                    688186, 720958, 19759138, 20348963, 852004, 983077, 19824711,
                    20021320, 20086857, 20152394, 20217931, 20283468, 19890253, 19955790,
                    1212495, 1835088, 1900625, 24281153, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 23330850,
                    23920675, 852004, 983077, 24379452, 23396423, 23593032, 23658569,
                    23724106, 23789643, 23855180, 23461965, 23527502, 1212495, 1835088,
                    1900625, 2171895863, 2171928632, 24543301, 25264210, 131103, 163872,
                    196646, 524341, 557110, 2148073527, 2148106296, 2148139065, 688186,
                    720958, 24608802, 25198627, 852004, 983077, 24674375, 24870984,
                    24936521, 25002058, 25067595, 25133132, 24739917, 24805454, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 852004, 983077, 24674375,
                    24870984, 24936521, 25002058, 25067595, 25133132, 24739917, 24805454,
                    1212495, 1835088, 1900625, 131103, 163872, 196646, 524341, 557110,
                    2148073527, 2148106296, 2148139065, 688186, 720958, 24739917,
                    24805454, 1212495, 1835088, 1900625, 131103, 163872, 196646, 524341,
                    557110, 2148073527, 2148106296, 2148139065, 688186, 720958, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 24739917, 24805454, 1212495, 1835088,
                    1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 24739917, 24805454, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 24739917, 24805454, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 24739917, 24805454, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 24739917, 24805454, 1212495,
                    1835088, 1900625, 131103, 163872, 196646, 524341, 557110, 2148073527,
                    2148106296, 2148139065, 688186, 720958, 24608802, 852004, 983077,
                    24674375, 24870984, 24936521, 25002058, 25067595, 25133132, 24739917,
                    24805454, 1212495, 1835088, 1900625, 2171895863, 2171928632,
                    25362496, 2171895863, 2171928632, 25460797, 19759138, 20348963,
                    852004, 983077, 25559105, 19824711, 20021320, 20086857, 20152394,
                    20217931, 20283468, 19890253, 19955790, 1212495, 1835088, 1900625,
                    131103, 163872, 196646, 22937646, 23265328, 23986225, 24051762,
                    24182835, 24313908, 524341, 557110, 2148073527, 2148106296,
                    2148139065, 688186, 720958, 25690173, 25788457, 22904892, 2173501495,
                    26050626, 2168160311, 20709434, 20742206, 26181696, 2173501495,
                    26279997, 2173861943, 26411066, 2168160311, 20709434, 20742206,
                    26476603, 26640448, 2173861943, 26738749, 2174287957, 26902593,
                    26968129, 27033665, 27099201, 27164737, 27230273, 65536, 18120723,
                    18710550, 20447256, 20545561, 22413355, 25952300, 26312749,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 9, 10, 21, 31, 31, 32, 42, 42, 43, 43, 44, 54, 54, 55, 55, 55,
                    55, 55, 55, 55, 65, 75, 91, 101, 114, 115, 125, 135, 149, 150, 151,
                    151, 161, 166, 176, 179, 189, 189, 192, 202, 217, 227, 240, 255, 265,
                    278, 279, 289, 304, 314, 328, 338, 343, 353, 356, 366, 366, 376, 376,
                    386, 389, 399, 404, 414, 419, 429, 434, 444, 449, 459, 464, 465, 465,
                    475, 475, 485, 490, 500, 503, 513, 518, 528, 533, 543, 548, 558, 563,
                    579, 589, 602, 603, 604, 604, 614, 619, 629, 632, 642, 656, 666, 671,
                    681, 684, 694, 699, 709, 714, 724, 729, 739, 744, 744, 745, 745, 746,
                    756, 771, 781, 795, 805, 810, 820, 823, 833, 836, 846, 851, 861, 866,
                    876, 881, 891, 896, 906, 911, 912, 912, 912, 927, 937, 950, 960, 965,
                    975, 978, 988, 991, 1001, 1006, 1016, 1021, 1031, 1036, 1046, 1051,
                    1061, 1066, 1076, 1090, 1106, 1116, 1129, 1139, 1144, 1154, 1157,
                    1167, 1170, 1180, 1185, 1195, 1200, 1210, 1215, 1225, 1230, 1240,
                    1245, 1255, 1269, 1279, 1294, 1304, 1317, 1327, 1332, 1342, 1345,
                    1355, 1358, 1368, 1373, 1383, 1388, 1398, 1403, 1413, 1418, 1428,
                    1433, 1443, 1457, 1457, 1457, 1473, 1474, 1474, 1484, 1497, 1507,
                    1512, 1522, 1525, 1535, 1538, 1548, 1553, 1563, 1568, 1578, 1583,
                    1593, 1598, 1608, 1613, 1623, 1637, 1637, 1637, 1638, 1649, 1649,
                    1650, 1652, 1653, 1653, 1654, 1655, 1666, 1682, 1692, 1705, 1715,
                    1720, 1730, 1733, 1743, 1746, 1756, 1761, 1771, 1776, 1786, 1791,
                    1801, 1806, 1816, 1821, 1831, 1845, 1846, 1857, 1858, 1860, 1860,
                    1860, 1864, 1864, 1865, 1865, 1867, 1867, 1868, 1868, 1870, 1870,
                    1871, 1871, 1871, 1873, 1874, 1884, 1899, 1909, 1922, 1932, 1937,
                    1947, 1950, 1960, 1963, 1973, 1978, 1988, 1993, 2003, 2008, 2018,
                    2023, 2033, 2038, 2048, 2062, 2066, 2066, 2066, 2066, 2067, 2077,
                    2092, 2102, 2115, 2125, 2130, 2140, 2143, 2153, 2156, 2166, 2171,
                    2181, 2186, 2196, 2201, 2211, 2216, 2226, 2231, 2241, 2255, 2255,
                    2256, 2257, 2267, 2282, 2292, 2305, 2315, 2320, 2330, 2333, 2343,
                    2346, 2356, 2361, 2371, 2376, 2386, 2391, 2401, 2406, 2416, 2421,
                    2431, 2445, 2446, 2456, 2471, 2471, 2471, 2472, 2482, 2497, 2507,
                    2520, 2530, 2535, 2545, 2548, 2558, 2561, 2571, 2576, 2586, 2591,
                    2601, 2606, 2616, 2621, 2631, 2636, 2646, 2660, 2660, 2661, 2662,
                    2672, 2672, 2689, 2689, 2689, 2699, 2712, 2722, 2727, 2737, 2740,
                    2750, 2753, 2763, 2768, 2778, 2783, 2793, 2798, 2808, 2813, 2823,
                    2828, 2838, 2852, 2852, 2852, 2853, 2863, 2863, 2863, 2863, 2864,
                    2865, 2866, 2867, 2867, 2867, 2867, 2867, 2867, 2871, 2873, 2874,
                    2884, 2899, 2909, 2922, 2932, 2937, 2947, 2950, 2960, 2963, 2973,
                    2978, 2988, 2993, 3003, 3008, 3018, 3023, 3033, 3038, 3048, 3062,
                    3066, 3067, 3077, 3092, 3102, 3115, 3125, 3130, 3140, 3143, 3153,
                    3156, 3166, 3171, 3181, 3186, 3196, 3201, 3211, 3216, 3226, 3231,
                    3241, 3255, 3256, 3257, 3267, 3282, 3292, 3305, 3315, 3320, 3330,
                    3333, 3343, 3346, 3356, 3361, 3371, 3376, 3386, 3391, 3401, 3406,
                    3416, 3421, 3431, 3445, 3446, 3456, 3471, 3472, 3482, 3497, 3507,
                    3520, 3530, 3535, 3545, 3548, 3558, 3561, 3571, 3576, 3586, 3591,
                    3601, 3606, 3616, 3621, 3631, 3636, 3646, 3660, 3661, 3662, 3672,
                    3689, 3699, 3712, 3722, 3727, 3737, 3740, 3750, 3753, 3763, 3768,
                    3778, 3783, 3793, 3798, 3808, 3813, 3823, 3828, 3838, 3852, 3853,
                    3863, 3863, 3864, 3865, 3866, 3867, 3868, 3868, 3868, 3869, 3870,
                    3880, 3881, 3881, 3881, 3882, 3883, 3883, 3883, 3883, 3884, 3885,
                    3895, 3910, 3920, 3933, 3943, 3948, 3958, 3961, 3971, 3974, 3984,
                    3989, 3999, 4004, 4014, 4019, 4029, 4034, 4044, 4049, 4059, 4073,
                    4073, 4074, 4075, 4075, 4076, 4086, 4101, 4111, 4124, 4134, 4139,
                    4149, 4152, 4162, 4165, 4175, 4180, 4190, 4195, 4205, 4210, 4220,
                    4225, 4235, 4240, 4250, 4264, 4264, 4264, 4265, 4265, 4267, 4267,
                    4268, 4271, 4271, 4274, 4277, 4277, 4278, 4281, 4281, 4282, 4282,
                    4282, 4282, 4286, 4286, 4287, 4287, 4288, 4288, 4298, 4313, 4323,
                    4336, 4346, 4351, 4361, 4364, 4374, 4377, 4387, 4392, 4402, 4407,
                    4417, 4422, 4432, 4437, 4447, 4452, 4462, 4476, 4476, 4480, 4480,
                    4480, 4480, 4481, 4482, 4482, 4483, 4483, 4483, 4484, 4485, 4485,
                    4485, 4486, 4486, 4487, 4488, 4488, 4488, 4491, 4491, 4492, 4493,
                    4496, 4496, 4496, 4497, 4513, 4514, 4515, 4516, 4519, 4519, 4519,
                    4520, 4530, 4546, 4546, 4556, 4572, 4582, 4595, 4605, 4610, 4620,
                    4623, 4633, 4636, 4646, 4651, 4661, 4666, 4676, 4681, 4691, 4696,
                    4706, 4711, 4721, 4735, 4745, 4761, 4761, 4771, 4787, 4787, 4797,
                    4812, 4813, 4813, 4823, 4839, 4841, 4841, 4841, 4841, 4843, 4853,
                    4868, 4878, 4891, 4901, 4906, 4916, 4919, 4929, 4932, 4942, 4947,
                    4957, 4962, 4972, 4977, 4987, 4992, 5002, 5007, 5017, 5031, 5033,
                    5033, 5034, 5036, 5036, 5037, 5037, 5037, 5053, 5053, 5069, 5069,
                    5070, 5070, 5070, 5071, 5072, 5072, 5072, 5072, 5072, 5072, 5073,
                    5074, 5077, 5077, 5077, 5078, 5079, 5079, 5080, 5080, 5080, 5081,
                    5082, 5085, 5086, 5086, 5086, 5086, 5086, 5087, 5088, 5088, 5089,
                    5089, 5090, 5090, 5090, 5091, 5091, 5092, 5092, 5093, 5093, 5094,
                    5094, 5095, 5095, 5096, 5096, 5096, 5096, 5096, 5104, 5104, 5104,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2174255104, 2174320641, 2174353410, 2174418959, 2174484497,
                    2174550035, 2174615572, 2174681111, 2174746648, 2174779418,
                    2174812188, 2174844967, 2174910504, 2147581993, 2154168323,
                    2154201123, 2148761637, 2148761638, 2155020330, 2155118635,
                    2152005667, 2148761637, 2148761638, 2147745828, 2147778657,
                    2147844194, 2152726563, 2148761637, 2148761638, 2147811364,
                    2147909731, 2147942500, 2152038435, 2148761637, 2148761638,
                    2148237347, 2148761637, 2148761638, 2148827171, 2148761637,
                    2148761638, 2151252022, 2151940197, 2148302883, 2148761637,
                    2148761638, 2148925475, 2148761637, 2148761638, 2150465590,
                    2150498359, 2148433955, 2148761637, 2148761638, 2148499552,
                    2148597795, 2148761637, 2148761638, 2148663331, 2148761637,
                    2148761638, 2148728867, 2148761637, 2148761638, 2148925475,
                    2148761637, 2148761638, 2149023798, 2149843045, 2148892707,
                    2148761637, 2148761638, 2148991011, 2148761637, 2148761638,
                    2149089315, 2148761637, 2148761638, 2149154851, 2148761637,
                    2148761638, 2149220387, 2148761637, 2148761638, 2149285923,
                    2148761637, 2148761638, 2149351459, 2148761637, 2148761638,
                    2149416995, 2148761637, 2148761638, 2149482531, 2148761637,
                    2148761638, 2149548067, 2148761637, 2148761638, 2149613603,
                    2148761637, 2148761638, 2149679139, 2148761637, 2148761638,
                    2149744675, 2148761637, 2148761638, 2149810211, 2148761637,
                    2148761638, 2150367267, 2148761637, 2148761638, 2150006819,
                    2148761637, 2148761638, 2150072355, 2148761637, 2148761638,
                    2150137891, 2148761637, 2148761638, 2150203427, 2148761637,
                    2148761638, 2150268963, 2148761637, 2148761638, 2150334499,
                    2148761637, 2148761638, 2150432803, 2148761637, 2148761638,
                    2150596643, 2148761637, 2148761638, 2150662179, 2148761637,
                    2148761638, 2150727715, 2148761637, 2148761638, 2150793251,
                    2148761637, 2148761638, 2150858787, 2148761637, 2148761638,
                    2150924323, 2148761637, 2148761638, 2150989859, 2148761637,
                    2148761638, 2151055395, 2148761637, 2148761638, 2151120931,
                    2148761637, 2148761638, 2151317539, 2148761637, 2148761638,
                    2151383075, 2148761637, 2148761638, 2151448611, 2148761637,
                    2148761638, 2151514147, 2148761637, 2148761638, 2151579683,
                    2148761637, 2148761638, 2151645219, 2148761637, 2148761638,
                    2151710755, 2148761637, 2148761638, 2151776291, 2148761637,
                    2148761638, 2151841827, 2148761637, 2148761638, 2151907363,
                    2148761637, 2148761638, 2152103971, 2148761637, 2148761638,
                    2152169507, 2148761637, 2148761638, 2152235043, 2148761637,
                    2148761638, 2152300579, 2148761637, 2148761638, 2152366115,
                    2148761637, 2148761638, 2152431651, 2148761637, 2148761638,
                    2152497187, 2148761637, 2148761638, 2152562723, 2148761637,
                    2148761638, 2152628259, 2148761637, 2148761638, 2152693795,
                    2148761637, 2148761638, 2152792099, 2148761637, 2148761638,
                    2152857635, 2148761637, 2148761638, 2152923171, 2148761637,
                    2148761638, 2152988707, 2148761637, 2148761638, 2153054243,
                    2148761637, 2148761638, 2153119779, 2148761637, 2148761638,
                    2153185315, 2148761637, 2148761638, 2153250851, 2148761637,
                    2148761638, 2153316387, 2148761637, 2148761638, 2153381923,
                    2148761637, 2148761638, 2153447459, 2148761637, 2148761638,
                    2153512995, 2148761637, 2148761638, 2153578531, 2148761637,
                    2148761638, 2153644067, 2148761637, 2148761638, 2153709603,
                    2148761637, 2148761638, 2153775139, 2148761637, 2148761638,
                    2153840675, 2148761637, 2148761638, 2153906211, 2148761637,
                    2148761638, 2153971747, 2148761637, 2148761638, 2154037283,
                    2148761637, 2148761638, 2154102819, 2148761637, 2148761638,
                    2154954802, 2154987571, 2154332195, 2148761637, 2148761638,
                    2154397731, 2148761637, 2148761638, 2154463267, 2148761637,
                    2148761638, 2154528803, 2148761637, 2148761638, 2154594339,
                    2148761637, 2148761638, 2154659875, 2148761637, 2148761638,
                    2154725411, 2148761637, 2148761638, 2154790947, 2148761637,
                    2148761638, 2154856483, 2148761637, 2148761638, 2154922019,
                    2148761637, 2148761638, 2155085827, 2154201123, 2148761637,
                    2148761638, 2157543428, 2162360364, 2161508357, 2154954802,
                    2155216947, 2156167170, 2155315241, 2154168323, 2155348003,
                    2148761637, 2148761638, 2156036138, 2156101675, 2154954802,
                    2154987571, 2155413539, 2148761637, 2148761638, 2155479075,
                    2148761637, 2148761638, 2155544611, 2148761637, 2148761638,
                    2155610147, 2148761637, 2148761638, 2155675683, 2148761637,
                    2148761638, 2155741219, 2148761637, 2148761638, 2155806755,
                    2148761637, 2148761638, 2155872291, 2148761637, 2148761638,
                    2155937827, 2148761637, 2148761638, 2156003363, 2148761637,
                    2148761638, 2155085827, 2155348003, 2148761637, 2148761638,
                    2157543428, 2157576236, 2156232709, 2156625926, 2156658695,
                    2157445172, 2157510709, 2156691461, 2156757027, 2148761637,
                    2148761638, 2156822563, 2148761637, 2148761638, 2156888099,
                    2148761637, 2148761638, 2156953635, 2148761637, 2148761638,
                    2157019171, 2148761637, 2148761638, 2157084707, 2148761637,
                    2148761638, 2157150243, 2148761637, 2148761638, 2157215779,
                    2148761637, 2148761638, 2157281315, 2148761637, 2148761638,
                    2157346851, 2148761637, 2148761638, 2157412387, 2148761637,
                    2148761638, 2157477894, 2156658695, 2158329864, 2158362669,
                    2157641763, 2148761637, 2148761638, 2157707299, 2148761637,
                    2148761638, 2157772835, 2148761637, 2148761638, 2157838371,
                    2148761637, 2148761638, 2157903907, 2148761637, 2148761638,
                    2157969443, 2148761637, 2148761638, 2158034979, 2148761637,
                    2148761638, 2158100515, 2148761637, 2148761638, 2158166051,
                    2148761637, 2148761638, 2158231587, 2148761637, 2148761638,
                    2158297123, 2148761637, 2148761638, 2159280137, 2159312942,
                    2158460963, 2148761637, 2148761638, 2159149110, 2159247415,
                    2158526499, 2148761637, 2148761638, 2158592035, 2148761637,
                    2148761638, 2158657571, 2148761637, 2148761638, 2158723107,
                    2148761637, 2148761638, 2158788643, 2148761637, 2148761638,
                    2158854179, 2148761637, 2148761638, 2158919715, 2148761637,
                    2148761638, 2158985251, 2148761637, 2148761638, 2159050787,
                    2148761637, 2148761638, 2159116323, 2148761637, 2148761638,
                    2159214627, 2148761637, 2148761638, 2160066570, 2160099375,
                    2159378467, 2148761637, 2148761638, 2159444003, 2148761637,
                    2148761638, 2159509539, 2148761637, 2148761638, 2159575075,
                    2148761637, 2148761638, 2159640611, 2148761637, 2148761638,
                    2159706147, 2148761637, 2148761638, 2159771683, 2148761637,
                    2148761638, 2159837219, 2148761637, 2148761638, 2159902755,
                    2148761637, 2148761638, 2159968291, 2148761637, 2148761638,
                    2160033827, 2148761637, 2148761638, 2161180683, 2161213488,
                    2160197644, 2160230435, 2148761637, 2148761638, 2161049656,
                    2161147961, 2160984077, 2161016890, 2160361507, 2148761637,
                    2148761638, 2160427043, 2148761637, 2148761638, 2160492579,
                    2148761637, 2148761638, 2160558115, 2148761637, 2148761638,
                    2160623651, 2148761637, 2148761638, 2160689187, 2148761637,
                    2148761638, 2160754723, 2148761637, 2148761638, 2160820259,
                    2148761637, 2148761638, 2160885795, 2148761637, 2148761638,
                    2160951331, 2148761637, 2148761638, 2161115148, 2160230435,
                    2148761637, 2148761638, 2161442830, 2161475633, 2161377339,
                    2161410108, 2156625926, 2161541127, 2162327604, 2157510709,
                    2161573893, 2161639459, 2148761637, 2148761638, 2161704995,
                    2148761637, 2148761638, 2161770531, 2148761637, 2148761638,
                    2161836067, 2148761637, 2148761638, 2161901603, 2148761637,
                    2148761638, 2161967139, 2148761637, 2148761638, 2162032675,
                    2148761637, 2148761638, 2162098211, 2148761637, 2148761638,
                    2162163747, 2148761637, 2148761638, 2162229283, 2148761637,
                    2148761638, 2162294819, 2148761637, 2148761638, 2157477894,
                    2161541127, 2158329864, 2163114029, 2162425891, 2148761637,
                    2148761638, 2162491427, 2148761637, 2148761638, 2162556963,
                    2148761637, 2148761638, 2162622499, 2148761637, 2148761638,
                    2162688035, 2148761637, 2148761638, 2162753571, 2148761637,
                    2148761638, 2162819107, 2148761637, 2148761638, 2162884643,
                    2148761637, 2148761638, 2162950179, 2148761637, 2148761638,
                    2163015715, 2148761637, 2148761638, 2163081251, 2148761637,
                    2148761638, 2159280137, 2163998766, 2163212323, 2148761637,
                    2148761638, 2163900470, 2159247415, 2163277859, 2148761637,
                    2148761638, 2163343395, 2148761637, 2148761638, 2163408931,
                    2148761637, 2148761638, 2163474467, 2148761637, 2148761638,
                    2163540003, 2148761637, 2148761638, 2163605539, 2148761637,
                    2148761638, 2163671075, 2148761637, 2148761638, 2163736611,
                    2148761637, 2148761638, 2163802147, 2148761637, 2148761638,
                    2163867683, 2148761637, 2148761638, 2163965987, 2148761637,
                    2148761638, 2160066570, 2164752431, 2164064291, 2148761637,
                    2148761638, 2164129827, 2148761637, 2148761638, 2164195363,
                    2148761637, 2148761638, 2164260899, 2148761637, 2148761638,
                    2164326435, 2148761637, 2148761638, 2164391971, 2148761637,
                    2148761638, 2164457507, 2148761637, 2148761638, 2164523043,
                    2148761637, 2148761638, 2164588579, 2148761637, 2148761638,
                    2164654115, 2148761637, 2148761638, 2164719651, 2148761637,
                    2148761638, 2161180683, 2161213488, 2160197644, 2164850723,
                    2148761637, 2148761638, 2165538872, 2161147961, 2160984077,
                    2161016890, 2164916259, 2148761637, 2148761638, 2164981795,
                    2148761637, 2148761638, 2165047331, 2148761637, 2148761638,
                    2165112867, 2148761637, 2148761638, 2165178403, 2148761637,
                    2148761638, 2165243939, 2148761637, 2148761638, 2165309475,
                    2148761637, 2148761638, 2165375011, 2148761637, 2148761638,
                    2165440547, 2148761637, 2148761638, 2165506083, 2148761637,
                    2148761638, 2161115148, 2164850723, 2148761637, 2148761638,
                    2165833791, 2165866560, 2165702717, 2165768254, 2166030352,
                    2166063169, 2166161474, 2148925475, 2148761637, 2148761638,
                    2150465590, 2165964855, 2166128656, 2167013394, 2167046211,
                    2167144516, 2166325283, 2148761637, 2148761638, 2166390819,
                    2148761637, 2148761638, 2166456355, 2148761637, 2148761638,
                    2166521891, 2148761637, 2148761638, 2166587427, 2148761637,
                    2148761638, 2166652963, 2148761637, 2148761638, 2166718499,
                    2148761637, 2148761638, 2166784035, 2148761637, 2148761638,
                    2166849571, 2148761637, 2148761638, 2166915107, 2148761637,
                    2148761638, 2166980643, 2148761637, 2148761638, 2167111698,
                    2158329864, 2167898157, 2167210019, 2148761637, 2148761638,
                    2167275555, 2148761637, 2148761638, 2167341091, 2148761637,
                    2148761638, 2167406627, 2148761637, 2148761638, 2167472163,
                    2148761637, 2148761638, 2167537699, 2148761637, 2148761638,
                    2167603235, 2148761637, 2148761638, 2167668771, 2148761637,
                    2148761638, 2167734307, 2148761637, 2148761638, 2167799843,
                    2148761637, 2148761638, 2167865379, 2148761637, 2148761638,
                    2158329864, 2167996461, 2169765961, 2169569301, 2169602117,
                    2169700422, 2168520734, 2168258590, 2168291411, 2168389716,
                    2168455198, 2168356894, 2169438230, 2169471047, 2169536584,
                    2168750115, 2148761637, 2148761638, 2168815651, 2148761637,
                    2148761638, 2168881187, 2148761637, 2148761638, 2168946723,
                    2148761637, 2148761638, 2169012259, 2148761637, 2148761638,
                    2169077795, 2148761637, 2148761638, 2169143331, 2148761637,
                    2148761638, 2169208867, 2148761637, 2148761638, 2169274403,
                    2148761637, 2148761638, 2169339939, 2148761637, 2148761638,
                    2169405475, 2148761637, 2148761638, 2169503766, 2169667605,
                    2165702717, 2169831486, 2169962521, 2169995338, 2170191947,
                    2170093646, 2170060825, 2170093646, 2170159134, 2170323020,
                    2170355789, 2170290206, 2173403167, 2172977184, 2173009955,
                    2148761637, 2148761638, 2173075543, 2173141080, 2170454094,
                    2170585177, 2170617946, 2170552350, 2170683427, 2148761637,
                    2148761638, 2170781731, 2148761637, 2148761638, 2173239327,
                    2170847267, 2148761637, 2148761638, 2170912803, 2148761637,
                    2148761638, 2170978339, 2148761637, 2148761638, 2171043875,
                    2148761637, 2148761638, 2171109411, 2148761637, 2148761638,
                    2171174947, 2148761637, 2148761638, 2171240483, 2148761637,
                    2148761638, 2171306019, 2148761637, 2148761638, 2171371555,
                    2148761637, 2148761638, 2171437091, 2148761637, 2148761638,
                    2171502627, 2148761637, 2148761638, 2173206559, 2171600931,
                    2148761637, 2148761638, 2171633695, 2171699235, 2148761637,
                    2148761638, 2171732063, 2171830307, 2148761637, 2148761638,
                    2171961377, 2171994146, 2172813405, 2172911710, 2172059683,
                    2148761637, 2148761638, 2172125219, 2148761637, 2148761638,
                    2172190755, 2148761637, 2148761638, 2172256291, 2148761637,
                    2148761638, 2172321827, 2148761637, 2148761638, 2172387363,
                    2148761637, 2148761638, 2172452899, 2148761637, 2148761638,
                    2172518435, 2148761637, 2148761638, 2172583971, 2148761637,
                    2148761638, 2172649507, 2148761637, 2148761638, 2172715043,
                    2148761637, 2148761638, 2172780578, 2172878881, 2171994146,
                    2173108256, 2173009955, 2148761637, 2148761638, 2173337691,
                    2173370460, 2173304863, 2173599771, 2173632591, 2173730896,
                    2173567006, 2173698075, 2174058525, 2174091345, 2174189650,
                    2173993045, 2174025814, 2168258590, 2168291411, 2173927508,
                    2174156829, 2174877697, 2174353410, 2174418959, 2174484497,
                    2174550035, 2174615572, 2174681111, 2174746648, 2174779418,
                    2174812188,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 13, 14, 20, 23, 23, 26, 29, 29, 30, 30, 32, 35, 35, 35, 35, 35,
                    35, 35, 35, 35, 38, 43, 43, 46, 46, 46, 51, 54, 54, 55, 55, 55, 58,
                    58, 61, 61, 64, 64, 64, 69, 69, 72, 72, 72, 75, 75, 75, 78, 78, 81,
                    81, 84, 84, 87, 87, 90, 90, 93, 93, 96, 96, 99, 99, 102, 102, 105,
                    105, 108, 108, 111, 111, 111, 111, 114, 114, 117, 117, 120, 120, 123,
                    123, 126, 126, 129, 129, 132, 132, 132, 135, 135, 135, 135, 135, 138,
                    138, 141, 141, 144, 144, 147, 147, 150, 150, 153, 153, 156, 156, 159,
                    159, 162, 162, 162, 162, 162, 162, 165, 165, 168, 168, 171, 171, 174,
                    174, 177, 177, 180, 180, 183, 183, 186, 186, 189, 189, 192, 192, 192,
                    192, 192, 192, 195, 195, 198, 198, 201, 201, 204, 204, 207, 207, 210,
                    210, 213, 213, 216, 216, 219, 219, 222, 222, 222, 225, 225, 228, 228,
                    231, 231, 234, 234, 237, 237, 240, 240, 243, 243, 246, 246, 249, 249,
                    252, 252, 255, 255, 258, 258, 261, 261, 264, 264, 267, 267, 270, 270,
                    273, 273, 276, 276, 279, 279, 282, 282, 285, 285, 285, 285, 287, 287,
                    287, 290, 290, 293, 293, 296, 296, 299, 299, 302, 302, 305, 305, 308,
                    308, 311, 311, 314, 314, 317, 317, 317, 317, 317, 321, 321, 323, 324,
                    326, 326, 327, 328, 334, 336, 339, 339, 342, 342, 345, 345, 348, 348,
                    351, 351, 354, 354, 357, 357, 360, 360, 363, 363, 366, 366, 366, 370,
                    372, 373, 373, 373, 377, 377, 377, 377, 377, 377, 377, 377, 377, 377,
                    377, 377, 377, 378, 378, 381, 381, 384, 384, 387, 387, 390, 390, 393,
                    393, 396, 396, 399, 399, 402, 402, 405, 405, 408, 408, 411, 411, 413,
                    413, 413, 413, 415, 418, 418, 421, 421, 424, 424, 427, 427, 430, 430,
                    433, 433, 436, 436, 439, 439, 442, 442, 445, 445, 448, 448, 448, 450,
                    450, 455, 455, 458, 458, 461, 461, 464, 464, 467, 467, 470, 470, 473,
                    473, 476, 476, 479, 479, 482, 482, 485, 485, 485, 488, 488, 488, 488,
                    490, 493, 493, 496, 496, 499, 499, 502, 502, 505, 505, 508, 508, 511,
                    511, 514, 514, 517, 517, 520, 520, 523, 523, 523, 525, 525, 531, 531,
                    533, 533, 533, 536, 536, 539, 539, 542, 542, 545, 545, 548, 548, 551,
                    551, 554, 554, 557, 557, 560, 560, 563, 563, 563, 563, 563, 567, 567,
                    567, 567, 569, 569, 571, 571, 571, 571, 571, 571, 571, 575, 576, 576,
                    579, 579, 582, 582, 585, 585, 588, 588, 591, 591, 594, 594, 597, 597,
                    600, 600, 603, 603, 606, 606, 609, 609, 611, 613, 616, 616, 619, 619,
                    622, 622, 625, 625, 628, 628, 631, 631, 634, 634, 637, 637, 640, 640,
                    643, 643, 646, 646, 648, 648, 653, 653, 656, 656, 659, 659, 662, 662,
                    665, 665, 668, 668, 671, 671, 674, 674, 677, 677, 680, 680, 683, 683,
                    683, 686, 686, 688, 691, 691, 694, 694, 697, 697, 700, 700, 703, 703,
                    706, 706, 709, 709, 712, 712, 715, 715, 718, 718, 721, 721, 723, 723,
                    729, 731, 734, 734, 737, 737, 740, 740, 743, 743, 746, 746, 749, 749,
                    752, 752, 755, 755, 758, 758, 761, 761, 761, 765, 765, 767, 769, 769,
                    769, 769, 769, 769, 769, 772, 777, 777, 777, 777, 777, 778, 778, 778,
                    778, 781, 781, 784, 784, 787, 787, 790, 790, 793, 793, 796, 796, 799,
                    799, 802, 802, 805, 805, 808, 808, 811, 811, 814, 814, 814, 814, 815,
                    815, 817, 820, 820, 823, 823, 826, 826, 829, 829, 832, 832, 835, 835,
                    838, 838, 841, 841, 844, 844, 847, 847, 850, 850, 850, 850, 852, 852,
                    853, 853, 856, 857, 857, 860, 861, 861, 861, 862, 862, 862, 862, 862,
                    862, 865, 865, 865, 865, 865, 865, 868, 868, 871, 871, 874, 874, 877,
                    877, 880, 880, 883, 883, 886, 886, 889, 889, 892, 892, 895, 895, 898,
                    898, 898, 899, 899, 899, 899, 899, 900, 900, 900, 900, 900, 902, 902,
                    902, 902, 906, 906, 906, 908, 908, 908, 909, 909, 909, 911, 912, 912,
                    912, 913, 919, 920, 920, 922, 923, 923, 923, 923, 926, 926, 926, 929,
                    930, 933, 933, 936, 936, 939, 939, 942, 942, 945, 945, 948, 948, 951,
                    951, 954, 954, 957, 957, 960, 960, 963, 964, 964, 967, 968, 968, 972,
                    972, 972, 972, 975, 975, 979, 979, 979, 979, 979, 982, 982, 985, 985,
                    988, 988, 991, 991, 994, 994, 997, 997, 1000, 1000, 1003, 1003, 1006,
                    1006, 1009, 1009, 1012, 1012, 1013, 1013, 1013, 1015, 1015, 1015,
                    1015, 1015, 1015, 1015, 1019, 1019, 1019, 1019, 1019, 1021, 1022,
                    1022, 1022, 1022, 1022, 1022, 1025, 1025, 1026, 1026, 1026, 1026,
                    1027, 1027, 1027, 1027, 1027, 1030, 1032, 1035, 1035, 1035, 1035,
                    1035, 1035, 1035, 1036, 1036, 1036, 1036, 1036, 1036, 1036, 1036,
                    1036, 1036, 1036, 1036, 1036, 1036, 1036, 1036, 1036, 1036, 1036,
                    1036, 1036, 1036, 1046, 1046, 1046,
                ];
                static REDUCE_DATA: &[u32] = &[
                    31, 1, 99, 32, 1, 99, 38, 1, 99, 53, 1, 99, 54, 1, 99, 55, 1, 99, 56,
                    1, 99, 57, 1, 99, 58, 1, 99, 62, 1, 99, 79, 1, 99, 2, 1, 92, 3, 1,
                    92, 4, 1, 92, 5, 1, 92, 6, 1, 92, 7, 1, 92, 10, 1, 92, 12, 1, 92, 13,
                    1, 92, 14, 1, 92, 15, 1, 92, 16, 1, 92, 18, 1, 92, 28, 1, 92, 29, 1,
                    92, 31, 1, 92, 33, 1, 92, 34, 1, 92, 35, 1, 92, 36, 1, 92, 37, 1, 92,
                    39, 1, 92, 40, 1, 92, 41, 1, 92, 42, 1, 92, 58, 1, 92, 59, 1, 92, 60,
                    1, 92, 61, 1, 92, 62, 1, 92, 63, 1, 92, 64, 1, 92, 65, 1, 92, 67, 1,
                    92, 71, 1, 92, 72, 1, 92, 73, 1, 92, 74, 1, 92, 75, 1, 92, 76, 1, 92,
                    77, 1, 92, 78, 1, 92, 79, 1, 92, 80, 1, 92, 81, 1, 92, 39, 1, 193,
                    41, 1, 193, 42, 1, 193, 41, 1, 195, 42, 1, 195, 39, 1, 194, 41, 1,
                    194, 42, 1, 194, 42, 1, 198, 42, 1, 197, 2, 1, 80, 3, 1, 80, 4, 1,
                    80, 5, 1, 80, 6, 1, 80, 7, 1, 80, 10, 1, 80, 12, 1, 80, 13, 1, 80,
                    14, 1, 80, 15, 1, 80, 16, 1, 80, 18, 1, 80, 28, 1, 80, 29, 1, 80, 31,
                    1, 80, 33, 1, 80, 34, 1, 80, 35, 1, 80, 36, 1, 80, 37, 1, 80, 39, 1,
                    80, 40, 1, 80, 41, 1, 80, 42, 1, 80, 59, 1, 80, 60, 1, 80, 61, 1, 80,
                    63, 1, 80, 64, 1, 80, 65, 1, 80, 71, 1, 80, 72, 1, 80, 73, 1, 80, 74,
                    1, 80, 75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1, 80, 79, 1, 80, 80, 1,
                    80, 81, 1, 80, 2, 1, 90, 3, 1, 90, 4, 1, 90, 5, 1, 90, 6, 1, 90, 7,
                    1, 90, 10, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1, 90, 15, 1, 90, 16, 1,
                    90, 18, 1, 90, 28, 1, 90, 29, 1, 90, 31, 1, 90, 33, 1, 90, 34, 1, 90,
                    35, 1, 90, 36, 1, 90, 37, 1, 90, 39, 1, 90, 40, 1, 90, 41, 1, 90, 42,
                    1, 90, 58, 1, 90, 59, 1, 90, 60, 1, 90, 61, 1, 90, 62, 1, 90, 63, 1,
                    90, 64, 1, 90, 65, 1, 90, 67, 1, 90, 71, 1, 90, 72, 1, 90, 73, 1, 90,
                    74, 1, 90, 75, 1, 90, 76, 1, 90, 77, 1, 90, 78, 1, 90, 79, 1, 90, 80,
                    1, 90, 81, 1, 90, 2, 1, 91, 3, 1, 91, 4, 1, 91, 5, 1, 91, 6, 1, 91,
                    7, 1, 91, 10, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1, 91, 15, 1, 91, 16,
                    1, 91, 18, 1, 91, 28, 1, 91, 29, 1, 91, 31, 1, 91, 33, 1, 91, 34, 1,
                    91, 35, 1, 91, 36, 1, 91, 37, 1, 91, 39, 1, 91, 40, 1, 91, 41, 1, 91,
                    42, 1, 91, 58, 1, 91, 59, 1, 91, 60, 1, 91, 61, 1, 91, 62, 1, 91, 63,
                    1, 91, 64, 1, 91, 65, 1, 91, 67, 1, 91, 71, 1, 91, 72, 1, 91, 73, 1,
                    91, 74, 1, 91, 75, 1, 91, 76, 1, 91, 77, 1, 91, 78, 1, 91, 79, 1, 91,
                    80, 1, 91, 81, 1, 91, 2, 1, 87, 3, 1, 87, 4, 1, 87, 5, 1, 87, 6, 1,
                    87, 7, 1, 87, 10, 1, 87, 12, 1, 87, 13, 1, 87, 14, 1, 87, 15, 1, 87,
                    16, 1, 87, 18, 1, 87, 28, 1, 87, 29, 1, 87, 31, 1, 87, 33, 1, 87, 34,
                    1, 87, 35, 1, 87, 36, 1, 87, 37, 1, 87, 39, 1, 87, 40, 1, 87, 41, 1,
                    87, 42, 1, 87, 58, 1, 87, 59, 1, 87, 60, 1, 87, 61, 1, 87, 62, 1, 87,
                    63, 1, 87, 64, 1, 87, 65, 1, 87, 67, 1, 87, 71, 1, 87, 72, 1, 87, 73,
                    1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1, 87, 78, 1, 87, 79, 1,
                    87, 80, 1, 87, 81, 1, 87, 2, 1, 88, 3, 1, 88, 4, 1, 88, 5, 1, 88, 6,
                    1, 88, 7, 1, 88, 10, 1, 88, 12, 1, 88, 13, 1, 88, 14, 1, 88, 15, 1,
                    88, 16, 1, 88, 18, 1, 88, 28, 1, 88, 29, 1, 88, 31, 1, 88, 33, 1, 88,
                    34, 1, 88, 35, 1, 88, 36, 1, 88, 37, 1, 88, 39, 1, 88, 40, 1, 88, 41,
                    1, 88, 42, 1, 88, 58, 1, 88, 59, 1, 88, 60, 1, 88, 61, 1, 88, 62, 1,
                    88, 63, 1, 88, 64, 1, 88, 65, 1, 88, 67, 1, 88, 71, 1, 88, 72, 1, 88,
                    73, 1, 88, 74, 1, 88, 75, 1, 88, 76, 1, 88, 77, 1, 88, 78, 1, 88, 79,
                    1, 88, 80, 1, 88, 81, 1, 88, 2, 1, 89, 3, 1, 89, 4, 1, 89, 5, 1, 89,
                    6, 1, 89, 7, 1, 89, 10, 1, 89, 12, 1, 89, 13, 1, 89, 14, 1, 89, 15,
                    1, 89, 16, 1, 89, 18, 1, 89, 28, 1, 89, 29, 1, 89, 31, 1, 89, 33, 1,
                    89, 34, 1, 89, 35, 1, 89, 36, 1, 89, 37, 1, 89, 39, 1, 89, 40, 1, 89,
                    41, 1, 89, 42, 1, 89, 58, 1, 89, 59, 1, 89, 60, 1, 89, 61, 1, 89, 62,
                    1, 89, 63, 1, 89, 64, 1, 89, 65, 1, 89, 67, 1, 89, 71, 1, 89, 72, 1,
                    89, 73, 1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78, 1, 89,
                    79, 1, 89, 80, 1, 89, 81, 1, 89, 63, 1, 200, 34, 1, 65, 35, 1, 65,
                    59, 1, 65, 35, 1, 64, 59, 1, 64, 32, 1, 192, 2, 1, 78, 3, 1, 78, 4,
                    1, 78, 5, 1, 78, 6, 1, 78, 7, 1, 78, 10, 1, 78, 12, 1, 78, 13, 1, 78,
                    14, 1, 78, 15, 1, 78, 16, 1, 78, 18, 1, 78, 28, 1, 78, 29, 1, 78, 31,
                    1, 78, 33, 1, 78, 34, 1, 78, 35, 1, 78, 36, 1, 78, 37, 1, 78, 39, 1,
                    78, 40, 1, 78, 41, 1, 78, 42, 1, 78, 59, 1, 78, 60, 1, 78, 61, 1, 78,
                    63, 1, 78, 64, 1, 78, 65, 1, 78, 71, 1, 78, 72, 1, 78, 73, 1, 78, 74,
                    1, 78, 75, 1, 78, 76, 1, 78, 77, 1, 78, 78, 1, 78, 79, 1, 78, 80, 1,
                    78, 81, 1, 78, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    2, 1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 10, 1,
                    74, 12, 1, 74, 13, 1, 74, 14, 1, 74, 15, 1, 74, 16, 1, 74, 18, 1, 74,
                    28, 1, 74, 29, 1, 74, 31, 1, 74, 33, 1, 74, 34, 1, 74, 35, 1, 74, 36,
                    1, 74, 37, 1, 74, 39, 1, 74, 40, 1, 74, 41, 1, 74, 42, 1, 74, 59, 1,
                    74, 60, 1, 74, 61, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1, 74, 71, 1, 74,
                    72, 1, 74, 73, 1, 74, 74, 1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74, 78,
                    1, 74, 79, 1, 74, 80, 1, 74, 81, 1, 74, 2, 1, 81, 3, 1, 81, 4, 1, 81,
                    5, 1, 81, 6, 1, 81, 7, 1, 81, 10, 1, 81, 12, 1, 81, 13, 1, 81, 14, 1,
                    81, 15, 1, 81, 16, 1, 81, 18, 1, 81, 28, 1, 81, 29, 1, 81, 31, 1, 81,
                    33, 1, 81, 34, 1, 81, 35, 1, 81, 36, 1, 81, 37, 1, 81, 39, 1, 81, 40,
                    1, 81, 41, 1, 81, 42, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1, 81, 63, 1,
                    81, 64, 1, 81, 65, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74, 1, 81,
                    75, 1, 81, 76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1, 81, 81,
                    1, 81, 59, 1, 200, 63, 1, 122, 64, 1, 122, 34, 1, 65, 35, 1, 65, 63,
                    1, 65, 64, 1, 65, 59, 1, 122, 64, 1, 122, 34, 1, 65, 35, 1, 65, 59,
                    1, 65, 64, 1, 65, 59, 1, 199, 59, 1, 123, 64, 1, 123, 35, 1, 64, 59,
                    1, 64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1,
                    66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
                    76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 2, 1, 75, 3, 1, 75, 4, 1, 75, 5, 1, 75, 6,
                    1, 75, 7, 1, 75, 10, 1, 75, 12, 1, 75, 13, 1, 75, 14, 1, 75, 15, 1,
                    75, 16, 1, 75, 18, 1, 75, 28, 1, 75, 29, 1, 75, 31, 1, 75, 33, 1, 75,
                    34, 1, 75, 35, 1, 75, 36, 1, 75, 37, 1, 75, 39, 1, 75, 40, 1, 75, 41,
                    1, 75, 42, 1, 75, 59, 1, 75, 60, 1, 75, 61, 1, 75, 63, 1, 75, 64, 1,
                    75, 65, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75, 1, 75,
                    76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1, 75, 2,
                    1, 76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 10, 1, 76,
                    12, 1, 76, 13, 1, 76, 14, 1, 76, 15, 1, 76, 16, 1, 76, 18, 1, 76, 28,
                    1, 76, 29, 1, 76, 31, 1, 76, 33, 1, 76, 34, 1, 76, 35, 1, 76, 36, 1,
                    76, 37, 1, 76, 39, 1, 76, 40, 1, 76, 41, 1, 76, 42, 1, 76, 59, 1, 76,
                    60, 1, 76, 61, 1, 76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 71, 1, 76, 72,
                    1, 76, 73, 1, 76, 74, 1, 76, 75, 1, 76, 76, 1, 76, 77, 1, 76, 78, 1,
                    76, 79, 1, 76, 80, 1, 76, 81, 1, 76, 34, 1, 73, 35, 1, 73, 36, 1, 73,
                    37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1,
                    67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67,
                    73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36,
                    1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74,
                    1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1,
                    70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59,
                    1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
                    71, 76, 1, 71, 2, 1, 85, 3, 1, 85, 4, 1, 85, 5, 1, 85, 6, 1, 85, 7,
                    1, 85, 10, 1, 85, 12, 1, 85, 13, 1, 85, 14, 1, 85, 15, 1, 85, 16, 1,
                    85, 18, 1, 85, 28, 1, 85, 29, 1, 85, 31, 1, 85, 33, 1, 85, 34, 1, 85,
                    35, 1, 85, 36, 1, 85, 37, 1, 85, 39, 1, 85, 40, 1, 85, 41, 1, 85, 42,
                    1, 85, 58, 1, 85, 59, 1, 85, 60, 1, 85, 61, 1, 85, 62, 1, 85, 63, 1,
                    85, 64, 1, 85, 65, 1, 85, 67, 1, 85, 71, 1, 85, 72, 1, 85, 73, 1, 85,
                    74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85, 79, 1, 85, 80,
                    1, 85, 81, 1, 85, 2, 1, 93, 3, 1, 93, 4, 1, 93, 5, 1, 93, 6, 1, 93,
                    7, 1, 93, 10, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 93, 15, 1, 93, 16,
                    1, 93, 18, 1, 93, 28, 1, 93, 29, 1, 93, 31, 1, 93, 33, 1, 93, 34, 1,
                    93, 35, 1, 93, 36, 1, 93, 37, 1, 93, 39, 1, 93, 40, 1, 93, 41, 1, 93,
                    42, 1, 93, 58, 1, 93, 59, 1, 93, 60, 1, 93, 61, 1, 93, 62, 1, 93, 63,
                    1, 93, 64, 1, 93, 65, 1, 93, 67, 1, 93, 71, 1, 93, 72, 1, 93, 73, 1,
                    93, 74, 1, 93, 75, 1, 93, 76, 1, 93, 77, 1, 93, 78, 1, 93, 79, 1, 93,
                    80, 1, 93, 81, 1, 93, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73,
                    72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78,
                    1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69,
                    35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59,
                    1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
                    71, 34, 1, 65, 35, 1, 65, 63, 1, 65, 59, 1, 124, 2, 1, 79, 3, 1, 79,
                    4, 1, 79, 5, 1, 79, 6, 1, 79, 7, 1, 79, 10, 1, 79, 12, 1, 79, 13, 1,
                    79, 14, 1, 79, 15, 1, 79, 16, 1, 79, 18, 1, 79, 28, 1, 79, 29, 1, 79,
                    31, 1, 79, 33, 1, 79, 34, 1, 79, 35, 1, 79, 36, 1, 79, 37, 1, 79, 39,
                    1, 79, 40, 1, 79, 41, 1, 79, 42, 1, 79, 59, 1, 79, 60, 1, 79, 61, 1,
                    79, 63, 1, 79, 64, 1, 79, 65, 1, 79, 71, 1, 79, 72, 1, 79, 73, 1, 79,
                    74, 1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1, 79, 79, 1, 79, 80,
                    1, 79, 81, 1, 79, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1,
                    66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 35, 1, 64, 63, 1, 64, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    63, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1, 73, 71, 1,
                    73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73,
                    78, 1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 63, 1, 68, 71,
                    1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69, 71, 1, 69, 72, 1, 69,
                    73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36,
                    1, 70, 37, 1, 70, 63, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1,
                    70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    63, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 2, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84,
                    10, 1, 84, 12, 1, 84, 13, 1, 84, 14, 1, 84, 15, 1, 84, 16, 1, 84, 18,
                    1, 84, 28, 1, 84, 29, 1, 84, 31, 1, 84, 33, 1, 84, 34, 1, 84, 35, 1,
                    84, 36, 1, 84, 37, 1, 84, 39, 1, 84, 40, 1, 84, 41, 1, 84, 42, 1, 84,
                    58, 1, 84, 59, 1, 84, 60, 1, 84, 61, 1, 84, 62, 1, 84, 63, 1, 84, 64,
                    1, 84, 65, 1, 84, 67, 1, 84, 71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1,
                    84, 75, 1, 84, 76, 1, 84, 77, 1, 84, 78, 1, 84, 79, 1, 84, 80, 1, 84,
                    81, 1, 84, 2, 1, 83, 3, 1, 83, 4, 1, 83, 5, 1, 83, 6, 1, 83, 7, 1,
                    83, 10, 1, 83, 12, 1, 83, 13, 1, 83, 14, 1, 83, 15, 1, 83, 16, 1, 83,
                    18, 1, 83, 28, 1, 83, 29, 1, 83, 31, 1, 83, 33, 1, 83, 34, 1, 83, 35,
                    1, 83, 36, 1, 83, 37, 1, 83, 39, 1, 83, 40, 1, 83, 41, 1, 83, 42, 1,
                    83, 58, 1, 83, 59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83,
                    64, 1, 83, 65, 1, 83, 67, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1, 83, 74,
                    1, 83, 75, 1, 83, 76, 1, 83, 77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1,
                    83, 81, 1, 83, 63, 1, 199, 63, 1, 123, 64, 1, 123, 35, 1, 64, 63, 1,
                    64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1, 66,
                    64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 64, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63,
                    1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1,
                    73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67,
                    37, 1, 67, 63, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74,
                    1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1,
                    68, 63, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
                    75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63,
                    1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1,
                    69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 63, 1, 70,
                    64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
                    1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63, 1, 71, 64, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    2, 1, 94, 3, 1, 94, 4, 1, 94, 5, 1, 94, 6, 1, 94, 7, 1, 94, 10, 1,
                    94, 12, 1, 94, 13, 1, 94, 14, 1, 94, 15, 1, 94, 16, 1, 94, 18, 1, 94,
                    28, 1, 94, 29, 1, 94, 31, 1, 94, 33, 1, 94, 34, 1, 94, 35, 1, 94, 36,
                    1, 94, 37, 1, 94, 39, 1, 94, 40, 1, 94, 41, 1, 94, 42, 1, 94, 58, 1,
                    94, 59, 1, 94, 60, 1, 94, 61, 1, 94, 62, 1, 94, 63, 1, 94, 64, 1, 94,
                    65, 1, 94, 67, 1, 94, 71, 1, 94, 72, 1, 94, 73, 1, 94, 74, 1, 94, 75,
                    1, 94, 76, 1, 94, 77, 1, 94, 78, 1, 94, 79, 1, 94, 80, 1, 94, 81, 1,
                    94, 2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 10,
                    1, 77, 12, 1, 77, 13, 1, 77, 14, 1, 77, 15, 1, 77, 16, 1, 77, 18, 1,
                    77, 28, 1, 77, 29, 1, 77, 31, 1, 77, 33, 1, 77, 34, 1, 77, 35, 1, 77,
                    36, 1, 77, 37, 1, 77, 39, 1, 77, 40, 1, 77, 41, 1, 77, 42, 1, 77, 59,
                    1, 77, 60, 1, 77, 61, 1, 77, 63, 1, 77, 64, 1, 77, 65, 1, 77, 71, 1,
                    77, 72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77, 77, 1, 77,
                    78, 1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 42, 1, 196, 34, 1, 65,
                    35, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 42,
                    1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
                    66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 42, 1, 72, 71, 1, 72,
                    72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78,
                    1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 42, 1, 73, 71, 1,
                    73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73,
                    78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 42, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1,
                    69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70,
                    42, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
                    1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 42, 1, 71, 71, 1,
                    71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64,
                    42, 1, 64, 34, 1, 65, 35, 1, 65, 40, 1, 65, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 40, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1,
                    66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72,
                    40, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76,
                    1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1,
                    73, 40, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 40, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1,
                    67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 40, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34,
                    1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 40, 1, 69, 71, 1, 69, 72, 1,
                    69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70,
                    36, 1, 70, 37, 1, 70, 40, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 40, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
                    76, 1, 71, 35, 1, 64, 40, 1, 64, 39, 1, 82, 41, 1, 82, 42, 1, 82, 34,
                    1, 65, 35, 1, 65, 39, 1, 65, 41, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1,
                    66, 36, 1, 66, 37, 1, 66, 39, 1, 66, 41, 1, 66, 42, 1, 66, 71, 1, 66,
                    72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35,
                    1, 72, 36, 1, 72, 37, 1, 72, 39, 1, 72, 41, 1, 72, 42, 1, 72, 71, 1,
                    72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
                    78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 39, 1, 73, 41,
                    1, 73, 42, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1,
                    73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67,
                    37, 1, 67, 39, 1, 67, 41, 1, 67, 42, 1, 67, 71, 1, 67, 72, 1, 67, 73,
                    1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1,
                    68, 37, 1, 68, 39, 1, 68, 41, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 39, 1, 69, 41, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1,
                    69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70,
                    36, 1, 70, 37, 1, 70, 39, 1, 70, 41, 1, 70, 42, 1, 70, 71, 1, 70, 72,
                    1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1,
                    71, 36, 1, 71, 37, 1, 71, 39, 1, 71, 41, 1, 71, 42, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 39,
                    1, 64, 41, 1, 64, 42, 1, 64, 2, 1, 11, 3, 1, 11, 10, 1, 11, 12, 1,
                    11, 13, 1, 11, 16, 1, 11, 59, 1, 11, 64, 1, 11, 65, 1, 11, 2, 1, 100,
                    3, 1, 100, 10, 1, 100, 12, 1, 100, 13, 1, 100, 16, 1, 100, 59, 1,
                    100, 64, 1, 100, 65, 1, 100, 2, 1, 117, 3, 1, 117, 10, 1, 117, 12, 1,
                    117, 13, 1, 117, 16, 1, 117, 64, 1, 117, 65, 1, 117, 2, 1, 115, 3, 1,
                    115, 4, 1, 115, 5, 1, 115, 6, 1, 115, 7, 1, 115, 9, 1, 115, 10, 1,
                    115, 12, 1, 115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 64, 1, 115, 65,
                    1, 115, 2, 1, 65, 3, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1,
                    65, 18, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 2, 1, 66,
                    3, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 18, 1, 66, 34,
                    1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1,
                    66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 2, 1, 72,
                    3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 18, 1, 72, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1,
                    72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
                    78, 1, 72, 2, 1, 73, 3, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16,
                    1, 73, 18, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1,
                    73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 2, 1, 67, 3, 1, 67, 10, 1, 67, 12,
                    1, 67, 13, 1, 67, 16, 1, 67, 18, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1,
                    67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
                    74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3, 1, 68, 10, 1, 68, 12,
                    1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1,
                    68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12,
                    1, 69, 13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1,
                    69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69,
                    74, 1, 69, 75, 1, 69, 76, 1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12,
                    1, 70, 13, 1, 70, 16, 1, 70, 18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1, 71, 3, 1, 71, 10, 1, 71, 12,
                    1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1,
                    71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71,
                    74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64, 3, 1, 64, 10, 1, 64, 12,
                    1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1,
                    64, 2, 1, 116, 3, 1, 116, 4, 1, 116, 5, 1, 116, 6, 1, 116, 7, 1, 116,
                    9, 1, 116, 10, 1, 116, 12, 1, 116, 13, 1, 116, 16, 1, 116, 59, 1,
                    116, 64, 1, 116, 65, 1, 116, 2, 1, 12, 3, 1, 12, 10, 1, 12, 12, 1,
                    12, 13, 1, 12, 16, 1, 12, 59, 1, 12, 64, 1, 12, 65, 1, 12, 2, 1, 102,
                    3, 1, 102, 10, 1, 102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 65, 1,
                    102, 2, 1, 101, 3, 1, 101, 10, 1, 101, 12, 1, 101, 13, 1, 101, 16, 1,
                    101, 59, 1, 101, 64, 1, 101, 65, 1, 101, 3, 1, 104, 10, 1, 104, 12,
                    1, 104, 13, 1, 104, 16, 1, 104, 65, 1, 104, 3, 1, 117, 4, 1, 117, 5,
                    1, 117, 6, 1, 117, 7, 1, 117, 9, 1, 117, 10, 1, 117, 12, 1, 117, 13,
                    1, 117, 16, 1, 117, 59, 1, 117, 65, 1, 117, 3, 1, 14, 4, 1, 14, 5, 1,
                    14, 6, 1, 14, 7, 1, 14, 9, 1, 14, 10, 1, 14, 12, 1, 14, 13, 1, 14,
                    16, 1, 14, 59, 1, 14, 65, 1, 14, 31, 1, 99, 32, 1, 99, 38, 1, 99, 53,
                    1, 99, 54, 1, 99, 55, 1, 99, 56, 1, 99, 57, 1, 99, 58, 1, 99, 62, 1,
                    99, 79, 1, 99, 2, 1, 117, 3, 1, 117, 10, 1, 117, 12, 1, 117, 13, 1,
                    117, 16, 1, 117, 59, 1, 117, 64, 1, 117, 2, 1, 65, 3, 1, 65, 10, 1,
                    65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1, 65,
                    59, 1, 65, 64, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1, 66, 13,
                    1, 66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
                    66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
                    75, 1, 66, 76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13,
                    1, 72, 16, 1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
                    72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72,
                    75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 73, 3, 1, 73, 10,
                    1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 2,
                    1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1,
                    67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67,
                    71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 2,
                    1, 68, 3, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1,
                    68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 2,
                    1, 69, 3, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 18, 1,
                    69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69,
                    71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 2,
                    1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 18, 1,
                    70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70,
                    71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2,
                    1, 71, 3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1,
                    71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71,
                    71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2,
                    1, 64, 3, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1,
                    64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 2, 1, 102, 3, 1, 102, 10, 1,
                    102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 59, 1, 102, 3, 1, 104, 10,
                    1, 104, 12, 1, 104, 13, 1, 104, 16, 1, 104, 59, 1, 104, 3, 1, 15, 4,
                    1, 15, 5, 1, 15, 6, 1, 15, 7, 1, 15, 9, 1, 15, 10, 1, 15, 12, 1, 15,
                    13, 1, 15, 16, 1, 15, 59, 1, 15, 65, 1, 15, 3, 1, 121, 10, 1, 121,
                    12, 1, 121, 13, 1, 121, 16, 1, 121, 59, 1, 121, 55, 1, 17, 58, 1, 17,
                    55, 1, 18, 58, 1, 18, 55, 1, 19, 58, 1, 19, 55, 1, 20, 58, 1, 20, 55,
                    1, 21, 58, 1, 21, 55, 1, 22, 58, 1, 22, 3, 1, 118, 4, 1, 118, 5, 1,
                    118, 6, 1, 118, 7, 1, 118, 10, 1, 118, 12, 1, 118, 13, 1, 118, 16, 1,
                    118, 59, 1, 118, 65, 1, 118, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16,
                    7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16, 1, 16, 59, 1, 16, 3,
                    1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1, 65,
                    13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 3, 1, 66, 4,
                    1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66,
                    16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 71,
                    1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1,
                    72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72, 13,
                    1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1,
                    73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73,
                    36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4, 1,
                    67, 5, 1, 67, 6, 1, 67, 7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1,
                    68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7, 1, 68, 10, 1, 68, 12, 1, 68, 13,
                    1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1,
                    68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
                    3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 10, 1, 69, 12, 1,
                    69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69,
                    59, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76,
                    1, 69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 10, 1, 70,
                    12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
                    1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1,
                    70, 76, 1, 70, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10,
                    1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1,
                    71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1,
                    64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64,
                    3, 1, 120, 10, 1, 120, 12, 1, 120, 13, 1, 120, 16, 1, 120, 59, 1,
                    120, 3, 1, 119, 4, 1, 119, 5, 1, 119, 6, 1, 119, 7, 1, 119, 10, 1,
                    119, 12, 1, 119, 13, 1, 119, 16, 1, 119, 59, 1, 119, 65, 1, 119, 3,
                    1, 13, 10, 1, 13, 12, 1, 13, 13, 1, 13, 16, 1, 13, 59, 1, 13, 65, 1,
                    13, 3, 1, 103, 10, 1, 103, 12, 1, 103, 13, 1, 103, 16, 1, 103, 59, 1,
                    103, 65, 1, 103, 10, 1, 106, 12, 1, 106, 13, 1, 106, 16, 1, 106, 59,
                    1, 106, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 59, 1, 23, 10, 1,
                    65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65,
                    10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1,
                    66, 75, 1, 66, 76, 1, 66, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73,
                    36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 10, 1, 67, 12, 1,
                    67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16,
                    1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1,
                    69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 10, 1, 70,
                    12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
                    1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1,
                    70, 76, 1, 70, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71,
                    35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73,
                    1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 10, 1, 64, 12, 1, 64, 13, 1,
                    64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 10, 1, 105, 12, 1, 105, 13, 1,
                    105, 16, 1, 105, 59, 1, 105, 65, 1, 105, 12, 1, 108, 13, 1, 108, 16,
                    1, 108, 59, 1, 108, 12, 1, 122, 13, 1, 122, 16, 1, 122, 59, 1, 122,
                    64, 1, 122, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65,
                    59, 1, 65, 64, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35,
                    1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1,
                    66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72,
                    16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73,
                    35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72,
                    1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1,
                    73, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67,
                    37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74,
                    1, 67, 75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68,
                    72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13,
                    1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1,
                    69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
                    76, 1, 69, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36,
                    1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
                    70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 12, 1, 71, 13, 1, 71, 16, 1, 71,
                    34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71,
                    1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 12, 1,
                    64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 12, 1,
                    124, 13, 1, 124, 16, 1, 124, 59, 1, 124, 12, 1, 123, 13, 1, 123, 16,
                    1, 123, 59, 1, 123, 64, 1, 123, 12, 1, 24, 13, 1, 24, 16, 1, 24, 59,
                    1, 24, 65, 1, 24, 12, 1, 107, 13, 1, 107, 16, 1, 107, 59, 1, 107, 65,
                    1, 107, 13, 1, 110, 16, 1, 110, 59, 1, 110, 13, 1, 25, 16, 1, 25, 59,
                    1, 25, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 13, 1,
                    66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 13,
                    1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36,
                    1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1,
                    73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 13, 1, 67, 16, 1, 67,
                    34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71, 1, 67, 72,
                    1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 13, 1, 68, 16, 1,
                    68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 71, 1, 68,
                    72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 13, 1, 69, 16,
                    1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1,
                    69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 13, 1, 70,
                    16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 71,
                    1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 13, 1,
                    71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71,
                    71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 13,
                    1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 13, 1, 109, 16, 1, 109, 59,
                    1, 109, 65, 1, 109, 16, 1, 112, 59, 1, 112, 16, 1, 125, 59, 1, 125,
                    64, 1, 125, 65, 1, 125, 16, 1, 129, 59, 1, 129, 64, 1, 129, 16, 1,
                    28, 59, 1, 28, 64, 1, 28, 65, 1, 28, 16, 1, 29, 59, 1, 29, 64, 1, 29,
                    65, 1, 29, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59,
                    1, 65, 64, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1,
                    66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66,
                    73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16,
                    1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35,
                    1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1,
                    73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73,
                    14, 1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
                    67, 75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68,
                    35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72,
                    1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1,
                    69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69,
                    64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76,
                    1, 69, 14, 1, 70, 15, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34,
                    1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1,
                    71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 14, 1, 64,
                    15, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 16, 1, 128,
                    59, 1, 128, 64, 1, 128, 65, 1, 128, 16, 1, 27, 59, 1, 27, 64, 1, 27,
                    65, 1, 27, 16, 1, 127, 59, 1, 127, 16, 1, 126, 59, 1, 126, 64, 1,
                    126, 65, 1, 126, 16, 1, 26, 59, 1, 26, 65, 1, 26, 16, 1, 111, 59, 1,
                    111, 65, 1, 111, 59, 1, 114, 65, 1, 114, 59, 1, 132, 65, 1, 132, 59,
                    1, 130, 65, 1, 130, 59, 1, 131, 65, 1, 131, 59, 1, 30, 65, 1, 30, 59,
                    1, 113, 65, 1, 113, 59, 1, 10, 65, 1, 10, 3, 1, 121, 10, 1, 121, 12,
                    1, 121, 13, 1, 121, 16, 1, 121, 65, 1, 121, 3, 1, 16, 4, 1, 16, 5, 1,
                    16, 6, 1, 16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16, 1, 16,
                    65, 1, 16, 3, 1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1,
                    65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65,
                    3, 1, 66, 4, 1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1,
                    66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 3, 1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72,
                    12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37,
                    1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
                    72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6,
                    1, 73, 7, 1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1,
                    73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3,
                    1, 67, 4, 1, 67, 5, 1, 67, 6, 1, 67, 7, 1, 67, 10, 1, 67, 12, 1, 67,
                    13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 65,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6, 1, 68, 7, 1, 68, 10, 1, 68, 12,
                    1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1,
                    68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68,
                    76, 1, 68, 3, 1, 69, 4, 1, 69, 5, 1, 69, 6, 1, 69, 7, 1, 69, 10, 1,
                    69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75,
                    1, 69, 76, 1, 69, 3, 1, 70, 4, 1, 70, 5, 1, 70, 6, 1, 70, 7, 1, 70,
                    10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36,
                    1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1,
                    70, 75, 1, 70, 76, 1, 70, 3, 1, 71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7,
                    1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1,
                    71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71,
                    74, 1, 71, 75, 1, 71, 76, 1, 71, 3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1,
                    64, 7, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64,
                    65, 1, 64, 3, 1, 120, 10, 1, 120, 12, 1, 120, 13, 1, 120, 16, 1, 120,
                    65, 1, 120, 10, 1, 106, 12, 1, 106, 13, 1, 106, 16, 1, 106, 65, 1,
                    106, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 65, 1, 23, 10, 1,
                    65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65,
                    10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1,
                    66, 75, 1, 66, 76, 1, 66, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73,
                    36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 10, 1, 67, 12, 1,
                    67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16,
                    1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1,
                    69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 10, 1, 70,
                    12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37,
                    1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1,
                    70, 76, 1, 70, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71,
                    35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73,
                    1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 10, 1, 64, 12, 1, 64, 13, 1,
                    64, 16, 1, 64, 35, 1, 64, 65, 1, 64, 12, 1, 108, 13, 1, 108, 16, 1,
                    108, 65, 1, 108, 12, 1, 122, 13, 1, 122, 16, 1, 122, 64, 1, 122, 65,
                    1, 122, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1,
                    65, 65, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
                    36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72, 16, 1,
                    72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 12,
                    1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13, 1, 69,
                    16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 12, 1, 64, 13,
                    1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 12, 1, 124, 13, 1,
                    124, 16, 1, 124, 65, 1, 124, 12, 1, 123, 13, 1, 123, 16, 1, 123, 64,
                    1, 123, 65, 1, 123, 13, 1, 110, 16, 1, 110, 65, 1, 110, 13, 1, 25,
                    16, 1, 25, 65, 1, 25, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 65,
                    1, 65, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
                    66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
                    76, 1, 66, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37,
                    1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
                    72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73,
                    35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73,
                    1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 13, 1,
                    67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67,
                    71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 13,
                    1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65, 1,
                    68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
                    13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70,
                    65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
                    1, 70, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
                    76, 1, 71, 13, 1, 64, 16, 1, 64, 35, 1, 64, 65, 1, 64, 16, 1, 112,
                    65, 1, 112, 16, 1, 129, 64, 1, 129, 65, 1, 129, 14, 1, 65, 15, 1, 65,
                    16, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 14, 1, 66, 15,
                    1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1,
                    66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
                    76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36,
                    1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1,
                    72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 14, 1, 73,
                    15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64,
                    1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1,
                    73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67, 16, 1, 67,
                    34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 14, 1,
                    68, 15, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
                    64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
                    1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1,
                    69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69,
                    73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70, 15, 1, 70, 16,
                    1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1,
                    70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
                    14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37,
                    1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1,
                    71, 75, 1, 71, 76, 1, 71, 14, 1, 64, 15, 1, 64, 16, 1, 64, 35, 1, 64,
                    64, 1, 64, 65, 1, 64, 16, 1, 127, 65, 1, 127, 21, 1, 138, 59, 1, 135,
                    21, 1, 136, 21, 1, 137, 64, 1, 32, 65, 1, 32, 64, 1, 139, 65, 1, 139,
                    65, 1, 141, 64, 1, 140, 65, 1, 140, 65, 1, 31, 3, 1, 34, 64, 1, 34,
                    65, 1, 34, 3, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 3,
                    1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1,
                    66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
                    3, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 3, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73,
                    37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74,
                    1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 34, 1,
                    67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67,
                    72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1, 68, 34,
                    1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 3, 1, 69,
                    34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71,
                    1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 3, 1,
                    70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70,
                    71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 3,
                    1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    3, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 3, 1, 142, 64, 1, 142, 65,
                    1, 142, 3, 1, 144, 65, 1, 144, 3, 1, 143, 64, 1, 143, 65, 1, 143, 65,
                    1, 106, 65, 1, 23, 34, 1, 65, 35, 1, 65, 65, 1, 65, 34, 1, 66, 35, 1,
                    66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
                    74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37,
                    1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
                    72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73,
                    37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75,
                    1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1,
                    67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65,
                    1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1,
                    68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69,
                    72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35,
                    1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1,
                    70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71,
                    37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75,
                    1, 71, 76, 1, 71, 35, 1, 64, 65, 1, 64, 65, 1, 33, 65, 1, 106, 65, 1,
                    35, 27, 1, 153, 28, 1, 49, 29, 1, 49, 31, 1, 49, 33, 1, 49, 59, 1,
                    49, 60, 1, 49, 61, 1, 49, 64, 1, 49, 65, 1, 49, 70, 1, 49, 59, 1,
                    170, 64, 1, 170, 59, 1, 172, 59, 1, 171, 64, 1, 171, 28, 1, 51, 29,
                    1, 51, 31, 1, 51, 33, 1, 51, 59, 1, 51, 60, 1, 51, 61, 1, 51, 64, 1,
                    51, 65, 1, 51, 70, 1, 51, 28, 1, 50, 29, 1, 50, 31, 1, 50, 33, 1, 50,
                    59, 1, 50, 60, 1, 50, 61, 1, 50, 64, 1, 50, 65, 1, 50, 70, 1, 50, 59,
                    1, 151, 64, 1, 151, 28, 1, 40, 29, 1, 40, 31, 1, 40, 33, 1, 40, 59,
                    1, 40, 64, 1, 40, 28, 1, 38, 29, 1, 38, 31, 1, 38, 33, 1, 38, 59, 1,
                    38, 64, 1, 38, 28, 1, 39, 29, 1, 39, 31, 1, 39, 33, 1, 39, 59, 1, 39,
                    64, 1, 39, 28, 1, 41, 29, 1, 41, 31, 1, 41, 33, 1, 41, 59, 1, 41, 64,
                    1, 41, 28, 1, 65, 29, 1, 65, 31, 1, 65, 33, 1, 65, 34, 1, 65, 35, 1,
                    65, 59, 1, 65, 64, 1, 65, 28, 1, 66, 29, 1, 66, 31, 1, 66, 33, 1, 66,
                    34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71,
                    1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 28, 1,
                    72, 29, 1, 72, 31, 1, 72, 33, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72,
                    37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74,
                    1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 28, 1, 73, 29, 1,
                    73, 31, 1, 73, 33, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
                    59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75,
                    1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 28, 1, 67, 29, 1, 67, 31, 1,
                    67, 33, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67,
                    64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 28, 1, 68, 29, 1, 68, 31, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 28, 1, 69, 29, 1, 69, 31,
                    1, 69, 33, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1,
                    69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
                    76, 1, 69, 28, 1, 70, 29, 1, 70, 31, 1, 70, 33, 1, 70, 34, 1, 70, 35,
                    1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1,
                    70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 28, 1, 71, 29, 1, 71,
                    31, 1, 71, 33, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59,
                    1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1,
                    71, 76, 1, 71, 28, 1, 64, 29, 1, 64, 31, 1, 64, 33, 1, 64, 35, 1, 64,
                    59, 1, 64, 64, 1, 64, 28, 1, 148, 29, 1, 148, 31, 1, 148, 33, 1, 148,
                    59, 1, 148, 64, 1, 148, 59, 1, 150, 64, 1, 150, 28, 1, 149, 29, 1,
                    149, 31, 1, 149, 33, 1, 149, 59, 1, 149, 64, 1, 149, 59, 1, 37, 64,
                    1, 37, 59, 1, 145, 64, 1, 145, 59, 1, 147, 59, 1, 146, 64, 1, 146,
                    65, 1, 36, 65, 1, 42, 55, 1, 162, 59, 1, 157, 59, 1, 154, 64, 1, 154,
                    59, 1, 156, 55, 1, 162, 59, 1, 155, 64, 1, 155, 59, 1, 44, 64, 1, 44,
                    60, 1, 160, 60, 1, 158, 60, 1, 159, 61, 1, 179, 55, 1, 162, 70, 1,
                    182, 70, 1, 180, 70, 1, 181, 31, 1, 53, 32, 1, 53, 38, 1, 53, 46, 1,
                    53, 48, 1, 53, 49, 1, 53, 50, 1, 53, 51, 1, 53, 52, 1, 53, 53, 1, 53,
                    54, 1, 53, 55, 1, 53, 56, 1, 53, 57, 1, 53, 58, 1, 53, 61, 1, 53, 62,
                    1, 53, 34, 1, 65, 35, 1, 65, 60, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1,
                    66, 37, 1, 66, 60, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
                    75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 60,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
                    60, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
                    1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 60, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67,
                    76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 60, 1, 68, 71,
                    1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 60, 1, 69, 71, 1, 69, 72, 1, 69,
                    73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36,
                    1, 70, 37, 1, 70, 60, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1,
                    70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    60, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 35, 1, 64, 60, 1, 64, 31, 1, 56, 32, 1, 56, 38, 1, 56, 46, 1,
                    56, 48, 1, 56, 49, 1, 56, 50, 1, 56, 51, 1, 56, 52, 1, 56, 53, 1, 56,
                    54, 1, 56, 55, 1, 56, 56, 1, 56, 57, 1, 56, 58, 1, 56, 61, 1, 56, 62,
                    1, 56, 65, 1, 190, 65, 1, 189, 31, 1, 58, 32, 1, 58, 38, 1, 58, 46,
                    1, 58, 48, 1, 58, 49, 1, 58, 50, 1, 58, 51, 1, 58, 52, 1, 58, 53, 1,
                    58, 54, 1, 58, 55, 1, 58, 56, 1, 58, 57, 1, 58, 58, 1, 58, 61, 1, 58,
                    62, 1, 58, 69, 1, 61, 82, 1, 61, 69, 1, 62, 82, 1, 62, 61, 1, 186,
                    64, 1, 186, 61, 1, 60, 64, 1, 60, 34, 1, 65, 35, 1, 65, 61, 1, 65,
                    64, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 61, 1, 66, 64,
                    1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
                    66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 61, 1, 72, 64, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 61, 1,
                    73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 61, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
                    67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
                    61, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
                    1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 61, 1,
                    69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
                    76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 61, 1, 70, 64,
                    1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
                    70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 61, 1, 71, 64, 1, 71,
                    71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35,
                    1, 64, 61, 1, 64, 64, 1, 64, 69, 1, 63, 82, 1, 63, 61, 1, 188, 61, 1,
                    187, 64, 1, 187, 31, 1, 57, 32, 1, 57, 38, 1, 57, 46, 1, 57, 48, 1,
                    57, 49, 1, 57, 50, 1, 57, 51, 1, 57, 52, 1, 57, 53, 1, 57, 54, 1, 57,
                    55, 1, 57, 56, 1, 57, 57, 1, 57, 58, 1, 57, 61, 1, 57, 62, 1, 57, 31,
                    1, 176, 32, 1, 176, 38, 1, 176, 46, 1, 176, 48, 1, 176, 49, 1, 176,
                    50, 1, 176, 51, 1, 176, 52, 1, 176, 53, 1, 176, 54, 1, 176, 55, 1,
                    176, 56, 1, 176, 57, 1, 176, 58, 1, 176, 61, 1, 176, 62, 1, 176, 31,
                    1, 59, 32, 1, 59, 38, 1, 59, 46, 1, 59, 48, 1, 59, 49, 1, 59, 50, 1,
                    59, 51, 1, 59, 52, 1, 59, 53, 1, 59, 54, 1, 59, 55, 1, 59, 56, 1, 59,
                    57, 1, 59, 58, 1, 59, 61, 1, 59, 62, 1, 59, 61, 1, 178, 31, 1, 177,
                    32, 1, 177, 38, 1, 177, 46, 1, 177, 48, 1, 177, 49, 1, 177, 50, 1,
                    177, 51, 1, 177, 52, 1, 177, 53, 1, 177, 54, 1, 177, 55, 1, 177, 56,
                    1, 177, 57, 1, 177, 58, 1, 177, 61, 1, 177, 62, 1, 177, 0, 1, 52, 19,
                    1, 52, 22, 1, 52, 24, 1, 52, 25, 1, 52, 31, 1, 52, 32, 1, 52, 38, 1,
                    52, 41, 1, 52, 43, 1, 52, 44, 1, 52, 45, 1, 52, 46, 1, 52, 48, 1, 52,
                    49, 1, 52, 50, 1, 52, 51, 1, 52, 52, 1, 52, 53, 1, 52, 54, 1, 52, 55,
                    1, 52, 56, 1, 52, 57, 1, 52, 58, 1, 52, 61, 1, 52, 62, 1, 52, 85, 1,
                    52, 31, 1, 55, 32, 1, 55, 38, 1, 55, 46, 1, 55, 48, 1, 55, 49, 1, 55,
                    50, 1, 55, 51, 1, 55, 52, 1, 55, 53, 1, 55, 54, 1, 55, 55, 1, 55, 56,
                    1, 55, 57, 1, 55, 58, 1, 55, 61, 1, 55, 62, 1, 55, 31, 1, 185, 32, 1,
                    185, 38, 1, 185, 46, 1, 185, 48, 1, 185, 49, 1, 185, 50, 1, 185, 51,
                    1, 185, 52, 1, 185, 53, 1, 185, 54, 1, 185, 55, 1, 185, 56, 1, 185,
                    57, 1, 185, 58, 1, 185, 61, 1, 185, 62, 1, 185, 31, 1, 183, 32, 1,
                    183, 38, 1, 183, 46, 1, 183, 48, 1, 183, 49, 1, 183, 50, 1, 183, 51,
                    1, 183, 52, 1, 183, 53, 1, 183, 54, 1, 183, 55, 1, 183, 56, 1, 183,
                    57, 1, 183, 58, 1, 183, 61, 1, 183, 62, 1, 183, 31, 1, 184, 32, 1,
                    184, 38, 1, 184, 46, 1, 184, 48, 1, 184, 49, 1, 184, 50, 1, 184, 51,
                    1, 184, 52, 1, 184, 53, 1, 184, 54, 1, 184, 55, 1, 184, 56, 1, 184,
                    57, 1, 184, 58, 1, 184, 61, 1, 184, 62, 1, 184, 31, 1, 54, 32, 1, 54,
                    38, 1, 54, 46, 1, 54, 48, 1, 54, 49, 1, 54, 50, 1, 54, 51, 1, 54, 52,
                    1, 54, 53, 1, 54, 54, 1, 54, 55, 1, 54, 56, 1, 54, 57, 1, 54, 58, 1,
                    54, 61, 1, 54, 62, 1, 54, 0, 1, 43, 19, 1, 43, 22, 1, 43, 24, 1, 43,
                    25, 1, 43, 43, 1, 43, 44, 1, 43, 45, 1, 43, 85, 1, 43, 61, 1, 166,
                    61, 1, 46, 64, 1, 46, 61, 1, 163, 64, 1, 163, 61, 1, 165, 61, 1, 164,
                    64, 1, 164, 0, 1, 45, 19, 1, 45, 22, 1, 45, 24, 1, 45, 25, 1, 45, 43,
                    1, 45, 44, 1, 45, 45, 1, 45, 85, 1, 45, 61, 1, 175, 64, 1, 175, 61,
                    1, 173, 64, 1, 173, 61, 1, 174, 64, 1, 174, 61, 1, 48, 64, 1, 48, 61,
                    1, 167, 64, 1, 167, 61, 1, 169, 61, 1, 168, 64, 1, 168, 0, 1, 47, 19,
                    1, 47, 22, 1, 47, 24, 1, 47, 25, 1, 47, 43, 1, 47, 44, 1, 47, 45, 1,
                    47, 85, 1, 47, 0, 1, 95, 19, 1, 95, 22, 1, 95, 24, 1, 95, 25, 1, 95,
                    43, 1, 95, 44, 1, 95, 45, 1, 95, 85, 1, 95, 0, 1, 1, 19, 1, 1, 22, 1,
                    1, 24, 1, 1, 25, 1, 1, 43, 1, 1, 44, 1, 1, 45, 1, 1, 85, 1, 1, 0, 1,
                    2, 19, 1, 2, 22, 1, 2, 24, 1, 2, 25, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1,
                    2, 85, 1, 2, 0, 1, 3, 19, 1, 3, 22, 1, 3, 24, 1, 3, 25, 1, 3, 43, 1,
                    3, 44, 1, 3, 45, 1, 3, 85, 1, 3, 0, 1, 4, 19, 1, 4, 22, 1, 4, 24, 1,
                    4, 25, 1, 4, 43, 1, 4, 44, 1, 4, 45, 1, 4, 85, 1, 4, 0, 1, 5, 19, 1,
                    5, 22, 1, 5, 24, 1, 5, 25, 1, 5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 85, 1,
                    5, 0, 1, 6, 19, 1, 6, 22, 1, 6, 24, 1, 6, 25, 1, 6, 43, 1, 6, 44, 1,
                    6, 45, 1, 6, 85, 1, 6, 0, 1, 7, 19, 1, 7, 22, 1, 7, 24, 1, 7, 25, 1,
                    7, 43, 1, 7, 44, 1, 7, 45, 1, 7, 85, 1, 7, 0, 1, 8, 19, 1, 8, 22, 1,
                    8, 24, 1, 8, 25, 1, 8, 43, 1, 8, 44, 1, 8, 45, 1, 8, 85, 1, 8, 0, 1,
                    9, 19, 1, 9, 22, 1, 9, 24, 1, 9, 25, 1, 9, 43, 1, 9, 44, 1, 9, 45, 1,
                    9, 85, 1, 9, 85, 1, 97, 0, 1, 96, 19, 1, 96, 22, 1, 96, 24, 1, 96,
                    25, 1, 96, 43, 1, 96, 44, 1, 96, 45, 1, 96, 85, 1, 96, 85, 1, 0,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 33, 33, 33, 168, 168, 168, 177, 183, 192, 195, 195, 198,
                    198, 324, 459, 594, 729, 864, 999, 999, 1002, 1002, 1002, 1011, 1011,
                    1011, 1011, 1017, 1020, 1020, 1146, 1146, 1179, 1179, 1218, 1218,
                    1344, 1470, 1473, 1479, 1479, 1491, 1497, 1497, 1509, 1512, 1512,
                    1518, 1518, 1527, 1527, 1563, 1563, 1605, 1605, 1731, 1731, 1857,
                    1857, 1899, 1899, 1935, 1935, 1971, 1971, 2007, 2007, 2043, 2043,
                    2079, 2079, 2214, 2214, 2349, 2349, 2382, 2382, 2421, 2421, 2454,
                    2454, 2487, 2487, 2520, 2520, 2553, 2553, 2553, 2562, 2565, 2565,
                    2691, 2691, 2724, 2724, 2763, 2763, 2769, 2769, 2802, 2802, 2841,
                    2841, 2874, 2874, 2907, 2907, 2940, 2940, 2973, 3108, 3108, 3243,
                    3246, 3246, 3252, 3252, 3261, 3261, 3297, 3297, 3339, 3339, 3381,
                    3381, 3417, 3417, 3453, 3453, 3489, 3489, 3525, 3525, 3561, 3561,
                    3696, 3822, 3825, 3825, 3834, 3834, 3867, 3867, 3906, 3906, 3945,
                    3945, 3978, 3978, 4011, 4011, 4044, 4044, 4077, 4077, 4110, 4110,
                    4116, 4116, 4116, 4125, 4125, 4158, 4158, 4197, 4197, 4236, 4236,
                    4269, 4269, 4302, 4302, 4335, 4335, 4368, 4368, 4401, 4401, 4407,
                    4407, 4416, 4416, 4431, 4431, 4470, 4470, 4515, 4515, 4560, 4560,
                    4599, 4599, 4638, 4638, 4677, 4677, 4716, 4716, 4755, 4755, 4767,
                    4794, 4821, 4845, 4845, 4887, 4887, 4920, 4920, 4977, 4977, 5040,
                    5040, 5103, 5103, 5160, 5160, 5217, 5217, 5274, 5274, 5331, 5331,
                    5388, 5388, 5418, 5460, 5487, 5508, 5508, 5535, 5553, 5553, 5589,
                    5625, 5625, 5658, 5658, 5682, 5682, 5715, 5715, 5772, 5772, 5835,
                    5835, 5898, 5898, 5955, 5955, 6012, 6012, 6069, 6069, 6126, 6126,
                    6183, 6183, 6213, 6234, 6234, 6252, 6252, 6252, 6288, 6306, 6312,
                    6312, 6318, 6318, 6324, 6324, 6330, 6330, 6336, 6336, 6342, 6375,
                    6375, 6375, 6375, 6405, 6405, 6441, 6441, 6501, 6501, 6567, 6567,
                    6633, 6633, 6693, 6693, 6753, 6753, 6813, 6813, 6873, 6873, 6933,
                    6933, 6966, 6984, 7017, 7038, 7059, 7074, 7074, 7089, 7089, 7110,
                    7110, 7155, 7155, 7206, 7206, 7257, 7257, 7302, 7302, 7347, 7347,
                    7392, 7392, 7437, 7437, 7482, 7482, 7500, 7518, 7530, 7530, 7530,
                    7545, 7545, 7566, 7566, 7611, 7611, 7662, 7662, 7713, 7713, 7758,
                    7758, 7803, 7803, 7848, 7848, 7893, 7893, 7938, 7938, 7956, 7968,
                    7968, 7983, 7998, 8013, 8022, 8022, 8031, 8031, 8046, 8046, 8085,
                    8085, 8130, 8130, 8175, 8175, 8214, 8214, 8253, 8253, 8292, 8292,
                    8331, 8331, 8370, 8370, 8382, 8394, 8400, 8400, 8400, 8412, 8421,
                    8433, 8445, 8445, 8466, 8466, 8511, 8511, 8562, 8562, 8613, 8613,
                    8658, 8658, 8703, 8703, 8748, 8748, 8793, 8793, 8838, 8838, 8856,
                    8868, 8880, 8886, 8886, 8898, 8907, 8916, 8922, 8922, 8928, 8928,
                    8934, 8940, 8946, 8952, 8958, 8976, 8976, 8976, 8976, 9006, 9006,
                    9042, 9042, 9102, 9102, 9168, 9168, 9234, 9234, 9294, 9294, 9354,
                    9354, 9414, 9414, 9474, 9474, 9534, 9534, 9567, 9585, 9600, 9600,
                    9615, 9615, 9636, 9636, 9681, 9681, 9732, 9732, 9783, 9783, 9828,
                    9828, 9873, 9873, 9918, 9918, 9963, 9963, 10008, 10008, 10026, 10038,
                    10038, 10038, 10053, 10053, 10074, 10074, 10119, 10119, 10170, 10170,
                    10221, 10221, 10266, 10266, 10311, 10311, 10356, 10356, 10401, 10401,
                    10446, 10446, 10464, 10476, 10476, 10491, 10500, 10500, 10509, 10509,
                    10524, 10524, 10563, 10563, 10608, 10608, 10653, 10653, 10692, 10692,
                    10731, 10731, 10770, 10770, 10809, 10809, 10848, 10848, 10860, 10866,
                    10866, 10866, 10875, 10875, 10896, 10896, 10941, 10941, 10992, 10992,
                    11043, 11043, 11088, 11088, 11133, 11133, 11178, 11178, 11223, 11223,
                    11268, 11268, 11286, 11292, 11292, 11292, 11295, 11295, 11298, 11298,
                    11298, 11301, 11304, 11304, 11304, 11304, 11304, 11310, 11316, 11319,
                    11319, 11325, 11328, 11328, 11328, 11328, 11328, 11337, 11337, 11352,
                    11352, 11391, 11391, 11436, 11436, 11481, 11481, 11520, 11520, 11559,
                    11559, 11598, 11598, 11637, 11637, 11676, 11676, 11688, 11697, 11703,
                    11703, 11712, 11715, 11715, 11718, 11718, 11727, 11727, 11760, 11760,
                    11799, 11799, 11838, 11838, 11871, 11871, 11904, 11904, 11937, 11937,
                    11970, 11970, 12003, 12003, 12009, 12012, 12012, 12015, 12018, 12021,
                    12021, 12021, 12021, 12051, 12051, 12051, 12057, 12060, 12060, 12066,
                    12066, 12096, 12096, 12126, 12132, 12150, 12150, 12168, 12168, 12186,
                    12186, 12204, 12204, 12228, 12228, 12276, 12276, 12330, 12330, 12384,
                    12384, 12432, 12432, 12480, 12480, 12528, 12528, 12576, 12576, 12624,
                    12624, 12645, 12663, 12669, 12687, 12693, 12699, 12702, 12702, 12708,
                    12708, 12711, 12711, 12711, 12711, 12714, 12714, 12720, 12726, 12729,
                    12732, 12738, 12738, 12738, 12744, 12744, 12747, 12747, 12750, 12753,
                    12753, 12756, 12759, 12759, 12762, 12762, 12765, 12768, 12768, 12768,
                    12768, 12819, 12819, 12819, 12819, 12828, 12828, 12861, 12861, 12900,
                    12900, 12939, 12939, 12972, 12972, 13005, 13005, 13038, 13038, 13071,
                    13071, 13104, 13104, 13110, 13110, 13110, 13110, 13110, 13110, 13161,
                    13164, 13167, 13167, 13218, 13218, 13218, 13218, 13224, 13230, 13236,
                    13236, 13236, 13242, 13242, 13254, 13254, 13290, 13290, 13332, 13332,
                    13374, 13374, 13410, 13410, 13446, 13446, 13482, 13482, 13518, 13518,
                    13554, 13554, 13563, 13563, 13569, 13572, 13572, 13578, 13578, 13629,
                    13680, 13680, 13731, 13734, 13785, 13785, 13866, 13917, 13968, 13968,
                    14019, 14070, 14121, 14148, 14148, 14151, 14151, 14151, 14157, 14163,
                    14166, 14166, 14172, 14172, 14199, 14199, 14199, 14205, 14205, 14205,
                    14211, 14217, 14223, 14229, 14232, 14232, 14238, 14238, 14265, 14265,
                    14265, 14292, 14292, 14319, 14319, 14346, 14346, 14373, 14373, 14400,
                    14400, 14427, 14427, 14454, 14481, 14508, 14535, 14538, 14565, 14568,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    9, 16777314, 149, 16777407, 1654, 16777314, 3864, 16777349, 3866,
                    33620102, 4266, 16777368, 4483, 16777349, 4485, 16777377, 4487,
                    16777377, 4513, 16777377,
                ];
                let mut shift_term_fold_cursor = 0usize;
                let num_rules = 202usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 838usize;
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
                debug_assert_eq!(shift_term_fold_cursor, SHIFT_TERM_FOLDS.len());
                static CHAIN_STATE_META: &[u16] = &[
                    265, 266, 3, 553, 554, 2, 571, 572, 2, 624, 625, 2, 628, 629, 2, 640,
                    641, 3, 680, 681, 5, 684, 685, 2, 690, 691, 2, 734, 735, 2, 792, 793,
                    2, 803, 804, 2,
                ];
                static CHAIN_STEPS: &[u16] = &[
                    59, 18, 32823, 20, 32823, 32823, 23, 2, 32823, 32823, 58, 65, 32824,
                    63, 27, 32823, 9, 32823, 58, 32823, 58, 32823, 66, 32823, 36, 32823,
                    60, 32823, 60,
                ];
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
                static TERM_RANK_OFFSETS: [u16; 838usize] = [
                    0u16, 87u16, 174u16, 261u16, 348u16, 435u16, 522u16, 348u16, 609u16,
                    609u16, 609u16, 696u16, 348u16, 783u16, 783u16, 870u16, 435u16,
                    435u16, 435u16, 435u16, 435u16, 348u16, 957u16, 1044u16, 348u16,
                    1044u16, 1131u16, 348u16, 348u16, 1044u16, 1218u16, 1305u16, 870u16,
                    348u16, 1044u16, 348u16, 1044u16, 348u16, 870u16, 435u16, 1392u16,
                    1479u16, 348u16, 1479u16, 1566u16, 348u16, 1566u16, 1653u16, 348u16,
                    1566u16, 348u16, 1566u16, 348u16, 1566u16, 348u16, 1566u16, 348u16,
                    870u16, 348u16, 870u16, 348u16, 1566u16, 348u16, 1566u16, 348u16,
                    1566u16, 348u16, 1566u16, 348u16, 1566u16, 348u16, 1566u16, 1740u16,
                    435u16, 348u16, 435u16, 348u16, 1044u16, 348u16, 1044u16, 348u16,
                    1044u16, 348u16, 1044u16, 348u16, 1044u16, 348u16, 1044u16, 1827u16,
                    348u16, 1827u16, 1653u16, 1740u16, 870u16, 348u16, 1827u16, 348u16,
                    1827u16, 348u16, 1827u16, 348u16, 1827u16, 348u16, 1827u16, 348u16,
                    1827u16, 348u16, 1827u16, 348u16, 1827u16, 348u16, 1827u16, 435u16,
                    1914u16, 435u16, 2001u16, 348u16, 1479u16, 348u16, 1479u16, 348u16,
                    1479u16, 348u16, 1479u16, 348u16, 1479u16, 348u16, 1479u16, 348u16,
                    1479u16, 348u16, 1479u16, 348u16, 1479u16, 348u16, 1479u16, 2088u16,
                    435u16, 870u16, 2175u16, 348u16, 2175u16, 348u16, 2175u16, 348u16,
                    2175u16, 348u16, 2175u16, 348u16, 2175u16, 348u16, 2175u16, 348u16,
                    2175u16, 348u16, 2175u16, 348u16, 2175u16, 348u16, 2175u16, 2262u16,
                    348u16, 2262u16, 348u16, 2262u16, 348u16, 2262u16, 348u16, 2262u16,
                    348u16, 2262u16, 348u16, 2262u16, 348u16, 2262u16, 348u16, 2262u16,
                    348u16, 2262u16, 348u16, 2262u16, 348u16, 2349u16, 348u16, 2349u16,
                    348u16, 2349u16, 348u16, 2349u16, 348u16, 2349u16, 348u16, 2349u16,
                    348u16, 2349u16, 348u16, 2349u16, 348u16, 2349u16, 348u16, 2349u16,
                    348u16, 2349u16, 2436u16, 2436u16, 2523u16, 1914u16, 2610u16, 348u16,
                    2523u16, 348u16, 2523u16, 348u16, 2523u16, 348u16, 2523u16, 348u16,
                    2523u16, 348u16, 2523u16, 348u16, 2523u16, 348u16, 2523u16, 348u16,
                    2523u16, 348u16, 2523u16, 2610u16, 2436u16, 2697u16, 261u16, 2436u16,
                    2784u16, 2871u16, 2958u16, 3045u16, 3132u16, 174u16, 261u16, 3219u16,
                    348u16, 3219u16, 348u16, 3219u16, 348u16, 3219u16, 348u16, 3219u16,
                    348u16, 3219u16, 348u16, 3219u16, 348u16, 3219u16, 348u16, 3219u16,
                    348u16, 3219u16, 348u16, 3219u16, 3306u16, 261u16, 3393u16, 2871u16,
                    3480u16, 3045u16, 3567u16, 2871u16, 3654u16, 2871u16, 3741u16,
                    2871u16, 3654u16, 2871u16, 3741u16, 2871u16, 3654u16, 2871u16,
                    3828u16, 2871u16, 3915u16, 348u16, 4002u16, 348u16, 4002u16, 348u16,
                    4002u16, 348u16, 4002u16, 348u16, 4002u16, 348u16, 4002u16, 348u16,
                    4002u16, 348u16, 4002u16, 348u16, 4002u16, 348u16, 4002u16, 348u16,
                    4002u16, 3567u16, 3828u16, 4089u16, 4089u16, 4176u16, 348u16,
                    4263u16, 348u16, 4263u16, 348u16, 4263u16, 348u16, 4263u16, 348u16,
                    4263u16, 348u16, 4263u16, 348u16, 4263u16, 348u16, 4263u16, 348u16,
                    4263u16, 348u16, 4263u16, 348u16, 4263u16, 4350u16, 4437u16, 4524u16,
                    348u16, 4611u16, 348u16, 4611u16, 348u16, 4611u16, 348u16, 4611u16,
                    348u16, 4611u16, 348u16, 4611u16, 348u16, 4611u16, 348u16, 4611u16,
                    348u16, 4611u16, 348u16, 4611u16, 348u16, 4611u16, 4698u16, 348u16,
                    4611u16, 4785u16, 4785u16, 4872u16, 348u16, 4959u16, 348u16, 4959u16,
                    348u16, 4959u16, 348u16, 4959u16, 348u16, 4959u16, 348u16, 4959u16,
                    348u16, 4959u16, 348u16, 4959u16, 348u16, 4959u16, 348u16, 4959u16,
                    348u16, 4959u16, 5046u16, 5133u16, 4524u16, 348u16, 5220u16, 5307u16,
                    5220u16, 5220u16, 348u16, 5307u16, 348u16, 5307u16, 348u16, 5307u16,
                    348u16, 5307u16, 348u16, 5307u16, 348u16, 5307u16, 348u16, 5307u16,
                    348u16, 5307u16, 348u16, 5307u16, 348u16, 5307u16, 5220u16, 5220u16,
                    5394u16, 348u16, 5220u16, 5481u16, 5481u16, 5481u16, 5568u16,
                    5655u16, 5568u16, 5742u16, 5742u16, 5742u16, 5742u16, 5742u16,
                    5829u16, 2871u16, 3915u16, 348u16, 5916u16, 348u16, 5916u16, 348u16,
                    5916u16, 348u16, 5916u16, 348u16, 5916u16, 348u16, 5916u16, 348u16,
                    5916u16, 348u16, 5916u16, 348u16, 5916u16, 348u16, 5916u16, 348u16,
                    5916u16, 5829u16, 6003u16, 348u16, 6090u16, 348u16, 6090u16, 348u16,
                    6090u16, 348u16, 6090u16, 348u16, 6090u16, 348u16, 6090u16, 348u16,
                    6090u16, 348u16, 6090u16, 348u16, 6090u16, 348u16, 6090u16, 348u16,
                    6090u16, 6177u16, 4524u16, 348u16, 6264u16, 348u16, 6264u16, 348u16,
                    6264u16, 348u16, 6264u16, 348u16, 6264u16, 348u16, 6264u16, 348u16,
                    6264u16, 348u16, 6264u16, 348u16, 6264u16, 348u16, 6264u16, 348u16,
                    6264u16, 6351u16, 348u16, 6264u16, 6438u16, 348u16, 6525u16, 348u16,
                    6525u16, 348u16, 6525u16, 348u16, 6525u16, 348u16, 6525u16, 348u16,
                    6525u16, 348u16, 6525u16, 348u16, 6525u16, 348u16, 6525u16, 348u16,
                    6525u16, 348u16, 6525u16, 6612u16, 4524u16, 348u16, 6699u16, 348u16,
                    6699u16, 348u16, 6699u16, 348u16, 6699u16, 348u16, 6699u16, 348u16,
                    6699u16, 348u16, 6699u16, 348u16, 6699u16, 348u16, 6699u16, 348u16,
                    6699u16, 348u16, 6699u16, 6786u16, 348u16, 3480u16, 6873u16, 1914u16,
                    1653u16, 1914u16, 1740u16, 6960u16, 6960u16, 6960u16, 1131u16,
                    348u16, 1740u16, 7047u16, 7047u16, 7047u16, 1131u16, 7047u16,
                    7134u16, 3480u16, 1914u16, 7221u16, 348u16, 7308u16, 348u16, 7308u16,
                    348u16, 7308u16, 348u16, 7308u16, 348u16, 7308u16, 348u16, 7308u16,
                    348u16, 7308u16, 348u16, 7308u16, 348u16, 7308u16, 348u16, 7308u16,
                    348u16, 7308u16, 7395u16, 7395u16, 1914u16, 7395u16, 7482u16, 348u16,
                    7569u16, 348u16, 7569u16, 348u16, 7569u16, 348u16, 7569u16, 348u16,
                    7569u16, 348u16, 7569u16, 348u16, 7569u16, 348u16, 7569u16, 348u16,
                    7569u16, 348u16, 7569u16, 348u16, 7569u16, 7134u16, 3480u16, 7482u16,
                    7134u16, 7656u16, 3480u16, 1914u16, 7743u16, 7830u16, 7743u16,
                    7743u16, 1653u16, 1653u16, 7743u16, 1653u16, 1740u16, 7830u16,
                    3480u16, 7830u16, 7917u16, 7917u16, 8004u16, 7917u16, 1305u16,
                    7917u16, 348u16, 8091u16, 348u16, 8091u16, 348u16, 8091u16, 348u16,
                    8091u16, 348u16, 8091u16, 348u16, 8091u16, 348u16, 8091u16, 348u16,
                    8091u16, 348u16, 8091u16, 348u16, 8091u16, 348u16, 8091u16, 7917u16,
                    7917u16, 7917u16, 1653u16, 1653u16, 1653u16, 1914u16, 1653u16,
                    1740u16, 7134u16, 3480u16, 1914u16, 1740u16, 7134u16, 3480u16,
                    8178u16, 1653u16, 1653u16, 8265u16, 1653u16, 3480u16, 7743u16,
                    1653u16, 1740u16, 8352u16, 7743u16, 8439u16, 8439u16, 8439u16,
                    8526u16, 8265u16, 1914u16, 8613u16, 7743u16, 7221u16, 7221u16,
                    7221u16, 348u16, 7569u16, 8526u16, 348u16, 8700u16, 348u16, 8700u16,
                    348u16, 8700u16, 348u16, 8700u16, 348u16, 8700u16, 348u16, 8700u16,
                    348u16, 8700u16, 348u16, 8700u16, 348u16, 8700u16, 348u16, 8700u16,
                    348u16, 8700u16, 348u16, 8700u16, 3480u16, 348u16, 8700u16, 8526u16,
                    8787u16, 7569u16, 7134u16, 8526u16, 348u16, 8700u16, 8874u16,
                    8961u16, 8961u16, 9048u16, 8961u16, 348u16, 9135u16, 348u16, 9135u16,
                    348u16, 9135u16, 348u16, 9135u16, 348u16, 9135u16, 348u16, 9135u16,
                    348u16, 9135u16, 348u16, 9135u16, 348u16, 9135u16, 348u16, 9135u16,
                    348u16, 9135u16, 8874u16, 8961u16, 9048u16, 8874u16, 9048u16,
                    9222u16, 8526u16, 8526u16, 7569u16, 8526u16, 8526u16, 8526u16,
                    9222u16, 9309u16, 8526u16, 9396u16, 8439u16, 8526u16, 8526u16,
                    8526u16, 9483u16, 3480u16, 9570u16, 9657u16, 7743u16, 9048u16,
                    9048u16, 9048u16, 1914u16, 9048u16, 9222u16, 9483u16, 3480u16,
                    1914u16, 9744u16, 7743u16, 1740u16, 9048u16, 9048u16, 9048u16,
                    9048u16, 9048u16, 1914u16, 9048u16, 9222u16, 9483u16, 9831u16,
                    3480u16, 9483u16, 7134u16, 9483u16, 7134u16, 9483u16, 7134u16,
                    9483u16, 7134u16, 9483u16, 7134u16, 9483u16, 7134u16, 9483u16,
                    9483u16, 9483u16, 9483u16, 9483u16, 9483u16, 9831u16,
                ];
                static TERM_RANKS: [u8; 9918usize] = *b"\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\x05\x06\x07\x08\t\xFF\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\x07\x08\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\x07\x08\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\x05\xFF\xFF\x06\xFF\x07\x08\t\n\x0B\xFF\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\r\x0E\xFF\x0F\xFF\x10\x11\x12\x13\x14\xFF\x15\x16\x17\x18\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x19\x1A\x1B\x1C\x1D\x1E\x1F \xFF!\xFF\xFF\xFF\"#$%&'()*+,\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\x05\xFF\xFF\x06\xFF\x07\x08\t\n\x0B\xFF\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\r\x0E\xFF\x0F\xFF\x10\x11\x12\x13\x14\xFF\x15\x16\x17\x18\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x19\x1A\x1B\xFF\x1C\x1D\x1E\xFF\xFF\xFF\xFF\xFF\x1F !\"#$%&'()\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\x07\x08\xFF\xFF\xFF\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\x07\x08\t\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\x05\xFF\xFF\xFF\xFF\xFF\xFF\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\x04\xFF\x05\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\x11\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\x07\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\x0C\xFF\xFF\xFF\xFF\xFF\r\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\x05\xFF\x06\x07\xFF\x08\t\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\xFF\xFF\x0C\r\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\x05\x06\xFF\x07\x08\xFF\xFF\t\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\xFF\xFF\xFF\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\x05\x06\xFF\x07\x08\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0B\xFF\xFF\xFF\xFF\x0C\xFF\xFF\xFF\xFF\xFF\xFF\r\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\xFF\x05\xFF\x06\x07\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\xFF\x05\xFF\x06\x07\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\xFF\x05\xFF\x06\x07\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\r\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\x18\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\x03\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\x03\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\x03\x04\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\x11\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\xFF\x05\xFF\x06\x07\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\x04\xFF\xFF\x05\xFF\x06\x07\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\r\xFF\xFF\xFF\xFF\xFF\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\x18\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\x02\x03\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\x01\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\x03\x04\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x06\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\x11\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x07\x08\xFF\xFF\xFF\xFF\xFF\t\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\x03\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\xFF\xFF\xFF\xFF\xFF\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\x11\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\x02\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\x05\x06\xFF\xFF\x07\x08\xFF\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\x02\xFF\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\x02\xFF\x03\x04\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\t\xFF\xFF\xFF\xFF\xFF\xFF\n\x0B\x0C\r\x0E\x0F\x10\x11\x12\x13\x14\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\xFF\x04\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\xFF\xFF\x0F\x10\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x03\x04\x05\x06\x07\x08\xFF\xFF\xFF\t\xFF\xFF\n\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\x02\x03\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x04\xFF\xFF\x05\xFF\xFF\xFF\xFF\xFF\xFF\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\x10\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\xFF\xFF\xFF\x05\x06\xFF\xFF\xFF\xFF\xFF\x07\xFF\xFF\x08\xFF\t\n\x0B\x0C\xFF\r\x0E\x0F\x10\x11\x12\x13\x14\x15\x16\x17\xFF\xFF\x18\x19\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x1A\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\x01\xFF\xFF\xFF\xFF\xFF\x02\xFF\xFF\x03\xFF\xFF\xFF\xFF\x04\xFF\x05\x06\x07\x08\t\n\x0B\x0C\r\x0E\x0F\xFF\xFF\x10\x11\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\x02\xFF\x03\x04\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x05\x06\x07\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\x08\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\x01\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF\xFF\x01\xFF\xFF\x02\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\xFF\0\xFF";
                Tables::from(::rusty_lr::parser::table::IntermediateTables {
                        state_rows,
                        rules,
                    })
                    .with_terminal_ranks(&TERM_RANK_OFFSETS, &TERM_RANKS)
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
        