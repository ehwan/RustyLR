
// ================================User Codes Begin================================
use crate::tokens::DslToken;

// =================================User Codes End=================================
/*
====================================Grammar=====================================

# of terminal classes: 84
# of states: 781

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
97: kw_distinct? -> kw_distinct
98: kw_distinct? -> 
99: $sep(ProjItem, comma, +) -> ProjItem
100: $sep(ProjItem, comma, +) -> $sep(ProjItem, comma, +) comma ProjItem
101: FromClause? -> FromClause
102: FromClause? -> 
103: WhereClause? -> WhereClause
104: WhereClause? -> 
105: GroupClause? -> GroupClause
106: GroupClause? -> 
107: HavingClause? -> HavingClause
108: HavingClause? -> 
109: OrderClause? -> OrderClause
110: OrderClause? -> 
111: LimitClause? -> LimitClause
112: LimitClause? -> 
113: (kw_as, ident) -> kw_as ident
114: (kw_as, ident)? -> (kw_as, ident)
115: (kw_as, ident)? -> 
116: JoinClause+ -> JoinClause
117: JoinClause+ -> JoinClause+ JoinClause
118: JoinClause* -> JoinClause+
119: JoinClause* -> 
120: $sep(Expr, comma, +) -> Expr
121: $sep(Expr, comma, +) -> $sep(Expr, comma, +) comma Expr
122: $sep(OrderItem, comma, +) -> OrderItem
123: $sep(OrderItem, comma, +) -> $sep(OrderItem, comma, +) comma OrderItem
124: OrderDir? -> OrderDir
125: OrderDir? -> 
126: (kw_offset, int_lit) -> kw_offset int_lit
127: (kw_offset, int_lit)? -> (kw_offset, int_lit)
128: (kw_offset, int_lit)? -> 
129: $sep(ident, comma, +) -> ident
130: $sep(ident, comma, +) -> $sep(ident, comma, +) comma ident
131: (lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
132: (lparen, $sep(ident, comma, +), rparen)? -> (lparen, $sep(ident, comma, +), rparen)
133: (lparen, $sep(ident, comma, +), rparen)? -> 
134: $sep(ValueRow, comma, +) -> ValueRow
135: $sep(ValueRow, comma, +) -> $sep(ValueRow, comma, +) comma ValueRow
136: $sep(AssignItem, comma, +) -> AssignItem
137: $sep(AssignItem, comma, +) -> $sep(AssignItem, comma, +) comma AssignItem
138: $sep(ColDef, comma, +) -> ColDef
139: $sep(ColDef, comma, +) -> $sep(ColDef, comma, +) comma ColDef
140: ColConstraint+ -> ColConstraint
141: ColConstraint+ -> ColConstraint+ ColConstraint
142: ColConstraint* -> ColConstraint+
143: ColConstraint* -> 
144: kw_unique? -> kw_unique
145: kw_unique? -> 
146: $sep(FnParam, comma, +) -> FnParam
147: $sep(FnParam, comma, +) -> $sep(FnParam, comma, +) comma FnParam
148: $sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
149: $sep(FnParam, comma, *) -> 
150: (arrow, TypeExpr) -> arrow TypeExpr
151: (arrow, TypeExpr)? -> (arrow, TypeExpr)
152: (arrow, TypeExpr)? -> 
153: kw_mut? -> kw_mut
154: kw_mut? -> 
155: $sep(StructField, comma, +) -> StructField
156: $sep(StructField, comma, +) -> $sep(StructField, comma, +) comma StructField
157: $sep(StructField, comma, *) -> $sep(StructField, comma, +)
158: $sep(StructField, comma, *) -> 
159: $sep(EnumVariant, comma, +) -> EnumVariant
160: $sep(EnumVariant, comma, +) -> $sep(EnumVariant, comma, +) comma EnumVariant
161: $sep(TypeExpr, comma, +) -> TypeExpr
162: $sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
163: (lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
164: (lparen, $sep(TypeExpr, comma, +), rparen)? -> (lparen, $sep(TypeExpr, comma, +), rparen)
165: (lparen, $sep(TypeExpr, comma, +), rparen)? -> 
166: Stmt+ -> Stmt
167: Stmt+ -> Stmt+ Stmt
168: Stmt* -> Stmt+
169: Stmt* -> 
170: (colon, TypeExpr) -> colon TypeExpr
171: (colon, TypeExpr)? -> (colon, TypeExpr)
172: (colon, TypeExpr)? -> 
173: (kw_else, Block) -> kw_else Block
174: (kw_else, Block)? -> (kw_else, Block)
175: (kw_else, Block)? -> 
176: $sep(MatchArm, comma, +) -> MatchArm
177: $sep(MatchArm, comma, +) -> $sep(MatchArm, comma, +) comma MatchArm
178: Expr? -> Expr
179: Expr? -> 
180: kw_not? -> kw_not
181: kw_not? -> 
182: WhenBranch+ -> WhenBranch
183: WhenBranch+ -> WhenBranch+ WhenBranch
184: (kw_else, Expr) -> kw_else Expr
185: (kw_else, Expr)? -> (kw_else, Expr)
186: (kw_else, Expr)? -> 
187: $sep(Expr, comma, *) -> $sep(Expr, comma, +)
188: $sep(Expr, comma, *) -> 
189: Augmented -> VirtualStart(0) Script eof

*/
// =============================Generated Codes Begin==============================
#[allow(non_camel_case_types, dead_code)]
pub type ScriptContext = ::rusty_lr::parser::deterministic::Context<
    Parser,
    Data,
    ScriptExtracter,
    u16,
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
pub type ParseError = ::rusty_lr::parser::deterministic::ParseError<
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
    _TopItemPlus39,
    _kw_distinctQuestion40,
    _ProjItemSepPlus41,
    _FromClauseQuestion42,
    _WhereClauseQuestion43,
    _GroupClauseQuestion44,
    _HavingClauseQuestion45,
    _OrderClauseQuestion46,
    _LimitClauseQuestion47,
    _Group48,
    __Group48Question49,
    _JoinClausePlus50,
    _JoinClauseStar51,
    _ExprSepPlus52,
    _OrderItemSepPlus53,
    _OrderDirQuestion54,
    _Group55,
    __Group55Question56,
    _identSepPlus57,
    _Group58,
    __Group58Question59,
    _ValueRowSepPlus60,
    _AssignItemSepPlus61,
    _ColDefSepPlus62,
    _ColConstraintPlus63,
    _ColConstraintStar64,
    _kw_uniqueQuestion65,
    _FnParamSepPlus66,
    _FnParamSepStar67,
    _Group68,
    __Group68Question69,
    _kw_mutQuestion70,
    _StructFieldSepPlus71,
    _StructFieldSepStar72,
    _EnumVariantSepPlus73,
    _TypeExprSepPlus74,
    _Group75,
    __Group75Question76,
    _StmtPlus77,
    _StmtStar78,
    _Group79,
    __Group79Question80,
    _Group81,
    __Group81Question82,
    _MatchArmSepPlus83,
    _ExprQuestion84,
    _kw_notQuestion85,
    _WhenBranchPlus86,
    _Group87,
    __Group87Question88,
    _ExprSepStar89,
    Augmented,
}
impl NonTerminals {
    #[inline]
    pub fn from_usize(value: usize) -> Self {
        debug_assert!(
            value < 91usize, "Non-terminal index {} is out of bounds (max {})", value,
            91usize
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
            NonTerminals::_TopItemPlus39 => "TopItem+",
            NonTerminals::_kw_distinctQuestion40 => "kw_distinct?",
            NonTerminals::_ProjItemSepPlus41 => "$sep(ProjItem, comma, +)",
            NonTerminals::_FromClauseQuestion42 => "FromClause?",
            NonTerminals::_WhereClauseQuestion43 => "WhereClause?",
            NonTerminals::_GroupClauseQuestion44 => "GroupClause?",
            NonTerminals::_HavingClauseQuestion45 => "HavingClause?",
            NonTerminals::_OrderClauseQuestion46 => "OrderClause?",
            NonTerminals::_LimitClauseQuestion47 => "LimitClause?",
            NonTerminals::_Group48 => "(kw_as, ident)",
            NonTerminals::__Group48Question49 => "(kw_as, ident)?",
            NonTerminals::_JoinClausePlus50 => "JoinClause+",
            NonTerminals::_JoinClauseStar51 => "JoinClause*",
            NonTerminals::_ExprSepPlus52 => "$sep(Expr, comma, +)",
            NonTerminals::_OrderItemSepPlus53 => "$sep(OrderItem, comma, +)",
            NonTerminals::_OrderDirQuestion54 => "OrderDir?",
            NonTerminals::_Group55 => "(kw_offset, int_lit)",
            NonTerminals::__Group55Question56 => "(kw_offset, int_lit)?",
            NonTerminals::_identSepPlus57 => "$sep(ident, comma, +)",
            NonTerminals::_Group58 => "(lparen, $sep(ident, comma, +), rparen)",
            NonTerminals::__Group58Question59 => {
                "(lparen, $sep(ident, comma, +), rparen)?"
            }
            NonTerminals::_ValueRowSepPlus60 => "$sep(ValueRow, comma, +)",
            NonTerminals::_AssignItemSepPlus61 => "$sep(AssignItem, comma, +)",
            NonTerminals::_ColDefSepPlus62 => "$sep(ColDef, comma, +)",
            NonTerminals::_ColConstraintPlus63 => "ColConstraint+",
            NonTerminals::_ColConstraintStar64 => "ColConstraint*",
            NonTerminals::_kw_uniqueQuestion65 => "kw_unique?",
            NonTerminals::_FnParamSepPlus66 => "$sep(FnParam, comma, +)",
            NonTerminals::_FnParamSepStar67 => "$sep(FnParam, comma, *)",
            NonTerminals::_Group68 => "(arrow, TypeExpr)",
            NonTerminals::__Group68Question69 => "(arrow, TypeExpr)?",
            NonTerminals::_kw_mutQuestion70 => "kw_mut?",
            NonTerminals::_StructFieldSepPlus71 => "$sep(StructField, comma, +)",
            NonTerminals::_StructFieldSepStar72 => "$sep(StructField, comma, *)",
            NonTerminals::_EnumVariantSepPlus73 => "$sep(EnumVariant, comma, +)",
            NonTerminals::_TypeExprSepPlus74 => "$sep(TypeExpr, comma, +)",
            NonTerminals::_Group75 => "(lparen, $sep(TypeExpr, comma, +), rparen)",
            NonTerminals::__Group75Question76 => {
                "(lparen, $sep(TypeExpr, comma, +), rparen)?"
            }
            NonTerminals::_StmtPlus77 => "Stmt+",
            NonTerminals::_StmtStar78 => "Stmt*",
            NonTerminals::_Group79 => "(colon, TypeExpr)",
            NonTerminals::__Group79Question80 => "(colon, TypeExpr)?",
            NonTerminals::_Group81 => "(kw_else, Block)",
            NonTerminals::__Group81Question82 => "(kw_else, Block)?",
            NonTerminals::_MatchArmSepPlus83 => "$sep(MatchArm, comma, +)",
            NonTerminals::_ExprQuestion84 => "Expr?",
            NonTerminals::_kw_notQuestion85 => "kw_not?",
            NonTerminals::_WhenBranchPlus86 => "WhenBranch+",
            NonTerminals::_Group87 => "(kw_else, Expr)",
            NonTerminals::__Group87Question88 => "(kw_else, Expr)?",
            NonTerminals::_ExprSepStar89 => "$sep(Expr, comma, *)",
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
            NonTerminals::_TopItemPlus39 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_kw_distinctQuestion40 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ProjItemSepPlus41 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_FromClauseQuestion42 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhereClauseQuestion43 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_GroupClauseQuestion44 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_HavingClauseQuestion45 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_OrderClauseQuestion46 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_LimitClauseQuestion47 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group48 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group48Question49 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_JoinClausePlus50 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_JoinClauseStar51 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_ExprSepPlus52 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OrderItemSepPlus53 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_OrderDirQuestion54 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group55 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group55Question56 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_identSepPlus57 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group58 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group58Question59 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ValueRowSepPlus60 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_AssignItemSepPlus61 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColDefSepPlus62 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColConstraintPlus63 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ColConstraintStar64 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_kw_uniqueQuestion65 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_FnParamSepPlus66 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_FnParamSepStar67 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group68 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group68Question69 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_mutQuestion70 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StructFieldSepPlus71 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StructFieldSepStar72 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_EnumVariantSepPlus73 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_TypeExprSepPlus74 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group75 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group75Question76 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_StmtPlus77 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_StmtStar78 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Star)
            }
            NonTerminals::_Group79 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group79Question80 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_Group81 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group81Question82 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_MatchArmSepPlus83 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_ExprQuestion84 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_kw_notQuestion85 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_WhenBranchPlus86 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::PlusLeft)
            }
            NonTerminals::_Group87 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Group)
            }
            NonTerminals::__Group87Question88 => {
                Some(::rusty_lr::parser::nonterminal::NonTerminalType::Optional)
            }
            NonTerminals::_ExprSepStar89 => {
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
        shift: &mut bool,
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
    ///kw_distinct? ->
    #[inline]
    fn reduce__kw_distinctQuestion40_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///FromClause? ->
    #[inline]
    fn reduce__FromClauseQuestion42_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///WhereClause? ->
    #[inline]
    fn reduce__WhereClauseQuestion43_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///GroupClause? ->
    #[inline]
    fn reduce__GroupClauseQuestion44_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///HavingClause? ->
    #[inline]
    fn reduce__HavingClauseQuestion45_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///OrderClause? ->
    #[inline]
    fn reduce__OrderClauseQuestion46_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///LimitClause? ->
    #[inline]
    fn reduce__LimitClauseQuestion47_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__Group48_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(kw_as, ident)? ->
    #[inline]
    fn reduce___Group48Question49_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///JoinClause* -> JoinClause+
    #[inline]
    fn reduce__JoinClauseStar51_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__JoinClauseStar51_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ExprSepPlus52_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ExprSepPlus52_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///OrderDir? ->
    #[inline]
    fn reduce__OrderDirQuestion54_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__Group55_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(kw_offset, int_lit)? ->
    #[inline]
    fn reduce___Group55Question56_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///$sep(ident, comma, +) -> $sep(ident, comma, +) comma ident
    #[inline]
    fn reduce__identSepPlus57_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
                Data::__variant5(_)))
            );
        }
        if !<Self as ::rusty_lr::parser::semantic_value::SemanticValue>::ELIDE_NOOP_LOCATION_STACK {
            __location_stack.truncate(__location_stack.len() - 3);
        }
        let mut __token1 = match __data_stack.pop().unwrap() {
            Data::__terminals(val) => val,
            _ => unreachable!(),
        };
        __data_stack.pop();
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant5(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant5(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(ident, comma, +), rparen) -> lparen $sep(ident, comma, +) rparen
    #[inline]
    fn reduce__Group58_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(lparen, $sep(ident, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group58Question59_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///ColConstraint* -> ColConstraint+
    #[inline]
    fn reduce__ColConstraintStar64_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ColConstraintStar64_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__kw_uniqueQuestion65_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///$sep(FnParam, comma, *) -> $sep(FnParam, comma, +)
    #[inline]
    fn reduce__FnParamSepStar67_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__FnParamSepStar67_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__Group68_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(arrow, TypeExpr)? ->
    #[inline]
    fn reduce___Group68Question69_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__kw_mutQuestion70_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///$sep(StructField, comma, *) -> $sep(StructField, comma, +)
    #[inline]
    fn reduce__StructFieldSepStar72_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__StructFieldSepStar72_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///$sep(TypeExpr, comma, +) -> $sep(TypeExpr, comma, +) comma TypeExpr
    #[inline]
    fn reduce__TypeExprSepPlus74_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        let mut __token0 = match __data_stack.pop().unwrap() {
            Data::__variant2(val) => val,
            _ => unreachable!(),
        };
        let __res = {
            __token0.push(__token1);
            __token0
        };
        if __push_data {
            __data_stack.push(Self::__variant2(__res));
        } else {
            __data_stack.push(Self::Empty);
        }
        Ok(())
    }
    ///(lparen, $sep(TypeExpr, comma, +), rparen) -> lparen $sep(TypeExpr, comma, +) rparen
    #[inline]
    fn reduce__Group75_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(lparen, $sep(TypeExpr, comma, +), rparen)? ->
    #[inline]
    fn reduce___Group75Question76_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///Stmt* -> Stmt+
    #[inline]
    fn reduce__StmtStar78_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__StmtStar78_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__Group79_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(colon, TypeExpr)? ->
    #[inline]
    fn reduce___Group79Question80_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__Group81_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(kw_else, Block)? ->
    #[inline]
    fn reduce___Group81Question82_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///Expr? -> Expr
    #[inline]
    fn reduce__ExprQuestion84_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ExprQuestion84_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__kw_notQuestion85_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(kw_else, Expr) -> kw_else Expr
    #[inline]
    fn reduce__Group87_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    ///(kw_else, Expr)? ->
    #[inline]
    fn reduce___Group87Question88_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ExprSepStar89_0(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
    fn reduce__ExprSepStar89_1(
        __data_stack: &mut Vec<Self>,
        __location_stack: &mut Vec<::rusty_lr::DefaultLocation>,
        __push_data: bool,
        shift: &mut bool,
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
        shift: &mut bool,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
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
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            98usize => {
                Self::reduce__kw_distinctQuestion40_1(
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
                Self::reduce__FromClauseQuestion42_1(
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
                Self::reduce__WhereClauseQuestion43_1(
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
                Self::reduce__GroupClauseQuestion44_1(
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
                Self::reduce__HavingClauseQuestion45_1(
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
                Self::reduce__OrderClauseQuestion46_1(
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
                Self::reduce__LimitClauseQuestion47_1(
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
                Self::reduce__Group48_0(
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
                Self::reduce___Group48Question49_1(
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
                Self::reduce__JoinClauseStar51_0(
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
                Self::reduce__JoinClauseStar51_1(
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
                Self::reduce__ExprSepPlus52_0(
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
                Self::reduce__ExprSepPlus52_1(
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
                Self::reduce__OrderDirQuestion54_1(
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
                Self::reduce__Group55_0(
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
                Self::reduce___Group55Question56_1(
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
                Self::reduce__identSepPlus57_1(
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
                Self::reduce__Group58_0(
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
                Self::reduce___Group58Question59_1(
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
                Self::reduce__ColConstraintStar64_0(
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
                Self::reduce__ColConstraintStar64_1(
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
                Self::reduce__kw_uniqueQuestion65_1(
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
                Self::reduce__FnParamSepStar67_0(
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
                Self::reduce__FnParamSepStar67_1(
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
                Self::reduce__Group68_0(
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
                Self::reduce___Group68Question69_1(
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
                Self::reduce__kw_mutQuestion70_1(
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
                Self::reduce__StructFieldSepStar72_0(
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
                Self::reduce__StructFieldSepStar72_1(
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
                Self::reduce__TypeExprSepPlus74_1(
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
            165usize => {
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
            168usize => {
                Self::reduce__StmtStar78_0(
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
                Self::reduce__StmtStar78_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
                    lookahead,
                    user_data,
                    location0,
                )
            }
            170usize => {
                Self::reduce__Group79_0(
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
                Self::reduce___Group79Question80_1(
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
                Self::reduce__Group81_0(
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
                Self::reduce___Group81Question82_1(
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
                Self::reduce__ExprQuestion84_0(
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
                Self::reduce__ExprQuestion84_1(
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
                Self::reduce__kw_notQuestion85_1(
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
                Self::reduce__Group87_0(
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
                Self::reduce___Group87Question88_1(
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
                Self::reduce__ExprSepStar89_0(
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
                Self::reduce__ExprSepStar89_1(
                    data_stack,
                    location_stack,
                    push_data,
                    shift,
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
            97usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            99usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            101usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            103usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            105usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            107usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            109usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            111usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            114usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            116usize => {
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
            124usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            127usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            129usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant5(__res));
            }
            132usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant5(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant6(__res));
            }
            134usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            136usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            138usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            140usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            144usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            146usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            151usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            153usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            155usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            159usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            161usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            164usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant2(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant7(__res));
            }
            166usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            171usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            174usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
            }
            176usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            180usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__terminals(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant3(__res));
            }
            182usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = vec![__elem];
                data_stack.push(Self::__variant2(__res));
            }
            185usize => {
                let __elem = match data_stack.pop().unwrap() {
                    Self::__variant1(val) => val,
                    _ => unreachable!(),
                };
                let __res = Some(__elem);
                data_stack.push(Self::__variant4(__res));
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
            100usize => {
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
            117usize => {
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
            135usize => {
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
            137usize => {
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
            139usize => {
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
            141usize => {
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
            147usize => {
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
            156usize => {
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
            160usize => {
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
            167usize => {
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
            183usize => {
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
    const HAS_CHAINS: bool = true;
    const HAS_FOLDS: bool = true;
    const HAS_EMPTY_LOOP_FOLDS: bool = false;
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
                    38, 38, 38, 39, 39, 40, 40, 41, 41, 42, 42, 43, 43, 44, 44, 45, 45,
                    46, 46, 47, 47, 48, 49, 49, 50, 50, 51, 51, 52, 52, 53, 53, 54, 54,
                    55, 56, 56, 57, 57, 58, 59, 59, 60, 60, 61, 61, 62, 62, 63, 63, 64,
                    64, 65, 65, 66, 66, 67, 67, 68, 69, 69, 70, 70, 71, 71, 72, 72, 73,
                    73, 74, 74, 75, 76, 76, 77, 77, 78, 78, 79, 80, 80, 81, 82, 82, 83,
                    83, 84, 84, 85, 85, 86, 86, 87, 88, 88, 89, 89, 90,
                ];
                static RULE_LENGTHS: &[u32] = &[
                    1, 2, 2, 2, 2, 2, 2, 1, 1, 1, 9, 1, 2, 3, 2, 5, 4, 1, 2, 2, 3, 2, 3,
                    2, 3, 2, 3, 2, 1, 1, 3, 6, 3, 5, 3, 4, 6, 3, 2, 2, 1, 2, 9, 7, 4, 5,
                    3, 5, 2, 1, 5, 3, 3, 7, 4, 3, 5, 5, 3, 2, 3, 1, 1, 3, 3, 3, 3, 3, 3,
                    3, 3, 3, 3, 3, 3, 3, 3, 2, 4, 5, 4, 1, 4, 3, 4, 4, 1, 1, 1, 1, 1, 1,
                    1, 3, 3, 1, 2, 1, 0, 1, 3, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 1, 0, 2, 1,
                    0, 1, 2, 1, 0, 1, 3, 1, 3, 1, 0, 2, 1, 0, 1, 3, 3, 1, 0, 1, 3, 1, 3,
                    1, 3, 1, 2, 1, 0, 1, 0, 1, 3, 1, 0, 2, 1, 0, 1, 0, 1, 3, 1, 0, 1, 3,
                    1, 3, 3, 1, 0, 1, 2, 1, 0, 2, 1, 0, 2, 1, 0, 1, 3, 1, 0, 1, 0, 1, 2,
                    2, 1, 0, 1, 0, 3,
                ];
                static SHIFT_TERM_DATA: &[u32] = &[
                    2147516502, 65536, 17334291, 17793046, 19431448, 19529753, 21168171,
                    24379436, 24674349, 2147581953, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 6488143,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 229415, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 229415,
                    294953, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 360490, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 655394, 786467, 720932,
                    852005, 2326587, 950343, 2359368, 2490441, 2555978, 2621515, 2687052,
                    1015885, 2424910, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    720932, 852005, 950343, 2359368, 2490441, 2555978, 2621515, 2687052,
                    1015885, 2424910, 1081423, 1704016, 1769553, 753722, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 655394, 720932, 852005,
                    950343, 2359368, 2490441, 2555978, 2621515, 2687052, 1015885,
                    2424910, 1081423, 1704016, 1769553, 2148368415, 917536, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1015885, 2424910, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    1179706, 2293822, 3539011, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1245218, 3702819,
                    720932, 852005, 3768391, 3965000, 4030537, 4096074, 4161611, 4227148,
                    3833933, 3899470, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    720932, 852005, 3768391, 3965000, 4030537, 4096074, 4161611, 4227148,
                    3833933, 3899470, 1081423, 1704016, 1769553, 1343522, 1507363,
                    720932, 852005, 1572935, 1900616, 1966153, 2031690, 2097227, 2162764,
                    1638477, 1835086, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    720932, 852005, 1572935, 1900616, 1966153, 2031690, 2097227, 2162764,
                    1638477, 1835086, 1081423, 1704016, 1769553, 1441856, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 1343522, 1507363, 720932, 852005, 1572935, 1900616, 1966153,
                    2031690, 2097227, 2162764, 1638477, 1835086, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1343522, 720932, 852005,
                    1572935, 1900616, 1966153, 2031690, 2097227, 2162764, 1638477,
                    1835086, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1638477,
                    1835086, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1638477, 1835086, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1638477, 1835086, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1638477, 1835086, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1638477, 1835086, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 1638477, 1835086, 1081423, 1704016, 1769553, 2261051,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1015885, 2424910,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1015885, 2424910, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1015885, 2424910, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1015885, 2424910, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1015885, 2424910, 1081423,
                    1704016, 1769553, 2785314, 3047459, 720932, 852005, 3506239, 2916423,
                    3113032, 3244105, 3309642, 3375179, 3440716, 2981965, 3178574,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    2916423, 3113032, 3244105, 3309642, 3375179, 3440716, 2981965,
                    3178574, 1081423, 1704016, 1769553, 2883643, 1441856, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 2981965, 3178574, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 2785314,
                    720932, 852005, 2916423, 3113032, 3244105, 3309642, 3375179, 3440716,
                    2981965, 3178574, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    2981965, 3178574, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 2981965, 3178574,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 2981965, 3178574,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 2981965, 3178574,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 2981965, 3178574,
                    1081423, 1704016, 1769553, 2151055415, 3637312, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 1245218, 3702819, 720932, 852005, 3768391, 3965000, 4030537,
                    4096074, 4161611, 4227148, 3833933, 3899470, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1245218, 720932, 852005,
                    3768391, 3965000, 4030537, 4096074, 4161611, 4227148, 3833933,
                    3899470, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 3833933,
                    3899470, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 3833933, 3899470, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 3833933, 3899470, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 3833933, 3899470, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 3833933, 3899470, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 3833933, 3899470, 1081423,
                    1704016, 1769553, 4325439, 4423714, 5013539, 720932, 852005, 4489287,
                    4685896, 4751433, 4816970, 4882507, 4948044, 4554829, 4620366,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    4489287, 4685896, 4751433, 4816970, 4882507, 4948044, 4554829,
                    4620366, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 4554829,
                    4620366, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 4554829, 4620366, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 4554829, 4620366, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 4554829, 4620366, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 4554829, 4620366, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 4554829, 4620366, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 4423714, 720932, 852005,
                    4489287, 4685896, 4751433, 4816970, 4882507, 4948044, 4554829,
                    4620366, 1081423, 1704016, 1769553, 5111842, 5701667, 720932, 852005,
                    5767208, 5177415, 5374024, 5439561, 5505098, 5570635, 5636172,
                    5242957, 5308494, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    720932, 852005, 5177415, 5374024, 5439561, 5505098, 5570635, 5636172,
                    5242957, 5308494, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    5242957, 5308494, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5242957, 5308494, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5242957, 5308494, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5242957, 5308494, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5242957, 5308494, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5242957, 5308494, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5111842, 720932, 852005,
                    5177415, 5374024, 5439561, 5505098, 5570635, 5636172, 5242957,
                    5308494, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 5832738,
                    6422563, 720932, 852005, 5898311, 6094920, 6160457, 6225994, 6291531,
                    6357068, 5963853, 6029390, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 720932, 852005, 5898311, 6094920, 6160457, 6225994, 6291531,
                    6357068, 5963853, 6029390, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 5963853, 6029390, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5963853, 6029390, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5963853, 6029390, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5963853, 6029390, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5963853, 6029390, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5963853, 6029390, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 5832738, 720932, 852005,
                    5898311, 6094920, 6160457, 6225994, 6291531, 6357068, 5963853,
                    6029390, 1081423, 1704016, 1769553, 6553618, 6619170, 7208995,
                    720932, 852005, 6684743, 6881352, 6946889, 7012426, 7077963, 7143500,
                    6750285, 6815822, 1081423, 1704016, 1769553, 2154070071, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 720932, 852005, 6684743, 6881352, 6946889, 7012426,
                    7077963, 7143500, 6750285, 6815822, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 6750285, 6815822, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6750285, 6815822, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6750285, 6815822, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6750285, 6815822, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6750285, 6815822, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6750285, 6815822, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 6619170, 720932, 852005, 6684743, 6881352, 6946889,
                    7012426, 7077963, 7143500, 6750285, 6815822, 1081423, 1704016,
                    1769553, 7340034, 14057536, 2154856503, 7438394, 6553618, 7471104,
                    2154987521, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 6488143, 6553618, 7569442,
                    8159267, 720932, 852005, 7635015, 7831624, 7897161, 7962698, 8028235,
                    8093772, 7700557, 7766094, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 720932, 852005, 7635015, 7831624, 7897161, 7962698, 8028235,
                    8093772, 7700557, 7766094, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 7700557, 7766094, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7700557, 7766094, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7700557, 7766094, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7700557, 7766094, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7700557, 7766094, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7700557, 7766094, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 7569442, 720932, 852005,
                    7635015, 7831624, 7897161, 7962698, 8028235, 8093772, 7700557,
                    7766094, 1081423, 1704016, 1769553, 8257538, 9601088, 2154856503,
                    7438394, 8388612, 8421381, 8486918, 8617991, 8454148, 8519684,
                    8552456, 8585220, 8650756, 8683528, 8716292, 2154856503, 7438394,
                    8814601, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 8880162, 9469987, 720932,
                    852005, 8945735, 9142344, 9207881, 9273418, 9338955, 9404492,
                    9011277, 9076814, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    720932, 852005, 8945735, 9142344, 9207881, 9273418, 9338955, 9404492,
                    9011277, 9076814, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    9011277, 9076814, 1081423, 1704016, 1769553, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9011277, 9076814, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9011277, 9076814, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9011277, 9076814, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9011277, 9076814, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9011277, 9076814, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 8880162, 720932, 852005,
                    8945735, 9142344, 9207881, 9273418, 9338955, 9404492, 9011277,
                    9076814, 1081423, 1704016, 1769553, 8388612, 8421381, 8486918,
                    8617991, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 6488143, 9666563, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 9732130, 10321955, 720932, 852005, 9797703, 9994312,
                    10059849, 10125386, 10190923, 10256460, 9863245, 9928782, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 720932, 852005, 9797703,
                    9994312, 10059849, 10125386, 10190923, 10256460, 9863245, 9928782,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 9863245, 9928782,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 9863245, 9928782, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9863245, 9928782, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9863245, 9928782, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9863245, 9928782, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9863245, 9928782, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 9732130, 720932, 852005,
                    9797703, 9994312, 10059849, 10125386, 10190923, 10256460, 9863245,
                    9928782, 1081423, 1704016, 1769553, 10420234, 10453003, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 10518562, 11108387, 720932, 852005, 10584135,
                    10780744, 10846281, 10911818, 10977355, 11042892, 10649677, 10715214,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    10584135, 10780744, 10846281, 10911818, 10977355, 11042892, 10649677,
                    10715214, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 10649677,
                    10715214, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 10649677, 10715214, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 10649677, 10715214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 10649677, 10715214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 10649677, 10715214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 10649677, 10715214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 10518562, 720932, 852005,
                    10584135, 10780744, 10846281, 10911818, 10977355, 11042892, 10649677,
                    10715214, 1081423, 1704016, 1769553, 11206720, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 10518562, 11108387, 720932, 852005, 10584135, 10780744,
                    10846281, 10911818, 10977355, 11042892, 10649677, 10715214, 1081423,
                    1704016, 1769553, 11304972, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 11370530,
                    11960355, 720932, 852005, 11436103, 11632712, 11698249, 11763786,
                    11829323, 11894860, 11501645, 11567182, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 720932, 852005, 11436103, 11632712,
                    11698249, 11763786, 11829323, 11894860, 11501645, 11567182, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 11501645, 11567182, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 11501645, 11567182, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 11501645, 11567182, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 11501645, 11567182, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 11501645, 11567182, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 11501645, 11567182, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 11370530, 720932, 852005,
                    11436103, 11632712, 11698249, 11763786, 11829323, 11894860, 11501645,
                    11567182, 1081423, 1704016, 1769553, 12058637, 12091403, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 12156942, 12189711, 12222498, 12812323, 720932,
                    852005, 12288071, 12484680, 12550217, 12615754, 12681291, 12746828,
                    12353613, 12419150, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 720932, 852005, 12288071, 12484680, 12550217, 12615754,
                    12681291, 12746828, 12353613, 12419150, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 12353613, 12419150, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 12353613, 12419150, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 12353613, 12419150, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 12353613, 12419150, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 12353613, 12419150, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 12353613, 12419150, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 12222498, 720932, 852005,
                    12288071, 12484680, 12550217, 12615754, 12681291, 12746828, 12353613,
                    12419150, 1081423, 1704016, 1769553, 12943424, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 13008912, 2160525368, 13074449, 2160590904, 8388612, 8421381,
                    8486918, 8617991, 2154856503, 7438394, 13303817, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 13369378, 13959203, 720932, 852005, 13434951, 13631560,
                    13697097, 13762634, 13828171, 13893708, 13500493, 13566030, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 720932, 852005, 13434951,
                    13631560, 13697097, 13762634, 13828171, 13893708, 13500493, 13566030,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 13500493,
                    13566030, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 13500493, 13566030, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 13500493, 13566030, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 13500493, 13566030, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 13500493, 13566030, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 13500493, 13566030, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 13369378, 720932, 852005,
                    13434951, 13631560, 13697097, 13762634, 13828171, 13893708, 13500493,
                    13566030, 1081423, 1704016, 1769553, 8388612, 8421381, 8486918,
                    8617991, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 6488143, 14123011, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 14188578, 14778403, 720932, 852005, 14254151,
                    14450760, 14516297, 14581834, 14647371, 14712908, 14319693, 14385230,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    14254151, 14450760, 14516297, 14581834, 14647371, 14712908, 14319693,
                    14385230, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 14319693,
                    14385230, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 14319693, 14385230, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14319693, 14385230, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14319693, 14385230, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14319693, 14385230, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14319693, 14385230, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14188578, 720932, 852005,
                    14254151, 14450760, 14516297, 14581834, 14647371, 14712908, 14319693,
                    14385230, 1081423, 1704016, 1769553, 14876682, 14909451, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 14975010, 15564835, 720932, 852005, 15040583,
                    15237192, 15302729, 15368266, 15433803, 15499340, 15106125, 15171662,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    15040583, 15237192, 15302729, 15368266, 15433803, 15499340, 15106125,
                    15171662, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 15106125,
                    15171662, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 15106125, 15171662, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15106125, 15171662, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15106125, 15171662, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15106125, 15171662, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15106125, 15171662, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 14975010, 720932, 852005,
                    15040583, 15237192, 15302729, 15368266, 15433803, 15499340, 15106125,
                    15171662, 1081423, 1704016, 1769553, 15663168, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 14975010, 15564835, 720932, 852005, 15040583, 15237192,
                    15302729, 15368266, 15433803, 15499340, 15106125, 15171662, 1081423,
                    1704016, 1769553, 15761420, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 15826978,
                    16416803, 720932, 852005, 15892551, 16089160, 16154697, 16220234,
                    16285771, 16351308, 15958093, 16023630, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 720932, 852005, 15892551, 16089160,
                    16154697, 16220234, 16285771, 16351308, 15958093, 16023630, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15958093, 16023630, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 15958093, 16023630, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 15958093, 16023630, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15958093, 16023630, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15958093, 16023630, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15958093, 16023630, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 15826978, 720932, 852005,
                    15892551, 16089160, 16154697, 16220234, 16285771, 16351308, 15958093,
                    16023630, 1081423, 1704016, 1769553, 16515085, 16547851, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 12156942, 12189711, 16613410, 17203235, 720932,
                    852005, 16678983, 16875592, 16941129, 17006666, 17072203, 17137740,
                    16744525, 16810062, 1081423, 1704016, 1769553, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 720932, 852005, 16678983, 16875592, 16941129, 17006666,
                    17072203, 17137740, 16744525, 16810062, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 16744525, 16810062, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 16744525, 16810062, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 16744525, 16810062, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 16744525, 16810062, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 16744525, 16810062, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 16744525, 16810062, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 16613410, 720932, 852005,
                    16678983, 16875592, 16941129, 17006666, 17072203, 17137740, 16744525,
                    16810062, 1081423, 1704016, 1769553, 17301568, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 17399866, 2164916279, 17465403, 17498176, 2165014583,
                    17596437, 17629242, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 17694779,
                    1441856, 17760320, 17629242, 2165342263, 17891398, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 17956898, 18546723, 720932, 852005, 18022471, 18219080,
                    18284617, 18350154, 18415691, 18481228, 18088013, 18153550, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 720932, 852005, 18022471,
                    18219080, 18284617, 18350154, 18415691, 18481228, 18088013, 18153550,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 18088013,
                    18153550, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 18088013, 18153550, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18088013, 18153550, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18088013, 18153550, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18088013, 18153550, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18088013, 18153550, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 17956898, 720932, 852005,
                    18022471, 18219080, 18284617, 18350154, 18415691, 18481228, 18088013,
                    18153550, 1081423, 1704016, 1769553, 18644995, 19365952, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 18710562, 19300387, 720932, 852005, 18776135,
                    18972744, 19038281, 19103818, 19169355, 19234892, 18841677, 18907214,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 720932, 852005,
                    18776135, 18972744, 19038281, 19103818, 19169355, 19234892, 18841677,
                    18907214, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 18841677,
                    18907214, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 18841677, 18907214, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18841677, 18907214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18841677, 18907214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18841677, 18907214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18841677, 18907214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 18710562, 720932, 852005,
                    18776135, 18972744, 19038281, 19103818, 19169355, 19234892, 18841677,
                    18907214, 1081423, 1704016, 1769553, 2165342263, 18644995, 19562522,
                    2168520732, 2167111735, 2167144503, 19693626, 19726398, 2167144503,
                    19693626, 19726398, 2167144503, 19693626, 19726398, 19791931,
                    19824704, 2167144503, 19693626, 19726398, 19988508, 20021277,
                    20086815, 20152353, 20054046, 20119584, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    20217890, 20807715, 720932, 852005, 20283463, 20480072, 20545609,
                    20611146, 20676683, 20742220, 20349005, 20414542, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 720932, 852005, 20283463,
                    20480072, 20545609, 20611146, 20676683, 20742220, 20349005, 20414542,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 20349005,
                    20414542, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 20349005, 20414542, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 20349005, 20414542, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 20349005, 20414542, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 20349005, 20414542, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 20349005, 20414542, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 20217890, 720932, 852005,
                    20283463, 20480072, 20545609, 20611146, 20676683, 20742220, 20349005,
                    20414542, 1081423, 1704016, 1769553, 19988508, 20021277, 20086815,
                    20152353, 20971579, 21004352, 2167111735, 2168586295, 21135419,
                    17498176, 2168782895, 21266496, 2168782895, 2167144503, 19693626,
                    19726398, 21430331, 21463108, 2167144503, 19693626, 19726398,
                    21561404, 131103, 163872, 196646, 21594158, 21889072, 22609969,
                    22675506, 22806579, 22937652, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 2169110575, 2169143351, 21692482,
                    2167144503, 19693626, 19726398, 21790790, 131103, 163872, 196646,
                    393269, 426038, 2147942455, 2147975224, 2148007993, 557114, 589886,
                    18710562, 19300387, 720932, 852005, 21856321, 18776135, 18972744,
                    19038281, 19103818, 19169355, 19234892, 18841677, 18907214, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 21954594, 22544419, 720932,
                    852005, 21561404, 22020167, 22216776, 22282313, 22347850, 22413387,
                    22478924, 22085709, 22151246, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 720932, 852005, 22020167, 22216776, 22282313,
                    22347850, 22413387, 22478924, 22085709, 22151246, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 22085709, 22151246, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 22085709, 22151246, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 22085709, 22151246, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 22085709, 22151246, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 22085709, 22151246, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 22085709, 22151246, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 21954594, 720932, 852005,
                    22020167, 22216776, 22282313, 22347850, 22413387, 22478924, 22085709,
                    22151246, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 21954594,
                    22544419, 720932, 852005, 21561404, 22020167, 22216776, 22282313,
                    22347850, 22413387, 22478924, 22085709, 22151246, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 21954594, 22544419, 720932,
                    852005, 21561404, 22020167, 22216776, 22282313, 22347850, 22413387,
                    22478924, 22085709, 22151246, 1081423, 1704016, 1769553, 131103,
                    163872, 196646, 393269, 426038, 2147942455, 2147975224, 2148007993,
                    557114, 589886, 18710562, 19300387, 720932, 852005, 18776135,
                    18972744, 19038281, 19103818, 19169355, 19234892, 18841677, 18907214,
                    1081423, 1704016, 1769553, 22904897, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 21954594,
                    22544419, 720932, 852005, 23003196, 22020167, 22216776, 22282313,
                    22347850, 22413387, 22478924, 22085709, 22151246, 1081423, 1704016,
                    1769553, 2170519607, 2170552376, 23134277, 23855186, 131103, 163872,
                    196646, 393269, 426038, 2147942455, 2147975224, 2148007993, 557114,
                    589886, 23199778, 23789603, 720932, 852005, 23265351, 23461960,
                    23527497, 23593034, 23658571, 23724108, 23330893, 23396430, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 720932, 852005, 23265351,
                    23461960, 23527497, 23593034, 23658571, 23724108, 23330893, 23396430,
                    1081423, 1704016, 1769553, 131103, 163872, 196646, 393269, 426038,
                    2147942455, 2147975224, 2148007993, 557114, 589886, 23330893,
                    23396430, 1081423, 1704016, 1769553, 131103, 163872, 196646, 393269,
                    426038, 2147942455, 2147975224, 2148007993, 557114, 589886, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 23330893, 23396430, 1081423, 1704016,
                    1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 23330893, 23396430, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 23330893, 23396430, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 23330893, 23396430, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 23330893, 23396430, 1081423,
                    1704016, 1769553, 131103, 163872, 196646, 393269, 426038, 2147942455,
                    2147975224, 2148007993, 557114, 589886, 23199778, 720932, 852005,
                    23265351, 23461960, 23527497, 23593034, 23658571, 23724108, 23330893,
                    23396430, 1081423, 1704016, 1769553, 2170519607, 2170552376,
                    23953469, 23986240, 2170519607, 2170552376, 18710562, 19300387,
                    720932, 852005, 24051777, 18776135, 18972744, 19038281, 19103818,
                    19169355, 19234892, 18841677, 18907214, 1081423, 1704016, 1769553,
                    131103, 163872, 196646, 21594158, 21889072, 22609969, 22675506,
                    22806579, 22937652, 393269, 426038, 2147942455, 2147975224,
                    2148007993, 557114, 589886, 24150077, 24248361, 21561404, 2171928631,
                    24477762, 2167144503, 19693626, 19726398, 24576064, 2171928631,
                    24641597, 2172223543, 24772666, 2167144503, 19693626, 19726398,
                    24838203, 19824704, 24936509, 24969280, 2172223543, 2172518485,
                    25100353, 25165889, 25231425, 25296961, 25362497, 25428033, 65536,
                    17334291, 17793046, 19431448, 19529753, 21168171, 24379436, 24674349,
                ];
                static SHIFT_TERM_OFFSETS: &[u32] = &[
                    0, 1, 9, 10, 21, 31, 31, 32, 42, 44, 54, 55, 55, 55, 55, 55, 55, 55,
                    65, 75, 91, 101, 114, 115, 125, 135, 149, 150, 151, 151, 161, 166,
                    176, 179, 189, 189, 192, 202, 217, 227, 240, 255, 265, 278, 279, 289,
                    304, 314, 328, 338, 343, 353, 356, 366, 366, 376, 376, 386, 389, 399,
                    404, 414, 419, 429, 434, 444, 449, 459, 464, 465, 465, 475, 475, 485,
                    490, 500, 503, 513, 518, 528, 533, 543, 548, 558, 563, 579, 589, 602,
                    604, 604, 614, 619, 629, 632, 642, 656, 666, 671, 681, 684, 694, 699,
                    709, 714, 724, 729, 739, 744, 744, 745, 745, 746, 756, 771, 781, 795,
                    805, 810, 820, 823, 833, 836, 846, 851, 861, 866, 876, 881, 891, 896,
                    906, 911, 912, 912, 912, 927, 937, 950, 960, 965, 975, 978, 988, 991,
                    1001, 1006, 1016, 1021, 1031, 1036, 1046, 1051, 1061, 1066, 1076,
                    1090, 1106, 1116, 1129, 1139, 1144, 1154, 1157, 1167, 1170, 1180,
                    1185, 1195, 1200, 1210, 1215, 1225, 1230, 1240, 1245, 1255, 1269,
                    1279, 1294, 1304, 1317, 1327, 1332, 1342, 1345, 1355, 1358, 1368,
                    1373, 1383, 1388, 1398, 1403, 1413, 1418, 1428, 1433, 1443, 1457,
                    1457, 1473, 1474, 1474, 1484, 1497, 1507, 1512, 1522, 1525, 1535,
                    1538, 1548, 1553, 1563, 1568, 1578, 1583, 1593, 1598, 1608, 1613,
                    1623, 1637, 1637, 1639, 1641, 1642, 1642, 1643, 1644, 1655, 1671,
                    1681, 1694, 1704, 1709, 1719, 1722, 1732, 1735, 1745, 1750, 1760,
                    1765, 1775, 1780, 1790, 1795, 1805, 1810, 1820, 1834, 1836, 1838,
                    1838, 1838, 1842, 1842, 1843, 1843, 1845, 1845, 1846, 1846, 1848,
                    1848, 1849, 1849, 1851, 1852, 1862, 1877, 1887, 1900, 1910, 1915,
                    1925, 1928, 1938, 1941, 1951, 1956, 1966, 1971, 1981, 1986, 1996,
                    2001, 2011, 2016, 2026, 2040, 2044, 2044, 2055, 2056, 2066, 2081,
                    2091, 2104, 2114, 2119, 2129, 2132, 2142, 2145, 2155, 2160, 2170,
                    2175, 2185, 2190, 2200, 2205, 2215, 2220, 2230, 2244, 2245, 2246,
                    2256, 2271, 2281, 2294, 2304, 2309, 2319, 2322, 2332, 2335, 2345,
                    2350, 2360, 2365, 2375, 2380, 2390, 2395, 2405, 2410, 2420, 2434,
                    2435, 2445, 2460, 2461, 2471, 2486, 2496, 2509, 2519, 2524, 2534,
                    2537, 2547, 2550, 2560, 2565, 2575, 2580, 2590, 2595, 2605, 2610,
                    2620, 2625, 2635, 2649, 2650, 2651, 2661, 2678, 2678, 2678, 2688,
                    2701, 2711, 2716, 2726, 2729, 2739, 2742, 2752, 2757, 2767, 2772,
                    2782, 2787, 2797, 2802, 2812, 2817, 2827, 2841, 2841, 2842, 2852,
                    2853, 2854, 2855, 2856, 2856, 2856, 2856, 2860, 2862, 2863, 2873,
                    2888, 2898, 2911, 2921, 2926, 2936, 2939, 2949, 2952, 2962, 2967,
                    2977, 2982, 2992, 2997, 3007, 3012, 3022, 3027, 3037, 3051, 3055,
                    3066, 3067, 3077, 3092, 3102, 3115, 3125, 3130, 3140, 3143, 3153,
                    3156, 3166, 3171, 3181, 3186, 3196, 3201, 3211, 3216, 3226, 3231,
                    3241, 3255, 3256, 3257, 3267, 3282, 3292, 3305, 3315, 3320, 3330,
                    3333, 3343, 3346, 3356, 3361, 3371, 3376, 3386, 3391, 3401, 3406,
                    3416, 3421, 3431, 3445, 3446, 3456, 3471, 3472, 3482, 3497, 3507,
                    3520, 3530, 3535, 3545, 3548, 3558, 3561, 3571, 3576, 3586, 3591,
                    3601, 3606, 3616, 3621, 3631, 3636, 3646, 3660, 3661, 3662, 3672,
                    3689, 3699, 3712, 3722, 3727, 3737, 3740, 3750, 3753, 3763, 3768,
                    3778, 3783, 3793, 3798, 3808, 3813, 3823, 3828, 3838, 3852, 3853,
                    3863, 3863, 3864, 3865, 3867, 3867, 3868, 3868, 3869, 3870, 3880,
                    3882, 3882, 3883, 3884, 3884, 3885, 3886, 3896, 3911, 3921, 3934,
                    3944, 3949, 3959, 3962, 3972, 3975, 3985, 3990, 4000, 4005, 4015,
                    4020, 4030, 4035, 4045, 4050, 4060, 4074, 4076, 4086, 4101, 4111,
                    4124, 4134, 4139, 4149, 4152, 4162, 4165, 4175, 4180, 4190, 4195,
                    4205, 4210, 4220, 4225, 4235, 4240, 4250, 4264, 4265, 4265, 4265,
                    4266, 4266, 4268, 4268, 4269, 4272, 4272, 4275, 4278, 4280, 4280,
                    4283, 4283, 4283, 4283, 4287, 4287, 4288, 4288, 4289, 4289, 4299,
                    4314, 4324, 4337, 4347, 4352, 4362, 4365, 4375, 4378, 4388, 4393,
                    4403, 4408, 4418, 4423, 4433, 4438, 4448, 4453, 4463, 4477, 4481,
                    4481, 4483, 4483, 4484, 4484, 4485, 4487, 4487, 4487, 4488, 4489,
                    4490, 4490, 4493, 4493, 4494, 4495, 4498, 4498, 4499, 4515, 4516,
                    4517, 4518, 4521, 4521, 4522, 4532, 4548, 4548, 4558, 4574, 4584,
                    4597, 4607, 4612, 4622, 4625, 4635, 4638, 4648, 4653, 4663, 4668,
                    4678, 4683, 4693, 4698, 4708, 4713, 4723, 4737, 4747, 4763, 4763,
                    4773, 4789, 4789, 4799, 4814, 4815, 4815, 4825, 4841, 4843, 4843,
                    4843, 4845, 4855, 4870, 4880, 4893, 4903, 4908, 4918, 4921, 4931,
                    4934, 4944, 4949, 4959, 4964, 4974, 4979, 4989, 4994, 5004, 5009,
                    5019, 5033, 5035, 5035, 5037, 5037, 5039, 5055, 5055, 5071, 5072,
                    5072, 5072, 5073, 5074, 5074, 5074, 5074, 5074, 5075, 5076, 5079,
                    5079, 5080, 5081, 5082, 5082, 5082, 5083, 5084, 5087, 5089, 5089,
                    5089, 5091, 5091, 5092, 5093, 5093, 5094, 5094, 5095, 5095, 5096,
                    5096, 5097, 5097, 5098, 5098, 5099, 5099, 5099, 5099, 5099, 5107,
                ];
                static SHIFT_NONTERM_DATA: &[u32] = &[
                    2172485632, 2173042689, 2172551170, 2172616719, 2172682257,
                    2172747795, 2172813332, 2172878871, 2172944408, 2172977178,
                    2173009948, 2173042727, 2147581992, 2154790915, 2154004515,
                    2148630565, 2148630566, 2154790953, 2151841827, 2148630565,
                    2148630566, 2147745828, 2147745878, 2152562723, 2148630565,
                    2148630566, 2147745828, 2147811415, 2147811416, 2151874595,
                    2148630565, 2148630566, 2148106275, 2148630565, 2148630566,
                    2148696099, 2148630565, 2148630566, 2151088180, 2151776345,
                    2148171811, 2148630565, 2148630566, 2148794403, 2148630565,
                    2148630566, 2150334516, 2148302883, 2148630565, 2148630566,
                    2148368469, 2148466723, 2148630565, 2148630566, 2148532259,
                    2148630565, 2148630566, 2148597795, 2148630565, 2148630566,
                    2148794403, 2148630565, 2148630566, 2148892724, 2149711961,
                    2148761635, 2148630565, 2148630566, 2148859939, 2148630565,
                    2148630566, 2148958243, 2148630565, 2148630566, 2149023779,
                    2148630565, 2148630566, 2149089315, 2148630565, 2148630566,
                    2149154851, 2148630565, 2148630566, 2149220387, 2148630565,
                    2148630566, 2149285923, 2148630565, 2148630566, 2149351459,
                    2148630565, 2148630566, 2149416995, 2148630565, 2148630566,
                    2149482531, 2148630565, 2148630566, 2149548067, 2148630565,
                    2148630566, 2149613603, 2148630565, 2148630566, 2149679139,
                    2148630565, 2148630566, 2150236195, 2148630565, 2148630566,
                    2149875747, 2148630565, 2148630566, 2149941283, 2148630565,
                    2148630566, 2150006819, 2148630565, 2148630566, 2150072355,
                    2148630565, 2148630566, 2150137891, 2148630565, 2148630566,
                    2150203427, 2148630565, 2148630566, 2150301731, 2148630565,
                    2148630566, 2150432803, 2148630565, 2148630566, 2150498339,
                    2148630565, 2148630566, 2150563875, 2148630565, 2148630566,
                    2150629411, 2148630565, 2148630566, 2150694947, 2148630565,
                    2148630566, 2150760483, 2148630565, 2148630566, 2150826019,
                    2148630565, 2148630566, 2150891555, 2148630565, 2148630566,
                    2150957091, 2148630565, 2148630566, 2151153699, 2148630565,
                    2148630566, 2151219235, 2148630565, 2148630566, 2151284771,
                    2148630565, 2148630566, 2151350307, 2148630565, 2148630566,
                    2151415843, 2148630565, 2148630566, 2151481379, 2148630565,
                    2148630566, 2151546915, 2148630565, 2148630566, 2151612451,
                    2148630565, 2148630566, 2151677987, 2148630565, 2148630566,
                    2151743523, 2148630565, 2148630566, 2151940131, 2148630565,
                    2148630566, 2152005667, 2148630565, 2148630566, 2152071203,
                    2148630565, 2148630566, 2152136739, 2148630565, 2148630566,
                    2152202275, 2148630565, 2148630566, 2152267811, 2148630565,
                    2148630566, 2152333347, 2148630565, 2148630566, 2152398883,
                    2148630565, 2148630566, 2152464419, 2148630565, 2148630566,
                    2152529955, 2148630565, 2148630566, 2152628259, 2148630565,
                    2148630566, 2152693795, 2148630565, 2148630566, 2152759331,
                    2148630565, 2148630566, 2152824867, 2148630565, 2148630566,
                    2152890403, 2148630565, 2148630566, 2152955939, 2148630565,
                    2148630566, 2153021475, 2148630565, 2148630566, 2153087011,
                    2148630565, 2148630566, 2153152547, 2148630565, 2148630566,
                    2153218083, 2148630565, 2148630566, 2153283619, 2148630565,
                    2148630566, 2153349155, 2148630565, 2148630566, 2153414691,
                    2148630565, 2148630566, 2153480227, 2148630565, 2148630566,
                    2153545763, 2148630565, 2148630566, 2153611299, 2148630565,
                    2148630566, 2153676835, 2148630565, 2148630566, 2153742371,
                    2148630565, 2148630566, 2153807907, 2148630565, 2148630566,
                    2153873443, 2148630565, 2148630566, 2153938979, 2148630565,
                    2148630566, 2154758192, 2154758193, 2154135587, 2148630565,
                    2148630566, 2154201123, 2148630565, 2148630566, 2154266659,
                    2148630565, 2148630566, 2154332195, 2148630565, 2148630566,
                    2154397731, 2148630565, 2148630566, 2154463267, 2148630565,
                    2148630566, 2154528803, 2148630565, 2148630566, 2154594339,
                    2148630565, 2148630566, 2154659875, 2148630565, 2148630566,
                    2154725411, 2148630565, 2148630566, 2161573892, 2161573930,
                    2160689157, 2154889264, 2154889265, 2155773954, 2154987560,
                    2155708419, 2155020323, 2148630565, 2148630566, 2155708457,
                    2154758192, 2154758193, 2155085859, 2148630565, 2148630566,
                    2155151395, 2148630565, 2148630566, 2155216931, 2148630565,
                    2148630566, 2155282467, 2148630565, 2148630566, 2155348003,
                    2148630565, 2148630566, 2155413539, 2148630565, 2148630566,
                    2155479075, 2148630565, 2148630566, 2155544611, 2148630565,
                    2148630566, 2155610147, 2148630565, 2148630566, 2155675683,
                    2148630565, 2148630566, 2157117444, 2157117482, 2155839493,
                    2157019142, 2156232711, 2157019186, 2157051955, 2156265477,
                    2156331043, 2148630565, 2148630566, 2156396579, 2148630565,
                    2148630566, 2156462115, 2148630565, 2148630566, 2156527651,
                    2148630565, 2148630566, 2156593187, 2148630565, 2148630566,
                    2156658723, 2148630565, 2148630566, 2156724259, 2148630565,
                    2148630566, 2156789795, 2148630565, 2148630566, 2156855331,
                    2148630565, 2148630566, 2156920867, 2148630565, 2148630566,
                    2156986403, 2148630565, 2148630566, 2157019142, 2156232711,
                    2155708419, 2155020323, 2148630565, 2148630566, 2157871112,
                    2157871147, 2157183011, 2148630565, 2148630566, 2157248547,
                    2148630565, 2148630566, 2157314083, 2148630565, 2148630566,
                    2157379619, 2148630565, 2148630566, 2157445155, 2148630565,
                    2148630566, 2157510691, 2148630565, 2148630566, 2157576227,
                    2148630565, 2148630566, 2157641763, 2148630565, 2148630566,
                    2157707299, 2148630565, 2148630566, 2157772835, 2148630565,
                    2148630566, 2157838371, 2148630565, 2148630566, 2158755849,
                    2158755884, 2157969443, 2148630565, 2148630566, 2158657588,
                    2158034979, 2148630565, 2148630566, 2158100515, 2148630565,
                    2148630566, 2158166051, 2148630565, 2148630566, 2158231587,
                    2148630565, 2148630566, 2158297123, 2148630565, 2148630566,
                    2158362659, 2148630565, 2148630566, 2158428195, 2148630565,
                    2148630566, 2158493731, 2148630565, 2148630566, 2158559267,
                    2148630565, 2148630566, 2158624803, 2148630565, 2148630566,
                    2158723107, 2148630565, 2148630566, 2159509514, 2159509549,
                    2158821411, 2148630565, 2148630566, 2158886947, 2148630565,
                    2148630566, 2158952483, 2148630565, 2148630566, 2159018019,
                    2148630565, 2148630566, 2159083555, 2148630565, 2148630566,
                    2159149091, 2148630565, 2148630566, 2159214627, 2148630565,
                    2148630566, 2159280163, 2148630565, 2148630566, 2159345699,
                    2148630565, 2148630566, 2159411235, 2148630565, 2148630566,
                    2159476771, 2148630565, 2148630566, 2160459787, 2160459822,
                    2160394252, 2159607843, 2148630565, 2148630566, 2160394293,
                    2160361485, 2160361526, 2159738915, 2148630565, 2148630566,
                    2159804451, 2148630565, 2148630566, 2159869987, 2148630565,
                    2148630566, 2159935523, 2148630565, 2148630566, 2160001059,
                    2148630565, 2148630566, 2160066595, 2148630565, 2148630566,
                    2160132131, 2148630565, 2148630566, 2160197667, 2148630565,
                    2148630566, 2160263203, 2148630565, 2148630566, 2160328739,
                    2148630565, 2148630566, 2160394252, 2159607843, 2148630565,
                    2148630566, 2160656398, 2160656431, 2160623671, 2160623672,
                    2161508358, 2160721927, 2161508402, 2157051955, 2160754693,
                    2160820259, 2148630565, 2148630566, 2160885795, 2148630565,
                    2148630566, 2160951331, 2148630565, 2148630566, 2161016867,
                    2148630565, 2148630566, 2161082403, 2148630565, 2148630566,
                    2161147939, 2148630565, 2148630566, 2161213475, 2148630565,
                    2148630566, 2161279011, 2148630565, 2148630566, 2161344547,
                    2148630565, 2148630566, 2161410083, 2148630565, 2148630566,
                    2161475619, 2148630565, 2148630566, 2161508358, 2160721927,
                    2154790915, 2154004515, 2148630565, 2148630566, 2162327560,
                    2162327595, 2161639459, 2148630565, 2148630566, 2161704995,
                    2148630565, 2148630566, 2161770531, 2148630565, 2148630566,
                    2161836067, 2148630565, 2148630566, 2161901603, 2148630565,
                    2148630566, 2161967139, 2148630565, 2148630566, 2162032675,
                    2148630565, 2148630566, 2162098211, 2148630565, 2148630566,
                    2162163747, 2148630565, 2148630566, 2162229283, 2148630565,
                    2148630566, 2162294819, 2148630565, 2148630566, 2163212297,
                    2163212332, 2162425891, 2148630565, 2148630566, 2163114036,
                    2162491427, 2148630565, 2148630566, 2162556963, 2148630565,
                    2148630566, 2162622499, 2148630565, 2148630566, 2162688035,
                    2148630565, 2148630566, 2162753571, 2148630565, 2148630566,
                    2162819107, 2148630565, 2148630566, 2162884643, 2148630565,
                    2148630566, 2162950179, 2148630565, 2148630566, 2163015715,
                    2148630565, 2148630566, 2163081251, 2148630565, 2148630566,
                    2163179555, 2148630565, 2148630566, 2163965962, 2163965997,
                    2163277859, 2148630565, 2148630566, 2163343395, 2148630565,
                    2148630566, 2163408931, 2148630565, 2148630566, 2163474467,
                    2148630565, 2148630566, 2163540003, 2148630565, 2148630566,
                    2163605539, 2148630565, 2148630566, 2163671075, 2148630565,
                    2148630566, 2163736611, 2148630565, 2148630566, 2163802147,
                    2148630565, 2148630566, 2163867683, 2148630565, 2148630566,
                    2163933219, 2148630565, 2148630566, 2160459787, 2160459822,
                    2164752396, 2164064291, 2148630565, 2148630566, 2164752437,
                    2160361485, 2160361526, 2164129827, 2148630565, 2148630566,
                    2164195363, 2148630565, 2148630566, 2164260899, 2148630565,
                    2148630566, 2164326435, 2148630565, 2148630566, 2164391971,
                    2148630565, 2148630566, 2164457507, 2148630565, 2148630566,
                    2164523043, 2148630565, 2148630566, 2164588579, 2148630565,
                    2148630566, 2164654115, 2148630565, 2148630566, 2164719651,
                    2148630565, 2148630566, 2164752396, 2164064291, 2148630565,
                    2148630566, 2165047354, 2165047355, 2164916281, 2165211152,
                    2165211196, 2148794403, 2148630565, 2148630566, 2165145652,
                    2165211152, 2166095890, 2166095933, 2165407779, 2148630565,
                    2148630566, 2165473315, 2148630565, 2148630566, 2165538851,
                    2148630565, 2148630566, 2165604387, 2148630565, 2148630566,
                    2165669923, 2148630565, 2148630566, 2165735459, 2148630565,
                    2148630566, 2165800995, 2148630565, 2148630566, 2165866531,
                    2148630565, 2148630566, 2165932067, 2148630565, 2148630566,
                    2165997603, 2148630565, 2148630566, 2166063139, 2148630565,
                    2148630566, 2166882312, 2166882347, 2166161443, 2148630565,
                    2148630566, 2166226979, 2148630565, 2148630566, 2166292515,
                    2148630565, 2148630566, 2166358051, 2148630565, 2148630566,
                    2166423587, 2148630565, 2148630566, 2166489123, 2148630565,
                    2148630566, 2166554659, 2148630565, 2148630566, 2166620195,
                    2148630565, 2148630566, 2166685731, 2148630565, 2148630566,
                    2166751267, 2148630565, 2148630566, 2166816803, 2148630565,
                    2148630566, 2166095890, 2166980616, 2166980651, 2168520769,
                    2168422421, 2168422462, 2167439390, 2167242782, 2167242826,
                    2167373854, 2167341086, 2168356886, 2168356927, 2168389696,
                    2167668771, 2148630565, 2148630566, 2167734307, 2148630565,
                    2148630566, 2167799843, 2148630565, 2148630566, 2167865379,
                    2148630565, 2148630566, 2167930915, 2148630565, 2148630566,
                    2167996451, 2148630565, 2148630566, 2168061987, 2148630565,
                    2148630566, 2168127523, 2148630565, 2148630566, 2168193059,
                    2148630565, 2148630566, 2168258595, 2148630565, 2148630566,
                    2168324131, 2148630565, 2148630566, 2168356886, 2168422421,
                    2168586297, 2168717337, 2168717378, 2168881219, 2168782918,
                    2168717337, 2168782918, 2168848414, 2169012292, 2169012293,
                    2168979486, 2171830303, 2171568160, 2171502627, 2148630565,
                    2148630566, 2171568205, 2171600974, 2169110598, 2169241679,
                    2169241680, 2169208862, 2169307171, 2148630565, 2148630566,
                    2169405475, 2148630565, 2148630566, 2171699231, 2169471011,
                    2148630565, 2148630566, 2169536547, 2148630565, 2148630566,
                    2169602083, 2148630565, 2148630566, 2169667619, 2148630565,
                    2148630566, 2169733155, 2148630565, 2148630566, 2169798691,
                    2148630565, 2148630566, 2169864227, 2148630565, 2148630566,
                    2169929763, 2148630565, 2148630566, 2169995299, 2148630565,
                    2148630566, 2170060835, 2148630565, 2148630566, 2170126371,
                    2148630565, 2148630566, 2171666463, 2170224675, 2148630565,
                    2148630566, 2170257439, 2170322979, 2148630565, 2148630566,
                    2170355796, 2170454051, 2148630565, 2148630566, 2171404321,
                    2170585122, 2171404371, 2170650659, 2148630565, 2148630566,
                    2170716195, 2148630565, 2148630566, 2170781731, 2148630565,
                    2148630566, 2170847267, 2148630565, 2148630566, 2170912803,
                    2148630565, 2148630566, 2170978339, 2148630565, 2148630566,
                    2171043875, 2148630565, 2148630566, 2171109411, 2148630565,
                    2148630566, 2171174947, 2148630565, 2148630566, 2171240483,
                    2148630565, 2148630566, 2171306019, 2148630565, 2148630566,
                    2171371554, 2171404321, 2170585122, 2171568160, 2171502627,
                    2148630565, 2148630566, 2171797585, 2171797586, 2171764767,
                    2172026907, 2172026951, 2172092488, 2171994142, 2172026907,
                    2172387357, 2172387401, 2172354635, 2172354636, 2172289054,
                    2172289098, 2172387357, 2173042689, 2172551170, 2172616719,
                    2172682257, 2172747795, 2172813332, 2172878871, 2172944408,
                    2172977178, 2173009948,
                ];
                static SHIFT_NONTERM_OFFSETS: &[u32] = &[
                    0, 0, 12, 13, 18, 21, 21, 23, 26, 29, 32, 32, 32, 32, 32, 32, 32, 32,
                    35, 40, 40, 43, 43, 43, 47, 50, 50, 51, 51, 51, 54, 54, 57, 57, 60,
                    60, 60, 65, 65, 68, 68, 68, 71, 71, 71, 74, 74, 77, 77, 80, 80, 83,
                    83, 86, 86, 89, 89, 92, 92, 95, 95, 98, 98, 101, 101, 104, 104, 107,
                    107, 107, 107, 110, 110, 113, 113, 116, 116, 119, 119, 122, 122, 125,
                    125, 128, 128, 128, 131, 131, 131, 131, 134, 134, 137, 137, 140, 140,
                    143, 143, 146, 146, 149, 149, 152, 152, 155, 155, 158, 158, 158, 158,
                    158, 158, 161, 161, 164, 164, 167, 167, 170, 170, 173, 173, 176, 176,
                    179, 179, 182, 182, 185, 185, 188, 188, 188, 188, 188, 188, 191, 191,
                    194, 194, 197, 197, 200, 200, 203, 203, 206, 206, 209, 209, 212, 212,
                    215, 215, 218, 218, 218, 221, 221, 224, 224, 227, 227, 230, 230, 233,
                    233, 236, 236, 239, 239, 242, 242, 245, 245, 248, 248, 251, 251, 254,
                    254, 257, 257, 260, 260, 263, 263, 266, 266, 269, 269, 272, 272, 275,
                    275, 278, 278, 281, 281, 281, 283, 283, 283, 286, 286, 289, 289, 292,
                    292, 295, 295, 298, 298, 301, 301, 304, 304, 307, 307, 310, 310, 313,
                    313, 313, 315, 316, 318, 318, 319, 320, 325, 327, 330, 330, 333, 333,
                    336, 336, 339, 339, 342, 342, 345, 345, 348, 348, 351, 351, 354, 354,
                    357, 357, 359, 360, 360, 360, 364, 364, 364, 364, 364, 364, 364, 364,
                    364, 364, 364, 364, 365, 365, 368, 368, 371, 371, 374, 374, 377, 377,
                    380, 380, 383, 383, 386, 386, 389, 389, 392, 392, 395, 395, 398, 398,
                    400, 400, 404, 406, 409, 409, 412, 412, 415, 415, 418, 418, 421, 421,
                    424, 424, 427, 427, 430, 430, 433, 433, 436, 436, 439, 439, 441, 441,
                    445, 445, 448, 448, 451, 451, 454, 454, 457, 457, 460, 460, 463, 463,
                    466, 466, 469, 469, 472, 472, 475, 475, 475, 478, 478, 480, 483, 483,
                    486, 486, 489, 489, 492, 492, 495, 495, 498, 498, 501, 501, 504, 504,
                    507, 507, 510, 510, 513, 513, 515, 515, 520, 522, 522, 522, 525, 525,
                    528, 528, 531, 531, 534, 534, 537, 537, 540, 540, 543, 543, 546, 546,
                    549, 549, 552, 552, 552, 552, 556, 558, 558, 560, 560, 560, 560, 560,
                    564, 565, 565, 568, 568, 571, 571, 574, 574, 577, 577, 580, 580, 583,
                    583, 586, 586, 589, 589, 592, 592, 595, 595, 598, 598, 600, 604, 606,
                    609, 609, 612, 612, 615, 615, 618, 618, 621, 621, 624, 624, 627, 627,
                    630, 630, 633, 633, 636, 636, 639, 639, 641, 641, 645, 645, 648, 648,
                    651, 651, 654, 654, 657, 657, 660, 660, 663, 663, 666, 666, 669, 669,
                    672, 672, 675, 675, 675, 678, 678, 680, 683, 683, 686, 686, 689, 689,
                    692, 692, 695, 695, 698, 698, 701, 701, 704, 704, 707, 707, 710, 710,
                    713, 713, 715, 715, 720, 722, 725, 725, 728, 728, 731, 731, 734, 734,
                    737, 737, 740, 740, 743, 743, 746, 746, 749, 749, 752, 752, 752, 756,
                    756, 758, 759, 759, 759, 759, 759, 759, 761, 765, 765, 765, 765, 766,
                    766, 768, 768, 771, 771, 774, 774, 777, 777, 780, 780, 783, 783, 786,
                    786, 789, 789, 792, 792, 795, 795, 798, 798, 801, 801, 803, 806, 806,
                    809, 809, 812, 812, 815, 815, 818, 818, 821, 821, 824, 824, 827, 827,
                    830, 830, 833, 833, 836, 836, 837, 837, 837, 839, 839, 840, 840, 842,
                    843, 843, 845, 846, 846, 846, 847, 847, 847, 847, 850, 850, 850, 850,
                    850, 850, 853, 853, 856, 856, 859, 859, 862, 862, 865, 865, 868, 868,
                    871, 871, 874, 874, 877, 877, 880, 880, 883, 883, 884, 884, 884, 884,
                    885, 885, 886, 886, 886, 886, 890, 890, 892, 892, 893, 893, 893, 895,
                    896, 896, 897, 903, 904, 904, 906, 907, 907, 907, 910, 910, 910, 913,
                    914, 917, 917, 920, 920, 923, 923, 926, 926, 929, 929, 932, 932, 935,
                    935, 938, 938, 941, 941, 944, 944, 947, 948, 948, 951, 952, 952, 956,
                    956, 956, 956, 959, 959, 962, 962, 962, 962, 965, 965, 968, 968, 971,
                    971, 974, 974, 977, 977, 980, 980, 983, 983, 986, 986, 989, 989, 992,
                    992, 995, 995, 996, 996, 996, 996, 998, 998, 998, 1002, 1002, 1002,
                    1002, 1004, 1005, 1005, 1005, 1005, 1005, 1008, 1008, 1009, 1009,
                    1009, 1010, 1010, 1010, 1010, 1012, 1014, 1016, 1016, 1016, 1016,
                    1016, 1016, 1017, 1017, 1017, 1017, 1017, 1017, 1017, 1017, 1017,
                    1017, 1017, 1017, 1017, 1017, 1017, 1017, 1017, 1017, 1027,
                ];
                static REDUCE_DATA: &[u32] = &[
                    31, 1, 98, 32, 1, 98, 38, 1, 98, 53, 1, 98, 54, 1, 98, 55, 1, 98, 56,
                    1, 98, 57, 1, 98, 58, 1, 98, 62, 1, 98, 79, 1, 98, 2, 1, 92, 3, 1,
                    92, 4, 1, 92, 5, 1, 92, 6, 1, 92, 7, 1, 92, 10, 1, 92, 12, 1, 92, 13,
                    1, 92, 14, 1, 92, 15, 1, 92, 16, 1, 92, 18, 1, 92, 28, 1, 92, 29, 1,
                    92, 31, 1, 92, 33, 1, 92, 34, 1, 92, 35, 1, 92, 36, 1, 92, 37, 1, 92,
                    39, 1, 92, 40, 1, 92, 41, 1, 92, 42, 1, 92, 58, 1, 92, 59, 1, 92, 60,
                    1, 92, 61, 1, 92, 62, 1, 92, 63, 1, 92, 64, 1, 92, 65, 1, 92, 67, 1,
                    92, 71, 1, 92, 72, 1, 92, 73, 1, 92, 74, 1, 92, 75, 1, 92, 76, 1, 92,
                    77, 1, 92, 78, 1, 92, 79, 1, 92, 80, 1, 92, 81, 1, 92, 42, 1, 186, 2,
                    1, 80, 3, 1, 80, 4, 1, 80, 5, 1, 80, 6, 1, 80, 7, 1, 80, 10, 1, 80,
                    12, 1, 80, 13, 1, 80, 14, 1, 80, 15, 1, 80, 16, 1, 80, 18, 1, 80, 28,
                    1, 80, 29, 1, 80, 31, 1, 80, 33, 1, 80, 34, 1, 80, 35, 1, 80, 36, 1,
                    80, 37, 1, 80, 39, 1, 80, 40, 1, 80, 41, 1, 80, 42, 1, 80, 59, 1, 80,
                    60, 1, 80, 61, 1, 80, 63, 1, 80, 64, 1, 80, 65, 1, 80, 71, 1, 80, 72,
                    1, 80, 73, 1, 80, 74, 1, 80, 75, 1, 80, 76, 1, 80, 77, 1, 80, 78, 1,
                    80, 79, 1, 80, 80, 1, 80, 81, 1, 80, 2, 1, 90, 3, 1, 90, 4, 1, 90, 5,
                    1, 90, 6, 1, 90, 7, 1, 90, 10, 1, 90, 12, 1, 90, 13, 1, 90, 14, 1,
                    90, 15, 1, 90, 16, 1, 90, 18, 1, 90, 28, 1, 90, 29, 1, 90, 31, 1, 90,
                    33, 1, 90, 34, 1, 90, 35, 1, 90, 36, 1, 90, 37, 1, 90, 39, 1, 90, 40,
                    1, 90, 41, 1, 90, 42, 1, 90, 58, 1, 90, 59, 1, 90, 60, 1, 90, 61, 1,
                    90, 62, 1, 90, 63, 1, 90, 64, 1, 90, 65, 1, 90, 67, 1, 90, 71, 1, 90,
                    72, 1, 90, 73, 1, 90, 74, 1, 90, 75, 1, 90, 76, 1, 90, 77, 1, 90, 78,
                    1, 90, 79, 1, 90, 80, 1, 90, 81, 1, 90, 2, 1, 91, 3, 1, 91, 4, 1, 91,
                    5, 1, 91, 6, 1, 91, 7, 1, 91, 10, 1, 91, 12, 1, 91, 13, 1, 91, 14, 1,
                    91, 15, 1, 91, 16, 1, 91, 18, 1, 91, 28, 1, 91, 29, 1, 91, 31, 1, 91,
                    33, 1, 91, 34, 1, 91, 35, 1, 91, 36, 1, 91, 37, 1, 91, 39, 1, 91, 40,
                    1, 91, 41, 1, 91, 42, 1, 91, 58, 1, 91, 59, 1, 91, 60, 1, 91, 61, 1,
                    91, 62, 1, 91, 63, 1, 91, 64, 1, 91, 65, 1, 91, 67, 1, 91, 71, 1, 91,
                    72, 1, 91, 73, 1, 91, 74, 1, 91, 75, 1, 91, 76, 1, 91, 77, 1, 91, 78,
                    1, 91, 79, 1, 91, 80, 1, 91, 81, 1, 91, 2, 1, 87, 3, 1, 87, 4, 1, 87,
                    5, 1, 87, 6, 1, 87, 7, 1, 87, 10, 1, 87, 12, 1, 87, 13, 1, 87, 14, 1,
                    87, 15, 1, 87, 16, 1, 87, 18, 1, 87, 28, 1, 87, 29, 1, 87, 31, 1, 87,
                    33, 1, 87, 34, 1, 87, 35, 1, 87, 36, 1, 87, 37, 1, 87, 39, 1, 87, 40,
                    1, 87, 41, 1, 87, 42, 1, 87, 58, 1, 87, 59, 1, 87, 60, 1, 87, 61, 1,
                    87, 62, 1, 87, 63, 1, 87, 64, 1, 87, 65, 1, 87, 67, 1, 87, 71, 1, 87,
                    72, 1, 87, 73, 1, 87, 74, 1, 87, 75, 1, 87, 76, 1, 87, 77, 1, 87, 78,
                    1, 87, 79, 1, 87, 80, 1, 87, 81, 1, 87, 2, 1, 88, 3, 1, 88, 4, 1, 88,
                    5, 1, 88, 6, 1, 88, 7, 1, 88, 10, 1, 88, 12, 1, 88, 13, 1, 88, 14, 1,
                    88, 15, 1, 88, 16, 1, 88, 18, 1, 88, 28, 1, 88, 29, 1, 88, 31, 1, 88,
                    33, 1, 88, 34, 1, 88, 35, 1, 88, 36, 1, 88, 37, 1, 88, 39, 1, 88, 40,
                    1, 88, 41, 1, 88, 42, 1, 88, 58, 1, 88, 59, 1, 88, 60, 1, 88, 61, 1,
                    88, 62, 1, 88, 63, 1, 88, 64, 1, 88, 65, 1, 88, 67, 1, 88, 71, 1, 88,
                    72, 1, 88, 73, 1, 88, 74, 1, 88, 75, 1, 88, 76, 1, 88, 77, 1, 88, 78,
                    1, 88, 79, 1, 88, 80, 1, 88, 81, 1, 88, 2, 1, 89, 3, 1, 89, 4, 1, 89,
                    5, 1, 89, 6, 1, 89, 7, 1, 89, 10, 1, 89, 12, 1, 89, 13, 1, 89, 14, 1,
                    89, 15, 1, 89, 16, 1, 89, 18, 1, 89, 28, 1, 89, 29, 1, 89, 31, 1, 89,
                    33, 1, 89, 34, 1, 89, 35, 1, 89, 36, 1, 89, 37, 1, 89, 39, 1, 89, 40,
                    1, 89, 41, 1, 89, 42, 1, 89, 58, 1, 89, 59, 1, 89, 60, 1, 89, 61, 1,
                    89, 62, 1, 89, 63, 1, 89, 64, 1, 89, 65, 1, 89, 67, 1, 89, 71, 1, 89,
                    72, 1, 89, 73, 1, 89, 74, 1, 89, 75, 1, 89, 76, 1, 89, 77, 1, 89, 78,
                    1, 89, 79, 1, 89, 80, 1, 89, 81, 1, 89, 63, 1, 188, 34, 1, 65, 35, 1,
                    65, 59, 1, 65, 35, 1, 64, 59, 1, 64, 32, 1, 181, 2, 1, 78, 3, 1, 78,
                    4, 1, 78, 5, 1, 78, 6, 1, 78, 7, 1, 78, 10, 1, 78, 12, 1, 78, 13, 1,
                    78, 14, 1, 78, 15, 1, 78, 16, 1, 78, 18, 1, 78, 28, 1, 78, 29, 1, 78,
                    31, 1, 78, 33, 1, 78, 34, 1, 78, 35, 1, 78, 36, 1, 78, 37, 1, 78, 39,
                    1, 78, 40, 1, 78, 41, 1, 78, 42, 1, 78, 59, 1, 78, 60, 1, 78, 61, 1,
                    78, 63, 1, 78, 64, 1, 78, 65, 1, 78, 71, 1, 78, 72, 1, 78, 73, 1, 78,
                    74, 1, 78, 75, 1, 78, 76, 1, 78, 77, 1, 78, 78, 1, 78, 79, 1, 78, 80,
                    1, 78, 81, 1, 78, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1,
                    66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66,
                    34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 2, 1, 74, 3, 1, 74, 4, 1, 74, 5, 1, 74, 6, 1, 74, 7, 1, 74, 10,
                    1, 74, 12, 1, 74, 13, 1, 74, 14, 1, 74, 15, 1, 74, 16, 1, 74, 18, 1,
                    74, 28, 1, 74, 29, 1, 74, 31, 1, 74, 33, 1, 74, 34, 1, 74, 35, 1, 74,
                    36, 1, 74, 37, 1, 74, 39, 1, 74, 40, 1, 74, 41, 1, 74, 42, 1, 74, 59,
                    1, 74, 60, 1, 74, 61, 1, 74, 63, 1, 74, 64, 1, 74, 65, 1, 74, 71, 1,
                    74, 72, 1, 74, 73, 1, 74, 74, 1, 74, 75, 1, 74, 76, 1, 74, 77, 1, 74,
                    78, 1, 74, 79, 1, 74, 80, 1, 74, 81, 1, 74, 2, 1, 81, 3, 1, 81, 4, 1,
                    81, 5, 1, 81, 6, 1, 81, 7, 1, 81, 10, 1, 81, 12, 1, 81, 13, 1, 81,
                    14, 1, 81, 15, 1, 81, 16, 1, 81, 18, 1, 81, 28, 1, 81, 29, 1, 81, 31,
                    1, 81, 33, 1, 81, 34, 1, 81, 35, 1, 81, 36, 1, 81, 37, 1, 81, 39, 1,
                    81, 40, 1, 81, 41, 1, 81, 42, 1, 81, 59, 1, 81, 60, 1, 81, 61, 1, 81,
                    63, 1, 81, 64, 1, 81, 65, 1, 81, 71, 1, 81, 72, 1, 81, 73, 1, 81, 74,
                    1, 81, 75, 1, 81, 76, 1, 81, 77, 1, 81, 78, 1, 81, 79, 1, 81, 80, 1,
                    81, 81, 1, 81, 59, 1, 188, 63, 1, 120, 64, 1, 120, 34, 1, 65, 35, 1,
                    65, 63, 1, 65, 64, 1, 65, 59, 1, 120, 64, 1, 120, 34, 1, 65, 35, 1,
                    65, 59, 1, 65, 64, 1, 65, 59, 1, 187, 59, 1, 121, 64, 1, 121, 35, 1,
                    64, 59, 1, 64, 64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75,
                    1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1,
                    72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 75, 3, 1, 75, 4, 1, 75, 5, 1,
                    75, 6, 1, 75, 7, 1, 75, 10, 1, 75, 12, 1, 75, 13, 1, 75, 14, 1, 75,
                    15, 1, 75, 16, 1, 75, 18, 1, 75, 28, 1, 75, 29, 1, 75, 31, 1, 75, 33,
                    1, 75, 34, 1, 75, 35, 1, 75, 36, 1, 75, 37, 1, 75, 39, 1, 75, 40, 1,
                    75, 41, 1, 75, 42, 1, 75, 59, 1, 75, 60, 1, 75, 61, 1, 75, 63, 1, 75,
                    64, 1, 75, 65, 1, 75, 71, 1, 75, 72, 1, 75, 73, 1, 75, 74, 1, 75, 75,
                    1, 75, 76, 1, 75, 77, 1, 75, 78, 1, 75, 79, 1, 75, 80, 1, 75, 81, 1,
                    75, 2, 1, 76, 3, 1, 76, 4, 1, 76, 5, 1, 76, 6, 1, 76, 7, 1, 76, 10,
                    1, 76, 12, 1, 76, 13, 1, 76, 14, 1, 76, 15, 1, 76, 16, 1, 76, 18, 1,
                    76, 28, 1, 76, 29, 1, 76, 31, 1, 76, 33, 1, 76, 34, 1, 76, 35, 1, 76,
                    36, 1, 76, 37, 1, 76, 39, 1, 76, 40, 1, 76, 41, 1, 76, 42, 1, 76, 59,
                    1, 76, 60, 1, 76, 61, 1, 76, 63, 1, 76, 64, 1, 76, 65, 1, 76, 71, 1,
                    76, 72, 1, 76, 73, 1, 76, 74, 1, 76, 75, 1, 76, 76, 1, 76, 77, 1, 76,
                    78, 1, 76, 79, 1, 76, 80, 1, 76, 81, 1, 76, 34, 1, 73, 35, 1, 73, 36,
                    1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72,
                    1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 2, 1, 85, 3, 1, 85, 4, 1, 85, 5, 1, 85, 6, 1,
                    85, 7, 1, 85, 10, 1, 85, 12, 1, 85, 13, 1, 85, 14, 1, 85, 15, 1, 85,
                    16, 1, 85, 18, 1, 85, 28, 1, 85, 29, 1, 85, 31, 1, 85, 33, 1, 85, 34,
                    1, 85, 35, 1, 85, 36, 1, 85, 37, 1, 85, 39, 1, 85, 40, 1, 85, 41, 1,
                    85, 42, 1, 85, 58, 1, 85, 59, 1, 85, 60, 1, 85, 61, 1, 85, 62, 1, 85,
                    63, 1, 85, 64, 1, 85, 65, 1, 85, 67, 1, 85, 71, 1, 85, 72, 1, 85, 73,
                    1, 85, 74, 1, 85, 75, 1, 85, 76, 1, 85, 77, 1, 85, 78, 1, 85, 79, 1,
                    85, 80, 1, 85, 81, 1, 85, 2, 1, 93, 3, 1, 93, 4, 1, 93, 5, 1, 93, 6,
                    1, 93, 7, 1, 93, 10, 1, 93, 12, 1, 93, 13, 1, 93, 14, 1, 93, 15, 1,
                    93, 16, 1, 93, 18, 1, 93, 28, 1, 93, 29, 1, 93, 31, 1, 93, 33, 1, 93,
                    34, 1, 93, 35, 1, 93, 36, 1, 93, 37, 1, 93, 39, 1, 93, 40, 1, 93, 41,
                    1, 93, 42, 1, 93, 58, 1, 93, 59, 1, 93, 60, 1, 93, 61, 1, 93, 62, 1,
                    93, 63, 1, 93, 64, 1, 93, 65, 1, 93, 67, 1, 93, 71, 1, 93, 72, 1, 93,
                    73, 1, 93, 74, 1, 93, 75, 1, 93, 76, 1, 93, 77, 1, 93, 78, 1, 93, 79,
                    1, 93, 80, 1, 93, 81, 1, 93, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 59, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67,
                    76, 1, 67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71,
                    1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
                    73, 78, 1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34,
                    1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 71, 1, 69, 72, 1,
                    69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70,
                    36, 1, 70, 37, 1, 70, 59, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71,
                    76, 1, 71, 34, 1, 65, 35, 1, 65, 63, 1, 65, 2, 1, 79, 3, 1, 79, 4, 1,
                    79, 5, 1, 79, 6, 1, 79, 7, 1, 79, 10, 1, 79, 12, 1, 79, 13, 1, 79,
                    14, 1, 79, 15, 1, 79, 16, 1, 79, 18, 1, 79, 28, 1, 79, 29, 1, 79, 31,
                    1, 79, 33, 1, 79, 34, 1, 79, 35, 1, 79, 36, 1, 79, 37, 1, 79, 39, 1,
                    79, 40, 1, 79, 41, 1, 79, 42, 1, 79, 59, 1, 79, 60, 1, 79, 61, 1, 79,
                    63, 1, 79, 64, 1, 79, 65, 1, 79, 71, 1, 79, 72, 1, 79, 73, 1, 79, 74,
                    1, 79, 75, 1, 79, 76, 1, 79, 77, 1, 79, 78, 1, 79, 79, 1, 79, 80, 1,
                    79, 81, 1, 79, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    35, 1, 64, 63, 1, 64, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 63,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1, 73, 71, 1, 73,
                    72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78,
                    1, 73, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 63, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69,
                    35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 63, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63,
                    1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
                    71, 2, 1, 84, 3, 1, 84, 4, 1, 84, 5, 1, 84, 6, 1, 84, 7, 1, 84, 10,
                    1, 84, 12, 1, 84, 13, 1, 84, 14, 1, 84, 15, 1, 84, 16, 1, 84, 18, 1,
                    84, 28, 1, 84, 29, 1, 84, 31, 1, 84, 33, 1, 84, 34, 1, 84, 35, 1, 84,
                    36, 1, 84, 37, 1, 84, 39, 1, 84, 40, 1, 84, 41, 1, 84, 42, 1, 84, 58,
                    1, 84, 59, 1, 84, 60, 1, 84, 61, 1, 84, 62, 1, 84, 63, 1, 84, 64, 1,
                    84, 65, 1, 84, 67, 1, 84, 71, 1, 84, 72, 1, 84, 73, 1, 84, 74, 1, 84,
                    75, 1, 84, 76, 1, 84, 77, 1, 84, 78, 1, 84, 79, 1, 84, 80, 1, 84, 81,
                    1, 84, 2, 1, 83, 3, 1, 83, 4, 1, 83, 5, 1, 83, 6, 1, 83, 7, 1, 83,
                    10, 1, 83, 12, 1, 83, 13, 1, 83, 14, 1, 83, 15, 1, 83, 16, 1, 83, 18,
                    1, 83, 28, 1, 83, 29, 1, 83, 31, 1, 83, 33, 1, 83, 34, 1, 83, 35, 1,
                    83, 36, 1, 83, 37, 1, 83, 39, 1, 83, 40, 1, 83, 41, 1, 83, 42, 1, 83,
                    58, 1, 83, 59, 1, 83, 60, 1, 83, 61, 1, 83, 62, 1, 83, 63, 1, 83, 64,
                    1, 83, 65, 1, 83, 67, 1, 83, 71, 1, 83, 72, 1, 83, 73, 1, 83, 74, 1,
                    83, 75, 1, 83, 76, 1, 83, 77, 1, 83, 78, 1, 83, 79, 1, 83, 80, 1, 83,
                    81, 1, 83, 63, 1, 187, 63, 1, 121, 64, 1, 121, 35, 1, 64, 63, 1, 64,
                    64, 1, 64, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 63, 1, 66, 64,
                    1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1,
                    66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 63, 1, 72, 64, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 63, 1,
                    73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37,
                    1, 67, 63, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1,
                    67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68,
                    63, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75,
                    1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 63, 1,
                    69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69,
                    76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 63, 1, 70, 64,
                    1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
                    70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 63, 1, 71, 64, 1, 71,
                    71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2,
                    1, 94, 3, 1, 94, 4, 1, 94, 5, 1, 94, 6, 1, 94, 7, 1, 94, 10, 1, 94,
                    12, 1, 94, 13, 1, 94, 14, 1, 94, 15, 1, 94, 16, 1, 94, 18, 1, 94, 28,
                    1, 94, 29, 1, 94, 31, 1, 94, 33, 1, 94, 34, 1, 94, 35, 1, 94, 36, 1,
                    94, 37, 1, 94, 39, 1, 94, 40, 1, 94, 41, 1, 94, 42, 1, 94, 58, 1, 94,
                    59, 1, 94, 60, 1, 94, 61, 1, 94, 62, 1, 94, 63, 1, 94, 64, 1, 94, 65,
                    1, 94, 67, 1, 94, 71, 1, 94, 72, 1, 94, 73, 1, 94, 74, 1, 94, 75, 1,
                    94, 76, 1, 94, 77, 1, 94, 78, 1, 94, 79, 1, 94, 80, 1, 94, 81, 1, 94,
                    2, 1, 77, 3, 1, 77, 4, 1, 77, 5, 1, 77, 6, 1, 77, 7, 1, 77, 10, 1,
                    77, 12, 1, 77, 13, 1, 77, 14, 1, 77, 15, 1, 77, 16, 1, 77, 18, 1, 77,
                    28, 1, 77, 29, 1, 77, 31, 1, 77, 33, 1, 77, 34, 1, 77, 35, 1, 77, 36,
                    1, 77, 37, 1, 77, 39, 1, 77, 40, 1, 77, 41, 1, 77, 42, 1, 77, 59, 1,
                    77, 60, 1, 77, 61, 1, 77, 63, 1, 77, 64, 1, 77, 65, 1, 77, 71, 1, 77,
                    72, 1, 77, 73, 1, 77, 74, 1, 77, 75, 1, 77, 76, 1, 77, 77, 1, 77, 78,
                    1, 77, 79, 1, 77, 80, 1, 77, 81, 1, 77, 42, 1, 184, 34, 1, 65, 35, 1,
                    65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 42, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 42, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 42, 1, 73, 71, 1, 73, 72,
                    1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1,
                    73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 42, 1, 67, 71, 1, 67,
                    72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75,
                    1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 42, 1,
                    70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70,
                    34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 42, 1, 71, 71, 1, 71, 72,
                    1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 42, 1,
                    64, 34, 1, 65, 35, 1, 65, 40, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66,
                    37, 1, 66, 40, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75,
                    1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 40, 1,
                    72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72,
                    77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 40,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67,
                    40, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 40, 1, 68, 71, 1,
                    68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69,
                    35, 1, 69, 36, 1, 69, 37, 1, 69, 40, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 40, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70,
                    75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 40,
                    1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1,
                    71, 35, 1, 64, 40, 1, 64, 39, 1, 82, 41, 1, 82, 42, 1, 82, 34, 1, 65,
                    35, 1, 65, 39, 1, 65, 41, 1, 65, 42, 1, 65, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 39, 1, 66, 41, 1, 66, 42, 1, 66, 71, 1, 66, 72, 1,
                    66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72,
                    36, 1, 72, 37, 1, 72, 39, 1, 72, 41, 1, 72, 42, 1, 72, 71, 1, 72, 72,
                    1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1,
                    72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 39, 1, 73, 41, 1, 73,
                    42, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
                    1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 39, 1, 67, 41, 1, 67, 42, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67,
                    74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37,
                    1, 68, 39, 1, 68, 41, 1, 68, 42, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1,
                    68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 39, 1, 69, 41, 1, 69, 42, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 39, 1, 70, 41, 1, 70, 42, 1, 70, 71, 1, 70, 72, 1, 70,
                    73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 39, 1, 71, 41, 1, 71, 42, 1, 71, 71, 1, 71, 72, 1,
                    71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 39, 1, 64,
                    41, 1, 64, 42, 1, 64, 2, 1, 11, 3, 1, 11, 10, 1, 11, 12, 1, 11, 13,
                    1, 11, 16, 1, 11, 59, 1, 11, 64, 1, 11, 65, 1, 11, 2, 1, 115, 3, 1,
                    115, 10, 1, 115, 12, 1, 115, 13, 1, 115, 16, 1, 115, 64, 1, 115, 65,
                    1, 115, 2, 1, 113, 3, 1, 113, 4, 1, 113, 5, 1, 113, 6, 1, 113, 7, 1,
                    113, 9, 1, 113, 10, 1, 113, 12, 1, 113, 13, 1, 113, 16, 1, 113, 59,
                    1, 113, 64, 1, 113, 65, 1, 113, 2, 1, 65, 3, 1, 65, 10, 1, 65, 12, 1,
                    65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65,
                    65, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16,
                    1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1,
                    66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66,
                    76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16,
                    1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1,
                    72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 73, 3, 1, 73, 10, 1, 73, 12,
                    1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1,
                    73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
                    74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 2, 1, 67, 3,
                    1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 18, 1, 67, 34, 1,
                    67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1, 67,
                    72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 2, 1, 68, 3,
                    1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 18, 1, 68, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68,
                    72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 2, 1, 69, 3,
                    1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 18, 1, 69, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69,
                    72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 2, 1, 70, 3,
                    1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70, 18, 1, 70, 34, 1,
                    70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70,
                    72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 2, 1, 71, 3,
                    1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1, 71, 18, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 2, 1, 64, 3,
                    1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 18, 1, 64, 35, 1,
                    64, 64, 1, 64, 65, 1, 64, 2, 1, 12, 3, 1, 12, 10, 1, 12, 12, 1, 12,
                    13, 1, 12, 16, 1, 12, 59, 1, 12, 64, 1, 12, 65, 1, 12, 3, 1, 102, 10,
                    1, 102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 65, 1, 102, 3, 1, 115, 4,
                    1, 115, 5, 1, 115, 6, 1, 115, 7, 1, 115, 9, 1, 115, 10, 1, 115, 12,
                    1, 115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 65, 1, 115, 3, 1, 14, 4,
                    1, 14, 5, 1, 14, 6, 1, 14, 7, 1, 14, 9, 1, 14, 10, 1, 14, 12, 1, 14,
                    13, 1, 14, 16, 1, 14, 59, 1, 14, 65, 1, 14, 31, 1, 98, 32, 1, 98, 38,
                    1, 98, 53, 1, 98, 54, 1, 98, 55, 1, 98, 56, 1, 98, 57, 1, 98, 58, 1,
                    98, 62, 1, 98, 79, 1, 98, 2, 1, 115, 3, 1, 115, 10, 1, 115, 12, 1,
                    115, 13, 1, 115, 16, 1, 115, 59, 1, 115, 64, 1, 115, 2, 1, 65, 3, 1,
                    65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65, 18, 1, 65, 34, 1, 65,
                    35, 1, 65, 59, 1, 65, 64, 1, 65, 2, 1, 66, 3, 1, 66, 10, 1, 66, 12,
                    1, 66, 13, 1, 66, 16, 1, 66, 18, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1,
                    66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66,
                    74, 1, 66, 75, 1, 66, 76, 1, 66, 2, 1, 72, 3, 1, 72, 10, 1, 72, 12,
                    1, 72, 13, 1, 72, 16, 1, 72, 18, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1,
                    72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 2, 1, 73, 3,
                    1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 18, 1, 73, 34, 1,
                    73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73,
                    72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78,
                    1, 73, 2, 1, 67, 3, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1,
                    67, 18, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67,
                    64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76,
                    1, 67, 2, 1, 68, 3, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1,
                    68, 18, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76,
                    1, 68, 2, 1, 69, 3, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1,
                    69, 18, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69,
                    64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76,
                    1, 69, 2, 1, 70, 3, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1,
                    70, 18, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1, 70,
                    64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76,
                    1, 70, 2, 1, 71, 3, 1, 71, 10, 1, 71, 12, 1, 71, 13, 1, 71, 16, 1,
                    71, 18, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71,
                    64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 2, 1, 64, 3, 1, 64, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1,
                    64, 18, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 3, 1, 102, 10, 1,
                    102, 12, 1, 102, 13, 1, 102, 16, 1, 102, 59, 1, 102, 3, 1, 15, 4, 1,
                    15, 5, 1, 15, 6, 1, 15, 7, 1, 15, 9, 1, 15, 10, 1, 15, 12, 1, 15, 13,
                    1, 15, 16, 1, 15, 59, 1, 15, 65, 1, 15, 3, 1, 119, 10, 1, 119, 12, 1,
                    119, 13, 1, 119, 16, 1, 119, 59, 1, 119, 55, 1, 17, 58, 1, 17, 55, 1,
                    18, 58, 1, 18, 55, 1, 19, 58, 1, 19, 55, 1, 20, 58, 1, 20, 55, 1, 21,
                    58, 1, 21, 55, 1, 22, 58, 1, 22, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1,
                    16, 7, 1, 16, 10, 1, 16, 12, 1, 16, 13, 1, 16, 16, 1, 16, 59, 1, 16,
                    3, 1, 65, 4, 1, 65, 5, 1, 65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1,
                    65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 3, 1, 66,
                    4, 1, 66, 5, 1, 66, 6, 1, 66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1,
                    66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66,
                    71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3,
                    1, 72, 4, 1, 72, 5, 1, 72, 6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72,
                    13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59,
                    1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1,
                    72, 77, 1, 72, 78, 1, 72, 3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7,
                    1, 73, 10, 1, 73, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73,
                    74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4,
                    1, 67, 5, 1, 67, 6, 1, 67, 7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67,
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
                    3, 1, 118, 10, 1, 118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 59, 1,
                    118, 3, 1, 13, 10, 1, 13, 12, 1, 13, 13, 1, 13, 16, 1, 13, 59, 1, 13,
                    65, 1, 13, 10, 1, 104, 12, 1, 104, 13, 1, 104, 16, 1, 104, 59, 1,
                    104, 10, 1, 23, 12, 1, 23, 13, 1, 23, 16, 1, 23, 59, 1, 23, 10, 1,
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
                    64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 12, 1, 106, 13, 1, 106, 16, 1,
                    106, 59, 1, 106, 12, 1, 120, 13, 1, 120, 16, 1, 120, 59, 1, 120, 64,
                    1, 120, 12, 1, 65, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1,
                    65, 64, 1, 65, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
                    36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 12, 1, 72, 13, 1, 72, 16, 1,
                    72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 12, 1, 73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 12,
                    1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 59, 1, 67, 64, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 12, 1, 69, 13, 1, 69,
                    16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 12, 1, 70, 13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 12, 1, 71, 13, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 12, 1, 64, 13,
                    1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 64, 1, 64, 12, 1, 24, 13, 1,
                    24, 16, 1, 24, 59, 1, 24, 12, 1, 121, 13, 1, 121, 16, 1, 121, 59, 1,
                    121, 64, 1, 121, 13, 1, 108, 16, 1, 108, 59, 1, 108, 13, 1, 25, 16,
                    1, 25, 59, 1, 25, 13, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1,
                    65, 13, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    59, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
                    72, 59, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72,
                    76, 1, 72, 77, 1, 72, 78, 1, 72, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35,
                    1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 13, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 13, 1,
                    68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 59, 1, 68,
                    71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 13,
                    1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1,
                    69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69,
                    13, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59,
                    1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1,
                    70, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    59, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 13, 1, 64, 16, 1, 64, 35, 1, 64, 59, 1, 64, 16, 1, 110, 59, 1,
                    110, 16, 1, 125, 59, 1, 125, 64, 1, 125, 16, 1, 28, 59, 1, 28, 64, 1,
                    28, 65, 1, 28, 16, 1, 29, 59, 1, 29, 64, 1, 29, 65, 1, 29, 14, 1, 65,
                    15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65, 64, 1, 65, 14,
                    1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1,
                    66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66,
                    75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1, 72, 34, 1, 72, 35,
                    1, 72, 36, 1, 72, 37, 1, 72, 59, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37,
                    1, 73, 59, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1,
                    73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14, 1, 67, 15, 1, 67,
                    16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64,
                    1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1,
                    67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68,
                    37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74,
                    1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69, 16, 1, 69, 34, 1,
                    69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69, 71, 1, 69,
                    72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 14, 1, 70, 15,
                    1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 59, 1,
                    70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
                    76, 1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 59, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 14, 1, 64, 15, 1, 64, 16, 1, 64,
                    35, 1, 64, 59, 1, 64, 64, 1, 64, 16, 1, 27, 59, 1, 27, 64, 1, 27, 65,
                    1, 27, 16, 1, 26, 59, 1, 26, 59, 1, 112, 65, 1, 112, 59, 1, 128, 65,
                    1, 128, 59, 1, 126, 65, 1, 126, 59, 1, 30, 65, 1, 30, 59, 1, 10, 65,
                    1, 10, 3, 1, 119, 10, 1, 119, 12, 1, 119, 13, 1, 119, 16, 1, 119, 65,
                    1, 119, 3, 1, 16, 4, 1, 16, 5, 1, 16, 6, 1, 16, 7, 1, 16, 10, 1, 16,
                    12, 1, 16, 13, 1, 16, 16, 1, 16, 65, 1, 16, 3, 1, 65, 4, 1, 65, 5, 1,
                    65, 6, 1, 65, 7, 1, 65, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1, 65,
                    34, 1, 65, 35, 1, 65, 65, 1, 65, 3, 1, 66, 4, 1, 66, 5, 1, 66, 6, 1,
                    66, 7, 1, 66, 10, 1, 66, 12, 1, 66, 13, 1, 66, 16, 1, 66, 34, 1, 66,
                    35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1, 72, 4, 1, 72, 5, 1, 72,
                    6, 1, 72, 7, 1, 72, 10, 1, 72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    3, 1, 73, 4, 1, 73, 5, 1, 73, 6, 1, 73, 7, 1, 73, 10, 1, 73, 12, 1,
                    73, 13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73,
                    65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76,
                    1, 73, 77, 1, 73, 78, 1, 73, 3, 1, 67, 4, 1, 67, 5, 1, 67, 6, 1, 67,
                    7, 1, 67, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35,
                    1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1,
                    67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 3, 1, 68, 4, 1, 68, 5, 1, 68, 6,
                    1, 68, 7, 1, 68, 10, 1, 68, 12, 1, 68, 13, 1, 68, 16, 1, 68, 34, 1,
                    68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 4, 1, 69, 5, 1,
                    69, 6, 1, 69, 7, 1, 69, 10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69,
                    34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72,
                    1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 4, 1,
                    70, 5, 1, 70, 6, 1, 70, 7, 1, 70, 10, 1, 70, 12, 1, 70, 13, 1, 70,
                    16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71,
                    1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1,
                    71, 4, 1, 71, 5, 1, 71, 6, 1, 71, 7, 1, 71, 10, 1, 71, 12, 1, 71, 13,
                    1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    3, 1, 64, 4, 1, 64, 5, 1, 64, 6, 1, 64, 7, 1, 64, 10, 1, 64, 12, 1,
                    64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 65, 1, 64, 3, 1, 118, 10, 1,
                    118, 12, 1, 118, 13, 1, 118, 16, 1, 118, 65, 1, 118, 10, 1, 104, 12,
                    1, 104, 13, 1, 104, 16, 1, 104, 65, 1, 104, 10, 1, 23, 12, 1, 23, 13,
                    1, 23, 16, 1, 23, 65, 1, 23, 10, 1, 65, 12, 1, 65, 13, 1, 65, 16, 1,
                    65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 10, 1, 66, 12, 1, 66, 13, 1, 66,
                    16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71,
                    1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 10, 1,
                    72, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72,
                    37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75,
                    1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 10, 1, 73, 12, 1, 73, 13, 1,
                    73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73,
                    71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77,
                    1, 73, 78, 1, 73, 10, 1, 67, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34, 1,
                    67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67,
                    73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 10, 1, 68, 12, 1, 68, 13,
                    1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 65, 1,
                    68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68,
                    10, 1, 69, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1,
                    69, 75, 1, 69, 76, 1, 69, 10, 1, 70, 12, 1, 70, 13, 1, 70, 16, 1, 70,
                    34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72,
                    1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 10, 1, 71, 12, 1,
                    71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71,
                    65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76,
                    1, 71, 10, 1, 64, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 65, 1,
                    64, 12, 1, 106, 13, 1, 106, 16, 1, 106, 65, 1, 106, 12, 1, 120, 13,
                    1, 120, 16, 1, 120, 64, 1, 120, 65, 1, 120, 12, 1, 65, 13, 1, 65, 16,
                    1, 65, 34, 1, 65, 35, 1, 65, 64, 1, 65, 65, 1, 65, 12, 1, 66, 13, 1,
                    66, 16, 1, 66, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 64, 1, 66,
                    65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 12, 1, 72, 13, 1, 72, 16, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1,
                    72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 12, 1, 73, 13,
                    1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1,
                    73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73,
                    76, 1, 73, 77, 1, 73, 78, 1, 73, 12, 1, 67, 13, 1, 67, 16, 1, 67, 34,
                    1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 64, 1, 67, 65, 1, 67, 71, 1,
                    67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 12, 1, 68,
                    13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 64,
                    1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68, 75, 1,
                    68, 76, 1, 68, 12, 1, 69, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35, 1, 69,
                    36, 1, 69, 37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73,
                    1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 12, 1, 70, 13, 1, 70, 16, 1,
                    70, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 64, 1, 70, 65, 1, 70,
                    71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 12,
                    1, 71, 13, 1, 71, 16, 1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 12, 1, 64, 13, 1, 64, 16, 1, 64, 35, 1, 64, 64,
                    1, 64, 65, 1, 64, 12, 1, 24, 13, 1, 24, 16, 1, 24, 65, 1, 24, 12, 1,
                    121, 13, 1, 121, 16, 1, 121, 64, 1, 121, 65, 1, 121, 13, 1, 108, 16,
                    1, 108, 65, 1, 108, 13, 1, 25, 16, 1, 25, 65, 1, 25, 13, 1, 65, 16,
                    1, 65, 34, 1, 65, 35, 1, 65, 65, 1, 65, 13, 1, 66, 16, 1, 66, 34, 1,
                    66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66,
                    73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 13, 1, 72, 16, 1, 72, 34,
                    1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1,
                    72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72,
                    13, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 65,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 13, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67,
                    36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74,
                    1, 67, 75, 1, 67, 76, 1, 67, 13, 1, 68, 16, 1, 68, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68,
                    74, 1, 68, 75, 1, 68, 76, 1, 68, 13, 1, 69, 16, 1, 69, 34, 1, 69, 35,
                    1, 69, 36, 1, 69, 37, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 13, 1, 70, 16, 1, 70, 34, 1, 70,
                    35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73,
                    1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 13, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71,
                    73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 13, 1, 64, 16, 1, 64, 35,
                    1, 64, 65, 1, 64, 16, 1, 110, 65, 1, 110, 16, 1, 125, 64, 1, 125, 65,
                    1, 125, 14, 1, 65, 15, 1, 65, 16, 1, 65, 34, 1, 65, 35, 1, 65, 64, 1,
                    65, 65, 1, 65, 14, 1, 66, 15, 1, 66, 16, 1, 66, 34, 1, 66, 35, 1, 66,
                    36, 1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73,
                    1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 14, 1, 72, 15, 1, 72, 16, 1,
                    72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72,
                    71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77,
                    1, 72, 78, 1, 72, 14, 1, 73, 15, 1, 73, 16, 1, 73, 34, 1, 73, 35, 1,
                    73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73,
                    73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 14,
                    1, 67, 15, 1, 67, 16, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 14, 1, 68, 15, 1, 68, 16, 1, 68, 34, 1, 68, 35,
                    1, 68, 36, 1, 68, 37, 1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 14, 1, 69, 15, 1, 69,
                    16, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 64, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 14, 1, 70, 15, 1, 70, 16, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 14, 1, 71, 15, 1, 71, 16, 1, 71, 34, 1,
                    71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71,
                    72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 14, 1, 64, 15,
                    1, 64, 16, 1, 64, 35, 1, 64, 64, 1, 64, 65, 1, 64, 16, 1, 26, 65, 1,
                    26, 21, 1, 133, 21, 1, 131, 59, 1, 130, 64, 1, 130, 64, 1, 32, 65, 1,
                    32, 65, 1, 31, 3, 1, 34, 64, 1, 34, 65, 1, 34, 3, 1, 65, 34, 1, 65,
                    35, 1, 65, 64, 1, 65, 65, 1, 65, 3, 1, 66, 34, 1, 66, 35, 1, 66, 36,
                    1, 66, 37, 1, 66, 64, 1, 66, 65, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1,
                    66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 3, 1, 72, 34, 1, 72, 35, 1, 72,
                    36, 1, 72, 37, 1, 72, 64, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73,
                    1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 3, 1,
                    73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 64, 1, 73, 65, 1, 73,
                    71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77,
                    1, 73, 78, 1, 73, 3, 1, 67, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1,
                    67, 64, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67,
                    75, 1, 67, 76, 1, 67, 3, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68, 37,
                    1, 68, 64, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1,
                    68, 75, 1, 68, 76, 1, 68, 3, 1, 69, 34, 1, 69, 35, 1, 69, 36, 1, 69,
                    37, 1, 69, 64, 1, 69, 65, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74,
                    1, 69, 75, 1, 69, 76, 1, 69, 3, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 64, 1, 70, 65, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 3, 1, 71, 34, 1, 71, 35, 1, 71, 36,
                    1, 71, 37, 1, 71, 64, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 3, 1, 64, 35, 1, 64, 64, 1, 64,
                    65, 1, 64, 65, 1, 104, 65, 1, 23, 34, 1, 65, 35, 1, 65, 65, 1, 65,
                    34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66, 65, 1, 66, 71, 1, 66, 72,
                    1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1,
                    72, 36, 1, 72, 37, 1, 72, 65, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72,
                    74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35,
                    1, 73, 36, 1, 73, 37, 1, 73, 65, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 65, 1, 67, 71, 1, 67, 72, 1, 67, 73,
                    1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1, 68, 36, 1,
                    68, 37, 1, 68, 65, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74, 1, 68,
                    75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 65,
                    1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1,
                    69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1, 70, 65, 1, 70, 71, 1, 70,
                    72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35,
                    1, 71, 36, 1, 71, 37, 1, 71, 65, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1,
                    71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1, 64, 65, 1, 64, 65, 1, 33,
                    65, 1, 104, 65, 1, 35, 27, 1, 145, 28, 1, 49, 29, 1, 49, 31, 1, 49,
                    33, 1, 49, 59, 1, 49, 60, 1, 49, 61, 1, 49, 64, 1, 49, 65, 1, 49, 70,
                    1, 49, 28, 1, 51, 29, 1, 51, 31, 1, 51, 33, 1, 51, 59, 1, 51, 60, 1,
                    51, 61, 1, 51, 64, 1, 51, 65, 1, 51, 70, 1, 51, 59, 1, 162, 64, 1,
                    162, 28, 1, 50, 29, 1, 50, 31, 1, 50, 33, 1, 50, 59, 1, 50, 60, 1,
                    50, 61, 1, 50, 64, 1, 50, 65, 1, 50, 70, 1, 50, 59, 1, 143, 64, 1,
                    143, 28, 1, 40, 29, 1, 40, 31, 1, 40, 33, 1, 40, 59, 1, 40, 64, 1,
                    40, 28, 1, 38, 29, 1, 38, 31, 1, 38, 33, 1, 38, 59, 1, 38, 64, 1, 38,
                    28, 1, 39, 29, 1, 39, 31, 1, 39, 33, 1, 39, 59, 1, 39, 64, 1, 39, 28,
                    1, 41, 29, 1, 41, 31, 1, 41, 33, 1, 41, 59, 1, 41, 64, 1, 41, 28, 1,
                    65, 29, 1, 65, 31, 1, 65, 33, 1, 65, 34, 1, 65, 35, 1, 65, 59, 1, 65,
                    64, 1, 65, 28, 1, 66, 29, 1, 66, 31, 1, 66, 33, 1, 66, 34, 1, 66, 35,
                    1, 66, 36, 1, 66, 37, 1, 66, 59, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1,
                    66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76, 1, 66, 28, 1, 72, 29, 1, 72,
                    31, 1, 72, 33, 1, 72, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 59,
                    1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1,
                    72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 28, 1, 73, 29, 1, 73, 31, 1, 73,
                    33, 1, 73, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 59, 1, 73, 64,
                    1, 73, 71, 1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1,
                    73, 77, 1, 73, 78, 1, 73, 28, 1, 67, 29, 1, 67, 31, 1, 67, 33, 1, 67,
                    34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 59, 1, 67, 64, 1, 67, 71,
                    1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 28, 1,
                    68, 29, 1, 68, 31, 1, 68, 33, 1, 68, 34, 1, 68, 35, 1, 68, 36, 1, 68,
                    37, 1, 68, 59, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68, 73, 1, 68, 74,
                    1, 68, 75, 1, 68, 76, 1, 68, 28, 1, 69, 29, 1, 69, 31, 1, 69, 33, 1,
                    69, 34, 1, 69, 35, 1, 69, 36, 1, 69, 37, 1, 69, 59, 1, 69, 64, 1, 69,
                    71, 1, 69, 72, 1, 69, 73, 1, 69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 28,
                    1, 70, 29, 1, 70, 31, 1, 70, 33, 1, 70, 34, 1, 70, 35, 1, 70, 36, 1,
                    70, 37, 1, 70, 59, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70,
                    74, 1, 70, 75, 1, 70, 76, 1, 70, 28, 1, 71, 29, 1, 71, 31, 1, 71, 33,
                    1, 71, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 59, 1, 71, 64, 1,
                    71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71,
                    28, 1, 64, 29, 1, 64, 31, 1, 64, 33, 1, 64, 35, 1, 64, 59, 1, 64, 64,
                    1, 64, 59, 1, 142, 64, 1, 142, 59, 1, 37, 64, 1, 37, 65, 1, 36, 65,
                    1, 42, 55, 1, 154, 59, 1, 149, 59, 1, 148, 55, 1, 154, 59, 1, 44, 64,
                    1, 44, 60, 1, 152, 60, 1, 150, 61, 1, 169, 55, 1, 154, 70, 1, 172,
                    70, 1, 170, 31, 1, 53, 32, 1, 53, 38, 1, 53, 46, 1, 53, 48, 1, 53,
                    49, 1, 53, 50, 1, 53, 51, 1, 53, 52, 1, 53, 53, 1, 53, 54, 1, 53, 55,
                    1, 53, 56, 1, 53, 57, 1, 53, 58, 1, 53, 61, 1, 53, 62, 1, 53, 34, 1,
                    65, 35, 1, 65, 60, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66, 37, 1, 66,
                    60, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74, 1, 66, 75, 1, 66, 76,
                    1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1, 72, 60, 1, 72, 71, 1,
                    72, 72, 1, 72, 73, 1, 72, 74, 1, 72, 75, 1, 72, 76, 1, 72, 77, 1, 72,
                    78, 1, 72, 34, 1, 73, 35, 1, 73, 36, 1, 73, 37, 1, 73, 60, 1, 73, 71,
                    1, 73, 72, 1, 73, 73, 1, 73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1,
                    73, 78, 1, 73, 34, 1, 67, 35, 1, 67, 36, 1, 67, 37, 1, 67, 60, 1, 67,
                    71, 1, 67, 72, 1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34,
                    1, 68, 35, 1, 68, 36, 1, 68, 37, 1, 68, 60, 1, 68, 71, 1, 68, 72, 1,
                    68, 73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69,
                    36, 1, 69, 37, 1, 69, 60, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1, 69, 74,
                    1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70, 37, 1,
                    70, 60, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74, 1, 70, 75, 1, 70,
                    76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1, 71, 60, 1, 71, 71,
                    1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71, 75, 1, 71, 76, 1, 71, 35, 1,
                    64, 60, 1, 64, 31, 1, 56, 32, 1, 56, 38, 1, 56, 46, 1, 56, 48, 1, 56,
                    49, 1, 56, 50, 1, 56, 51, 1, 56, 52, 1, 56, 53, 1, 56, 54, 1, 56, 55,
                    1, 56, 56, 1, 56, 57, 1, 56, 58, 1, 56, 61, 1, 56, 62, 1, 56, 65, 1,
                    179, 65, 1, 178, 31, 1, 58, 32, 1, 58, 38, 1, 58, 46, 1, 58, 48, 1,
                    58, 49, 1, 58, 50, 1, 58, 51, 1, 58, 52, 1, 58, 53, 1, 58, 54, 1, 58,
                    55, 1, 58, 56, 1, 58, 57, 1, 58, 58, 1, 58, 61, 1, 58, 62, 1, 58, 69,
                    1, 61, 82, 1, 61, 69, 1, 62, 82, 1, 62, 61, 1, 60, 64, 1, 60, 34, 1,
                    65, 35, 1, 65, 61, 1, 65, 64, 1, 65, 34, 1, 66, 35, 1, 66, 36, 1, 66,
                    37, 1, 66, 61, 1, 66, 64, 1, 66, 71, 1, 66, 72, 1, 66, 73, 1, 66, 74,
                    1, 66, 75, 1, 66, 76, 1, 66, 34, 1, 72, 35, 1, 72, 36, 1, 72, 37, 1,
                    72, 61, 1, 72, 64, 1, 72, 71, 1, 72, 72, 1, 72, 73, 1, 72, 74, 1, 72,
                    75, 1, 72, 76, 1, 72, 77, 1, 72, 78, 1, 72, 34, 1, 73, 35, 1, 73, 36,
                    1, 73, 37, 1, 73, 61, 1, 73, 64, 1, 73, 71, 1, 73, 72, 1, 73, 73, 1,
                    73, 74, 1, 73, 75, 1, 73, 76, 1, 73, 77, 1, 73, 78, 1, 73, 34, 1, 67,
                    35, 1, 67, 36, 1, 67, 37, 1, 67, 61, 1, 67, 64, 1, 67, 71, 1, 67, 72,
                    1, 67, 73, 1, 67, 74, 1, 67, 75, 1, 67, 76, 1, 67, 34, 1, 68, 35, 1,
                    68, 36, 1, 68, 37, 1, 68, 61, 1, 68, 64, 1, 68, 71, 1, 68, 72, 1, 68,
                    73, 1, 68, 74, 1, 68, 75, 1, 68, 76, 1, 68, 34, 1, 69, 35, 1, 69, 36,
                    1, 69, 37, 1, 69, 61, 1, 69, 64, 1, 69, 71, 1, 69, 72, 1, 69, 73, 1,
                    69, 74, 1, 69, 75, 1, 69, 76, 1, 69, 34, 1, 70, 35, 1, 70, 36, 1, 70,
                    37, 1, 70, 61, 1, 70, 64, 1, 70, 71, 1, 70, 72, 1, 70, 73, 1, 70, 74,
                    1, 70, 75, 1, 70, 76, 1, 70, 34, 1, 71, 35, 1, 71, 36, 1, 71, 37, 1,
                    71, 61, 1, 71, 64, 1, 71, 71, 1, 71, 72, 1, 71, 73, 1, 71, 74, 1, 71,
                    75, 1, 71, 76, 1, 71, 35, 1, 64, 61, 1, 64, 64, 1, 64, 69, 1, 63, 82,
                    1, 63, 31, 1, 57, 32, 1, 57, 38, 1, 57, 46, 1, 57, 48, 1, 57, 49, 1,
                    57, 50, 1, 57, 51, 1, 57, 52, 1, 57, 53, 1, 57, 54, 1, 57, 55, 1, 57,
                    56, 1, 57, 57, 1, 57, 58, 1, 57, 61, 1, 57, 62, 1, 57, 31, 1, 59, 32,
                    1, 59, 38, 1, 59, 46, 1, 59, 48, 1, 59, 49, 1, 59, 50, 1, 59, 51, 1,
                    59, 52, 1, 59, 53, 1, 59, 54, 1, 59, 55, 1, 59, 56, 1, 59, 57, 1, 59,
                    58, 1, 59, 61, 1, 59, 62, 1, 59, 61, 1, 168, 0, 1, 52, 19, 1, 52, 22,
                    1, 52, 24, 1, 52, 25, 1, 52, 31, 1, 52, 32, 1, 52, 38, 1, 52, 41, 1,
                    52, 43, 1, 52, 44, 1, 52, 45, 1, 52, 46, 1, 52, 48, 1, 52, 49, 1, 52,
                    50, 1, 52, 51, 1, 52, 52, 1, 52, 53, 1, 52, 54, 1, 52, 55, 1, 52, 56,
                    1, 52, 57, 1, 52, 58, 1, 52, 61, 1, 52, 62, 1, 52, 85, 1, 52, 31, 1,
                    55, 32, 1, 55, 38, 1, 55, 46, 1, 55, 48, 1, 55, 49, 1, 55, 50, 1, 55,
                    51, 1, 55, 52, 1, 55, 53, 1, 55, 54, 1, 55, 55, 1, 55, 56, 1, 55, 57,
                    1, 55, 58, 1, 55, 61, 1, 55, 62, 1, 55, 31, 1, 175, 32, 1, 175, 38,
                    1, 175, 46, 1, 175, 48, 1, 175, 49, 1, 175, 50, 1, 175, 51, 1, 175,
                    52, 1, 175, 53, 1, 175, 54, 1, 175, 55, 1, 175, 56, 1, 175, 57, 1,
                    175, 58, 1, 175, 61, 1, 175, 62, 1, 175, 31, 1, 173, 32, 1, 173, 38,
                    1, 173, 46, 1, 173, 48, 1, 173, 49, 1, 173, 50, 1, 173, 51, 1, 173,
                    52, 1, 173, 53, 1, 173, 54, 1, 173, 55, 1, 173, 56, 1, 173, 57, 1,
                    173, 58, 1, 173, 61, 1, 173, 62, 1, 173, 31, 1, 54, 32, 1, 54, 38, 1,
                    54, 46, 1, 54, 48, 1, 54, 49, 1, 54, 50, 1, 54, 51, 1, 54, 52, 1, 54,
                    53, 1, 54, 54, 1, 54, 55, 1, 54, 56, 1, 54, 57, 1, 54, 58, 1, 54, 61,
                    1, 54, 62, 1, 54, 0, 1, 43, 19, 1, 43, 22, 1, 43, 24, 1, 43, 25, 1,
                    43, 43, 1, 43, 44, 1, 43, 45, 1, 43, 85, 1, 43, 61, 1, 158, 61, 1,
                    46, 64, 1, 46, 61, 1, 157, 0, 1, 45, 19, 1, 45, 22, 1, 45, 24, 1, 45,
                    25, 1, 45, 43, 1, 45, 44, 1, 45, 45, 1, 45, 85, 1, 45, 61, 1, 165,
                    64, 1, 165, 61, 1, 163, 64, 1, 163, 61, 1, 48, 64, 1, 48, 0, 1, 47,
                    19, 1, 47, 22, 1, 47, 24, 1, 47, 25, 1, 47, 43, 1, 47, 44, 1, 47, 45,
                    1, 47, 85, 1, 47, 0, 1, 1, 19, 1, 1, 22, 1, 1, 24, 1, 1, 25, 1, 1,
                    43, 1, 1, 44, 1, 1, 45, 1, 1, 85, 1, 1, 0, 1, 2, 19, 1, 2, 22, 1, 2,
                    24, 1, 2, 25, 1, 2, 43, 1, 2, 44, 1, 2, 45, 1, 2, 85, 1, 2, 0, 1, 3,
                    19, 1, 3, 22, 1, 3, 24, 1, 3, 25, 1, 3, 43, 1, 3, 44, 1, 3, 45, 1, 3,
                    85, 1, 3, 0, 1, 4, 19, 1, 4, 22, 1, 4, 24, 1, 4, 25, 1, 4, 43, 1, 4,
                    44, 1, 4, 45, 1, 4, 85, 1, 4, 0, 1, 5, 19, 1, 5, 22, 1, 5, 24, 1, 5,
                    25, 1, 5, 43, 1, 5, 44, 1, 5, 45, 1, 5, 85, 1, 5, 0, 1, 6, 19, 1, 6,
                    22, 1, 6, 24, 1, 6, 25, 1, 6, 43, 1, 6, 44, 1, 6, 45, 1, 6, 85, 1, 6,
                    0, 1, 7, 19, 1, 7, 22, 1, 7, 24, 1, 7, 25, 1, 7, 43, 1, 7, 44, 1, 7,
                    45, 1, 7, 85, 1, 7, 0, 1, 8, 19, 1, 8, 22, 1, 8, 24, 1, 8, 25, 1, 8,
                    43, 1, 8, 44, 1, 8, 45, 1, 8, 85, 1, 8, 0, 1, 9, 19, 1, 9, 22, 1, 9,
                    24, 1, 9, 25, 1, 9, 43, 1, 9, 44, 1, 9, 45, 1, 9, 85, 1, 9, 85, 1, 0,
                ];
                static REDUCE_OFFSETS: &[u32] = &[
                    0, 0, 0, 33, 33, 33, 168, 168, 168, 171, 171, 171, 297, 432, 567,
                    702, 837, 972, 972, 975, 975, 975, 984, 984, 984, 984, 990, 993, 993,
                    1119, 1119, 1152, 1152, 1191, 1191, 1317, 1443, 1446, 1452, 1452,
                    1464, 1470, 1470, 1482, 1485, 1485, 1491, 1491, 1500, 1500, 1536,
                    1536, 1578, 1578, 1704, 1704, 1830, 1830, 1872, 1872, 1908, 1908,
                    1944, 1944, 1980, 1980, 2016, 2016, 2052, 2052, 2187, 2187, 2322,
                    2322, 2355, 2355, 2394, 2394, 2427, 2427, 2460, 2460, 2493, 2493,
                    2526, 2526, 2526, 2535, 2535, 2661, 2661, 2694, 2694, 2733, 2733,
                    2739, 2739, 2772, 2772, 2811, 2811, 2844, 2844, 2877, 2877, 2910,
                    2910, 2943, 3078, 3078, 3213, 3216, 3216, 3222, 3222, 3231, 3231,
                    3267, 3267, 3309, 3309, 3351, 3351, 3387, 3387, 3423, 3423, 3459,
                    3459, 3495, 3495, 3531, 3531, 3666, 3792, 3795, 3795, 3804, 3804,
                    3837, 3837, 3876, 3876, 3915, 3915, 3948, 3948, 3981, 3981, 4014,
                    4014, 4047, 4047, 4080, 4080, 4086, 4086, 4086, 4095, 4095, 4128,
                    4128, 4167, 4167, 4206, 4206, 4239, 4239, 4272, 4272, 4305, 4305,
                    4338, 4338, 4371, 4371, 4377, 4377, 4386, 4386, 4401, 4401, 4440,
                    4440, 4485, 4485, 4530, 4530, 4569, 4569, 4608, 4608, 4647, 4647,
                    4686, 4686, 4725, 4725, 4737, 4764, 4788, 4788, 4830, 4830, 4863,
                    4863, 4920, 4920, 4983, 4983, 5046, 5046, 5103, 5103, 5160, 5160,
                    5217, 5217, 5274, 5274, 5331, 5331, 5361, 5388, 5406, 5406, 5442,
                    5478, 5478, 5511, 5511, 5535, 5535, 5568, 5568, 5625, 5625, 5688,
                    5688, 5751, 5751, 5808, 5808, 5865, 5865, 5922, 5922, 5979, 5979,
                    6036, 6036, 6066, 6084, 6084, 6084, 6120, 6138, 6144, 6144, 6150,
                    6150, 6156, 6156, 6162, 6162, 6168, 6168, 6174, 6174, 6174, 6174,
                    6204, 6204, 6240, 6240, 6300, 6300, 6366, 6366, 6432, 6432, 6492,
                    6492, 6552, 6552, 6612, 6612, 6672, 6672, 6732, 6732, 6765, 6783,
                    6804, 6804, 6819, 6819, 6834, 6834, 6855, 6855, 6900, 6900, 6951,
                    6951, 7002, 7002, 7047, 7047, 7092, 7092, 7137, 7137, 7182, 7182,
                    7227, 7227, 7245, 7257, 7257, 7257, 7272, 7272, 7293, 7293, 7338,
                    7338, 7389, 7389, 7440, 7440, 7485, 7485, 7530, 7530, 7575, 7575,
                    7620, 7620, 7665, 7665, 7683, 7695, 7695, 7710, 7719, 7719, 7728,
                    7728, 7743, 7743, 7782, 7782, 7827, 7827, 7872, 7872, 7911, 7911,
                    7950, 7950, 7989, 7989, 8028, 8028, 8067, 8067, 8079, 8085, 8085,
                    8085, 8094, 8106, 8118, 8118, 8139, 8139, 8184, 8184, 8235, 8235,
                    8286, 8286, 8331, 8331, 8376, 8376, 8421, 8421, 8466, 8466, 8511,
                    8511, 8529, 8541, 8547, 8547, 8553, 8553, 8559, 8559, 8565, 8571,
                    8577, 8595, 8595, 8595, 8595, 8625, 8625, 8661, 8661, 8721, 8721,
                    8787, 8787, 8853, 8853, 8913, 8913, 8973, 8973, 9033, 9033, 9093,
                    9093, 9153, 9153, 9186, 9204, 9204, 9219, 9219, 9234, 9234, 9255,
                    9255, 9300, 9300, 9351, 9351, 9402, 9402, 9447, 9447, 9492, 9492,
                    9537, 9537, 9582, 9582, 9627, 9627, 9645, 9657, 9657, 9657, 9672,
                    9672, 9693, 9693, 9738, 9738, 9789, 9789, 9840, 9840, 9885, 9885,
                    9930, 9930, 9975, 9975, 10020, 10020, 10065, 10065, 10083, 10095,
                    10095, 10110, 10119, 10119, 10128, 10128, 10143, 10143, 10182, 10182,
                    10227, 10227, 10272, 10272, 10311, 10311, 10350, 10350, 10389, 10389,
                    10428, 10428, 10467, 10467, 10479, 10485, 10485, 10485, 10494, 10494,
                    10515, 10515, 10560, 10560, 10611, 10611, 10662, 10662, 10707, 10707,
                    10752, 10752, 10797, 10797, 10842, 10842, 10887, 10887, 10905, 10911,
                    10911, 10911, 10914, 10914, 10914, 10917, 10917, 10923, 10923, 10923,
                    10923, 10923, 10929, 10932, 10932, 10932, 10932, 10932, 10932, 10941,
                    10941, 10956, 10956, 10995, 10995, 11040, 11040, 11085, 11085, 11124,
                    11124, 11163, 11163, 11202, 11202, 11241, 11241, 11280, 11280, 11292,
                    11295, 11295, 11298, 11298, 11307, 11307, 11340, 11340, 11379, 11379,
                    11418, 11418, 11451, 11451, 11484, 11484, 11517, 11517, 11550, 11550,
                    11583, 11583, 11589, 11589, 11592, 11592, 11595, 11598, 11601, 11601,
                    11601, 11601, 11631, 11631, 11631, 11631, 11661, 11661, 11667, 11667,
                    11697, 11703, 11721, 11721, 11739, 11739, 11757, 11757, 11775, 11775,
                    11799, 11799, 11847, 11847, 11901, 11901, 11955, 11955, 12003, 12003,
                    12051, 12051, 12099, 12099, 12147, 12147, 12195, 12195, 12216, 12222,
                    12228, 12228, 12231, 12231, 12231, 12231, 12231, 12234, 12234, 12240,
                    12243, 12246, 12246, 12246, 12252, 12252, 12255, 12255, 12258, 12258,
                    12261, 12264, 12264, 12267, 12267, 12270, 12270, 12270, 12270, 12321,
                    12321, 12321, 12321, 12330, 12330, 12363, 12363, 12402, 12402, 12441,
                    12441, 12474, 12474, 12507, 12507, 12540, 12540, 12573, 12573, 12606,
                    12606, 12612, 12612, 12612, 12612, 12612, 12612, 12663, 12666, 12669,
                    12669, 12720, 12720, 12720, 12720, 12726, 12732, 12732, 12732, 12738,
                    12738, 12750, 12750, 12786, 12786, 12828, 12828, 12870, 12870, 12906,
                    12906, 12942, 12942, 12978, 12978, 13014, 13014, 13050, 13050, 13059,
                    13059, 13065, 13065, 13116, 13116, 13116, 13167, 13170, 13170, 13251,
                    13302, 13353, 13353, 13404, 13455, 13482, 13482, 13485, 13485, 13485,
                    13491, 13494, 13494, 13494, 13521, 13521, 13521, 13527, 13527, 13527,
                    13533, 13539, 13539, 13566, 13566, 13566, 13566, 13566, 13593, 13593,
                    13620, 13620, 13647, 13647, 13674, 13674, 13701, 13701, 13728, 13755,
                    13782, 13809, 13812,
                ];
                static SHIFT_TERM_FOLDS: &[u32] = &[
                    9, 16777313, 149, 16777396, 1643, 16777313, 3864, 16777345, 4267,
                    16777360, 4484, 16777345, 4487, 16777369, 4489, 16777369, 4515,
                    16777369,
                ];
                let mut shift_term_fold_cursor = 0usize;
                static SHIFT_NONTERM_FOLDS: &[u32] = &[
                    1, 16777311, 13, 16777315, 21, 16777398, 26, 33554615, 27, 16777401,
                    281, 16777330, 313, 16777317, 316, 16777330, 320, 16777315, 325,
                    16777330, 357, 16777317, 360, 16777332, 398, 33554549, 400, 33620068,
                    404, 16777319, 439, 16777321, 478, 16777323, 513, 16777325, 515,
                    16777338, 520, 16777340, 552, 33620091, 556, 16777327, 558, 16777343,
                    560, 16777332, 598, 33554549, 600, 33620068, 604, 16777319, 639,
                    16777321, 678, 16777323, 713, 16777325, 715, 16777338, 720, 16777340,
                    752, 33620091, 756, 16777348, 759, 16777350, 765, 33620103, 766,
                    16777352, 801, 16777319, 836, 33620105, 837, 16777319, 840, 16777354,
                    843, 16777377, 847, 16777356, 883, 33554573, 884, 33620107, 886,
                    16777362, 890, 33620115, 893, 16777367, 897, 16777382, 904, 16777387,
                    959, 16777392, 996, 33620145, 998, 33554599, 1002, 16777390, 1005,
                    16777371, 1009, 33620124, 1010, 16777375, 1012, 16777380, 1014,
                    16777377, 1016, 33620128, 1017, 33554528,
                ];
                let mut shift_nonterm_fold_cursor = 0usize;
                let num_rules = 190usize;
                let mut rules = Vec::with_capacity(num_rules);
                for i in 0..num_rules {
                    let lhs = NonTerminals::from_usize(RULE_NAMES[i] as usize);
                    rules
                        .push(::rusty_lr::parser::table::RuleInfo {
                            lhs,
                            len: RULE_LENGTHS[i] as usize,
                        });
                }
                let num_states = 781usize;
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
                static CHAIN_STATE_META: &[u16] = &[
                    253, 254, 3, 529, 530, 2, 543, 544, 2, 593, 594, 2, 597, 598, 2, 607,
                    608, 3, 642, 643, 5, 646, 647, 2, 650, 651, 2, 692, 693, 2, 744, 745,
                    2, 753, 754, 2,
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
        