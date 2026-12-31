[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type atomic_form =
  | Var
  | DrvVar
  | ExplicitHole
  | ImplicitHoleMarker
  | ConcaveHoleMarker
  | LLMHole
  | Wild
  | String
  | QuotedLabel
  | IntLit
  | FloatLit
  | BoolLit
  | LivelitName
  | ProjectorInvoke
  | UndefinedLit
  | EmptyList
  | EmptyTuple
  | EmptyModule
  | Deferral
  | TyVar
  | TyVarP
  | Ctr
  | MPatName
  | LabelName
  | Type
  | InfixDelimiterPrefix;
[@deriving (show({ with_path: false }), sexp, yojson, eq, enumerate)]
type family =
  | TypeArrow
  | CellJoin
  | Plus
  | Minus
  | Times
  | Power
  | FPower
  | Divide
  | Equals
  | StringConcat
  | Lt
  | Gt
  | NotEquals
  | Gte
  | Lte
  | FPlus
  | FMinus
  | FTimes
  | FDivide
  | FEquals
  | FLt
  | FGt
  | FNotEquals
  | FGte
  | FLte
  | LogicalAnd
  | LogicalOrLegacy
  | LogicalOr
  | ListConcat
  | Cons
  | TypeAsc
  | TupleLabeled
  | Dot
  | DoubleDot
  | TupleExtension
  | Not
  | SumSingle
  | UnaryMinus
  | Comma
  | ListLit
  | Parens
  | ApEmpty
  | Ap
  | ApExpTyp
  | Case
  | Test
  | HintedTest
  | Fun
  | Fix
  | TypFun
  | TypAbs
  | Poly
  | Forall
  | Rec
  | Rule
  | Pipeline
  | FilterHide
  | FilterEval
  | FilterPause
  | FilterDebug
  | Use
  | OfProp
  | OfCtx
  | OfJdmt
  | OfAlfaExp
  | OfAlfaTyp
  | OfAlfaPat
  | OfAlfaTPat
  | Subst
  | Glb
  | Val
  | Eval
  | Entail
  | UnaryEntail
  | Consistent
  | MatchedArrow
  | MatchedProd
  | MatchedSum
  | Valid
  | Syn
  | And
  | Impl
  | If
  | Let
  | Theorem
  | TypeAlias
  | ModBody
  | ModLet
  | SigTypeAbstract
  | ModType
  | ModuleExp
  | ModuleMod
  | SigLet
  | SigModule;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Compound(family)
  | Tok(Token.t)
  | TokInfix(Token.t);
let by_family: (family => 'a, family) => 'a;
let arity: t => int;
let label_of_family: family => FormLabel.t;
let label_of: t => FormLabel.t;
let has_label_of: (t, family) => bool;
let delims: list(Token.t);
/* Includes the empty prefix and an exact spelling. */
let is_delimiter_prefix: string => bool;
let bin_op_to_string: Operators.op_bin => Token.t;
