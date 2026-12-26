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
  | ExplicitNonlabel
  | TyVar
  | TyVarP
  | Ctr
  | MPatName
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
  | Quote
  | Unquote
  | ProofOf
  | ProofObject
  | HintedTest
  | Fun
  | Fix
  | TypFun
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
  | LetBind
  | Index
  | Assign
  | Bind
  | Theorem
  | TypeAlias
  | ModBody
  | ModLet
  /* SigTypeAbstract precedes ModType: `type` typed in a signature expands to
     the bare form (Form.Expansion takes the first family that matches); `=`
     then upgrades it (Insert.upgrade_bare_sig_type). */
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
let label_of_family: family => Label.t;
let label_of: t => Label.t;
let has_label_of: (t, family) => bool;
let delims: list(Token.t);
let bin_op_to_string: Operators.op_bin => Token.t;
