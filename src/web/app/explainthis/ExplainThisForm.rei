[@deriving (show({ with_path: false }), sexp, yojson)]
type list_examples =
  | Int
  | Tuple
  | Cons1
  | Cons2;
[@deriving (show({ with_path: false }), sexp, yojson)]
type typfun_examples =
  | Basic
  | Multi;
[@deriving (show({ with_path: false }), sexp, yojson)]
type fun_examples =
  | Basic
  | Wild
  | IntLit
  | SIntLit
  | FloatLit
  | BoolLit
  | StrLit
  | Triv
  | ListNil
  | ListLit
  | ConsHd
  | ConsSnd
  | VarIncr
  | VarAnd
  | TupLabel
  | Tuple2
  | Tuple3
  | Ctr
  | Ap;
[@deriving (show({ with_path: false }), sexp, yojson)]
type let_examples =
  | Basic
  | Wild
  | IntLit
  | FloatLit
  | BoolLit
  | StrLit
  | Triv
  | ListNil
  | ListLit
  | ConsHd
  | ConsSnd
  | Var
  | TupLabel
  | Tuple2
  | Tuple3
  | Ctr
  | Ap;
[@deriving (show({ with_path: false }), sexp, yojson)]
type filter_action_examples =
  | Step
  | Eval
  | Hide
  | Stop;
[@deriving (show({ with_path: false }), sexp, yojson)]
type filter_selector_examples =
  | Exp
  | Val;
[@deriving (show({ with_path: false }), sexp, yojson)]
type numeric_bin_op_examples =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThanTrue
  | LessThanFalse
  | LessThanEqualLess
  | LessThanEqualEqual
  | LessThanEqualFalse
  | GreaterThanTrue
  | GreaterThanFalse
  | GreaterThanEqualGreater
  | GreaterThanEqualEqual
  | GreaterThanEqualFalse;
[@deriving (show({ with_path: false }), sexp, yojson)]
type example_id =
  | RecTyp
  | RecTypFunction
  | Deferral
  | List(list_examples)
  | TypFun(typfun_examples)
  | Fun(fun_examples)
  | Label1
  | Label2
  | Label3
  | Dot1
  | Dot2
  | DotTyp
  | Fix2
  | Tuple1
  | Tuple2
  | TupleLabeled1
  | TupleLabeled2
  | TupleLabeled3
  | TupleExtension1
  | TupleExtension2
  | TupleExtension3
  | Let(let_examples)
  | Theorem
  | Forall
  | Yes
  | UseExp1
  | TypFunAp
  | TypFunAp2
  | TypAbsTyp1
  | TypAbsTyp2
  | TypParamAp1
  | TypParamAp2
  | DeferredTypParamAp
  | ParamTyAlias1
  | ParamTyAlias2
  | FunAp
  | ConAp
  | LivelitAp
  | DeferredAp
  | IfTrue
  | IfFalse
  | SeqBasic
  | SeqTest
  | TestTrue
  | TestFalse
  | HintedTestTrue
  | HintedTestFalse
  | IntUnaryMinus
  | Int(numeric_bin_op_examples)
  | Float(numeric_bin_op_examples)
  | FloatEqualFalse
  | FloatEqualTrue
  | PolyEqualFalse
  | PolyEqualTrue
  | PolyNotEqualTrue
  | PolyNotEqualFalse
  | AndFalse
  | AndTrue
  | OrFalse
  | OrTrue
  | CaseWildSimple
  | CaseWildTuple
  | CaseInt
  | CaseBool
  | VoidAbsurd
  | Pipeline1
  | Filter(filter_action_examples)
  | FilterSelector(filter_selector_examples)
  | Undefined1
  | Undefined2
  | Asc1
  | Asc2
  | Asc3
  | Module1
  | ModLet1
  | ModType1
  | Sig1
  | SigLet1
  | SigTypeAbstract1
  | SigType1
  | SigModule1
  | ModuleKeyword1
  | ModuleKeywordDecl1
  | ModuleDotTyp1
  | ModuleDotExp1;
type example = {
  sub_id: example_id,
  term: Core.Lazy.t(Haz3lcore.Segment.t),
  message: string,
};
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type pat_sub_form_id =
  | Base
  | EmptyHole
  | MultiHole
  | Wild
  | SInt
  | Int
  | Float
  | Bool
  | String
  | Triv
  | ListNil
  | ListLit
  | ListCons
  | Var
  | TupLabel
  | Tuple
  | Tuple2
  | Tuple3
  | Ctr
  | ApFunc
  | ApCons;
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type form_id =
  | Derivation
  | EmptyHoleExp
  | MultiHoleExp
  | TrivExp
  | UndefinedExp
  | DeferralExp
  | BoolExp
  | IntExp
  | SIntExp
  | NatExp
  | FloatExp
  | StringExp
  | VarExp
  | CtrExp
  | ListExp
  | ConsExp
  | ListConcatExp
  | TypFunctionExp
  | FunctionExp(pat_sub_form_id)
  | LabeledExp
  | DotExp
  | TupleExp
  | Tuple2Exp
  | Tuple3Exp
  | LetExp(pat_sub_form_id)
  | FixExp(pat_sub_form_id)
  | TheoremExp
  | TypFunApExp
  | FunApExp
  | ConApExp
  | DeferredApExp
  | LivelitApExp
  | LivelitName
  | IfExp
  | SeqExp
  | UseExp
  | TestExp
  | HintedTestExp
  | UnOpExp(Language.Operators.op_un)
  | BinOpExp(Language.Operators.op_bin)
  | CaseExp
  | TyAliasExp
  | ParamTyAliasExp
  | EmptyHolePat
  | MultiHolePat
  | WildPat
  | IntPat
  | SIntPat
  | FloatPat
  | BoolPat
  | StrPat
  | TrivPat
  | VarPat
  | CtrPat
  | ListLitPat
  | ListNilPat
  | ConsPat
  | Cons2Pat
  | LabeledPat
  | TuplePat
  | Tuple2Pat
  | Tuple3Pat
  | ApFuncPat
  | ApConsPat
  | TypAnnPat
  | EmptyHoleTyp
  | MultiHoleTyp
  | IntTyp
  | SIntTyp
  | NatTyp
  | FloatTyp
  | BoolTyp
  | StrTyp
  | VoidTyp
  | VarTyp
  | ListTyp
  | PolyTyp
  | TypAbsTyp
  | TypParamApTyp
  | DeferredTypParamApTyp
  | DeferralTyp
  | TypArgsTyp
  | RecTyp
  | ArrowTyp
  | Arrow3Typ
  | LabeledTyp
  | TupleTyp
  | Tuple0Typ
  | Tuple2Typ
  | Tuple3Typ
  | DotTyp
  | Label
  | ForallExp
  | LabelledSumTyp
  | SumTypUnaryConstructorDef
  | SumTypNullaryConstructorDef
  | EmptyHoleTPat
  | MultiHoleTPat
  | VarTPat
  | ParamTPat
  | TupleTPat
  | PipelineExp
  | FilterExp(Language.FilterAction.t)
  | FilterUnresolved
  | FilterAction
  | FilterSelector(Language.FilterSelector.t)
  | AscExp
  | TupleExtensionExp
  | ModuleExp
  | ModLetDecl
  | ModTypeDecl
  | SigTyp
  | SigLetDecl
  | SigTypeAbstractDecl
  | SigTypeDecl
  | SigModuleDecl
  | ModuleKeywordExp
  | ModuleKeywordDecl
  | ModuleRefTyp
  | ModuleDotTyp
  | ModuleMember
  | ModuleDotExp;
type form = {
  id: form_id,
  syntactic_form: Haz3lcore.Segment.t,
  colorings: list((Haz3lcore.Id.t, Haz3lcore.Id.t)),
  expandable_id: option((Haz3lcore.Id.t, Haz3lcore.Segment.t)),
  explanation: string,
  examples: list(example),
};
[@deriving (show({ with_path: false }), sexp, yojson, enumerate)]
type group_id = form_id;
type group = {
  id: group_id,
  forms: list(form),
};
let singleton: form => group;
module Simple: {
  type t = {
    group_id,
    form_id,
    abstract: (Haz3lcore.Segment.t, list((Haz3lcore.Id.t, Haz3lcore.Id.t))),
    explanation: string,
    examples: list(example),
  };
  let to_group: t => group;
  let mk_2:
    (
      (string, Haz3lcore.Id.t),
      (string, Haz3lcore.Id.t),
      (Haz3lcore.Piece.t, Haz3lcore.Piece.t) => Haz3lcore.Segment.t
    ) =>
    (Haz3lcore.Segment.t, list((Haz3lcore.Id.t, Haz3lcore.Id.t)));
};
