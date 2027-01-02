[@deriving (show({ with_path: false }), sexp, eq)]
type filter_action =
  | Pause
  | Debug
  | Hide
  | Eval;
let gen_filter_action: QCheck.Gen.t(filter_action);
let arb_filter_action: QCheck.arbitrary(filter_action);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_bin_float =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual
  | Equals
  | NotEquals;
let gen_op_bin_float: QCheck.Gen.t(op_bin_float);
let arb_op_bin_float: QCheck.arbitrary(op_bin_float);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_bin_bool =
  | And
  | Or;
let gen_op_bin_bool: QCheck.Gen.t(op_bin_bool);
let arb_op_bin_bool: QCheck.arbitrary(op_bin_bool);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_bin_int =
  | Plus
  | Minus
  | Times
  | Power
  | Divide
  | LessThan
  | LessThanOrEqual
  | GreaterThan
  | GreaterThanOrEqual;
let gen_op_bin_int: QCheck.Gen.t(op_bin_int);
let arb_op_bin_int: QCheck.arbitrary(op_bin_int);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_bin_string =
  | Concat;
let gen_op_bin_string: QCheck.Gen.t(op_bin_string);
let arb_op_bin_string: QCheck.arbitrary(op_bin_string);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_bin_poly =
  | Equals
  | NotEquals;
let gen_op_bin_poly: QCheck.Gen.t(op_bin_poly);
let arb_op_bin_poly: QCheck.arbitrary(op_bin_poly);
[@deriving (show({ with_path: false }), sexp, eq)]
type bin_op =
  | IntOp(op_bin_int)
  | FloatOp(op_bin_float)
  | StringOp(op_bin_string)
  | BoolOp(op_bin_bool)
  | PolyOp(op_bin_poly);
let gen_bin_op: QCheck.Gen.t(bin_op);
let arb_bin_op: QCheck.arbitrary(bin_op);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_un_int =
  | Minus;
let gen_op_un_int: QCheck.Gen.t(op_un_int);
let arb_op_un_int: QCheck.arbitrary(op_un_int);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_un_bool =
  | Not;
let gen_op_un_bool: QCheck.Gen.t(op_un_bool);
let arb_op_un_bool: QCheck.arbitrary(op_un_bool);
[@deriving (show({ with_path: false }), sexp, eq)]
type op_un =
  | Int(op_un_int)
  | Bool(op_un_bool);
let gen_op_un: QCheck.Gen.t(op_un);
let arb_op_un: QCheck.arbitrary(op_un);
[@deriving (show({ with_path: false }), sexp, eq)]
type typ_provenance =
  | Internal
  | EmptyHole;
let gen_typ_provenance: QCheck.Gen.t(typ_provenance);
let arb_typ_provenance: QCheck.arbitrary(typ_provenance);
/* A label as the parser reads it: a name, quoted or not, a `_`, a `?`, or a
   token of another sort (the `1` of `(1="hello")`), which reads as an invalid
   label */
type label_token =
  | LabelName(string)
  | NonLabel
  | LabelHole
  | IllSortedLabel(string);
[@deriving (show({ with_path: false }), sexp, eq)]
type tpat =
  | InvalidTPat(string)
  | EmptyHoleTPat
  | BinHoleTPat(tpat, tpat)
  | VarTPat(string)
  | ParamTPat(string, list(tpat))
  | TupleTPat(list(tpat))
  | ParenTPat(tpat);
type typ =
  | ParenTyp(typ)
  | IntType
  | SIntType
  | StringType
  | FloatType
  | BoolType
  | NatType
  | VoidType
  | SumTyp(sumtype)
  | UnknownType(typ_provenance)
  | TupleType(list(typ))
  | ArrayType(typ)
  | ArrowType(typ, typ)
  | PathLiteral(Language.Atom.t)
  | PathInst(typ, typ)
  | PathAsc(typ, typ)
  | TypParamAp(typ, typ)
  | TypTuple(list(typ))
  | BinHoleTyp(typ, typ)
  | TypVar(string)
  | InvalidTyp(string)
  | PolyType(tpat, typ)
  | TypAbsType(tpat, typ)
  | RecType(tpat, typ)
  | LabelType(string)
  | ExplicitNonlabelType
  | TupLabelType(typ, typ)
  | IndicationTyp(typ)
  | ModuleProjection(typ, typ)
  | ProdProjection(typ, typ)
  | ProdExtension(typ, typ)
  | Sig(list(sig_item))
and sumterm =
  | Variant(string, option(typ))
  | BadEntry(typ)
and sumtype = list(sumterm)
and pat =
  | ParenPat(pat)
  | AscPat(pat, typ)
  | EmptyHolePat
  | BinHolePat(pat, pat)
  | WildPat
  | AtomPat(Language.Atom.t)
  | VarPat(string)
  | ConstructorPat(string, option(option(typ)))
  | TuplePat(list(pat))
  | ConsPat(pat, pat)
  | ListPat(list(pat))
  | QualifiedPat(exp, pat)
  | ApPat(pat, pat)
  | TypeParamsPat(pat, tpat)
  | InvalidPat(string)
  | TupLabelPat(pat, pat)
  | LabelPat(string)
  | IndicationPat(pat)
  | ExplicitNonlabelPat
and exp =
  | ParenExp(exp)
  | Atom(Language.Atom.t)
  | Var(string)
  | LivelitName(string)
  | Constructor(string, option(option(typ)))
  | ListExp(list(exp))
  | TupleExp(list(exp))
  | BinExp(exp, bin_op, exp)
  | UnOp(op_un, exp)
  | Let(pat, exp, exp)
  | Theorem(pat, exp, exp)
  | Fun(pat, exp, option(string))
  | ForallExp(pat, exp)
  | CaseExp(exp, list((pat, exp)))
  | Label(string)
  | ExplicitNonlabel
  | TupLabel(exp, exp)
  | Dot(exp, exp)
  | ApExp(exp, exp)
  | PipelineExp(exp, exp)
  | FixF(pat, exp)
  | Asc(exp, typ)
  | EmptyHole
  | BinHole(exp, exp)
  | Filter(filter_action, exp, exp)
  | BuiltinFun(string)
  | Undefined
  | Seq(exp, exp)
  | Test(exp)
  | HintedTest(exp, exp)
  | Deferral
  | TypFun(tpat, exp)
  | Cons(exp, exp)
  | ListConcat(exp, exp)
  | If(exp, exp, exp)
  | InvalidExp(string)
  | TypAp(exp, typ)
  | DynamicErrorHole(exp, string)
  | TyAlias(tpat, typ, exp)
  | Use(typ, exp)
  | IndicationExp(exp)
  | TupleExtension(exp, exp)
  | Module(list(mod_item))
  | ModuleExp(mpat, exp, exp)
and mod_item =
  | ModItemLet(pat, exp)
  | ModItemType(tpat, typ)
  | ModItemExp(exp)
  | ModItemModule(mpat, exp)
and mpat =
  | InvalidMPat(string)
  | EmptyHoleMPat
  | VarMPat(string)
  | ArgumentsMPat(mpat, pat)
  | TypeParamsMPat(mpat, tpat)
  | AscMPat(mpat, typ)
[@deriving (show({ with_path: false }), sexp, eq)]
and sig_item =
  | SigItemHole
  | SigItemLet(pat)
  | SigItemType(tpat, typ)
  | SigItemTypeAbstract(tpat)
  | SigItemModule(mpat);
/* A single name in constructor or label position, including built-in types. */
let name_of_typ: typ => option(string);
let nonascii_name_chars: list(string);
let nonascii_name_suffix: QCheck.Gen.t(string);
/* Tokens that read as one invalid token in every sort */
let invalid_token_examples: list(string);
let gen_constructor_ident: (~minimal_idents: bool) => QCheck.Gen.t(string);
let gen_ident: (~minimal_idents: bool) => QCheck.Gen.t(string);
let gen_sized_array: int => QCheck.Gen.t(array(int));
let gen_non_singleton_array: int => QCheck.Gen.t(array(int));
let gen_non_empty_array: int => QCheck.Gen.t(array(int));
let gen_tpat: (~minimal_idents: bool) => QCheck.Gen.t(tpat);
let gen_label: (~minimal_idents: bool) => QCheck.Gen.t(string);
let gen_string_literal: QCheck.Gen.t(string);
let gen_float_literal: QCheck.Gen.t(float);
let gen_exp_sized:
  (~with_makers: bool=?, ~minimal_idents: bool, int) => QCheck.Gen.t(exp);
let gen_module_path: QCheck.Gen.t(typ);
let gen_typ_sized:
  (~with_makers: bool=?, ~minimal_idents: bool, int) => QCheck.Gen.t(typ);
let gen_pat_sized:
  (~with_makers: bool=?, ~minimal_idents: bool, int) => QCheck.Gen.t(pat);
/* A generated name is one character, so it shrinks only to "x". */
let shrink_ident: QCheck.Shrink.t(string);
let pat_typ_opt: pat => option(typ);
/* The surface types a type stands for once its enclosing tuple or
   application is shrunk away: a labeled entry's type, a multi-argument
   group's arguments, nothing for a deferred slot `_`. */
let standalone_typs: typ => list(typ);
let shrink_exp: QCheck.Shrink.t(exp);
let shrink_pat: QCheck.Shrink.t(pat);
let shrink_typ: QCheck.Shrink.t(typ);
let shrink_mpat: QCheck.Shrink.t(mpat);
let arb_typ: (~minimal_idents: bool=?, int) => QCheck.arbitrary(typ);
let arb_exp:
  (~with_makers: bool=?, ~minimal_idents: bool=?, int) =>
  QCheck.arbitrary(exp);

/* How many more list-like elements the term being generated may have. */
let ppx_size_budget: ref(int);
/* Generators over every constructor, to a fixed depth. `size` is how many
   list-like elements the term may have. Once they are used up, a form that
   needs an element, such as a sum type or a `case`, still gets it. `fuel`
   halves at each level: with 2 there are two, and the first draw does not take
   a second. */
let gen_pat_full: (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(pat);
let gen_typ_full: (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(typ);
let gen_exp_full: (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(exp);
let gen_item_exp_full:
  (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(exp);
/* A module and a signature with one member each. */
let gen_module_member:
  (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(exp);
let gen_signature_member:
  (~size: int=?, ~fuel: int=?, unit) => QCheck.Gen.t(typ);
let arb_typ_full: (~size: int=?, ~fuel: int=?, unit) => QCheck.arbitrary(typ);
let arb_exp_full: (~size: int=?, ~fuel: int=?, unit) => QCheck.arbitrary(exp);
/* Small programs of forms that arb_exp_full has too rarely for a law to meet
   them */
let arb_exp_rare_forms: QCheck.arbitrary(exp);
