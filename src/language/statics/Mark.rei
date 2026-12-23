[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type meet_type =
  | Id
  | List
  | PolyEq;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type error_partial_ap =
  | NoDeferredArgs
  | ArityMismatch({
      expected: int,
      actual: int,
    });
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type error_builtin =
  | ToLvsMissingLabelsOnTuple(Typ.t)
  | ProjectLabelsMissingLabels(list(string))
  | MissingLabels(list(string))
  | PivotLabelIsNotString(Typ.t)
  | ArgumentMustBeTuple
  | ArgumentMustBeListOfTuples
  | AtLeast2Arguments
  | Exactly2Arguments;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type livelit_def_error =
  | DefNotModule;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tpat_shadow_src =
  | BaseTyp
  | TyAlias
  | TyVar;
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tpat_var_err =
  | Other
  | NotCapitalized;
/* Polymorphic equality at a type with a function in it, which has none. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type compare_fun = {
  ty: Typ.t,
  found: Typ.fun_in,
};
/* A member a module path names that the module lacks, and the members of
   that sort it has. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type member_not_found = {
  name: Var.t,
  members: list(Var.t),
};
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type macro_expansion_problem =
  | TooFewParameters
  | SpliceParameter({
      index: int,
      param: Typ.t,
    })
  | Result(Typ.t)
  | ErrorInCode;
[@deriving (show({ with_path: false }), sexp, yojson, variants)]
type t =
  | BuiltinError(error_builtin)
  | Free(Var.t)
  | IsBadPartialAp(error_partial_ap)
  | InexhaustiveMatch(list(t), Grammar.any_t(IdTagged.IdTag.t))
  | InvalidUseMode({
      bad_typ: Typ.t,
      inner_typ: Typ.t,
    })
  | BadTrivAp(Typ.t)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(LabeledTuple.label, list(LabeledTuple.label))
  | ModuleMissingMembers(list(Var.t))
  /* `M.y` where the module has no value member y: on the label, while the
     dot carries a message. */
  | ModuleMemberNotFound(member_not_found)
  /* `M.T` in an expression, where T is a type member of the module. */
  | ModuleMemberIsType(Var.t)
  /* A signature declares this member again; on the later item. */
  | SigDuplicateMember(Sig.member)
  /* A signature `let` whose pattern is not a name. */
  | SigLetNotAName
  | BadOperator(string)
  | BadLivelitModel(Typ.t)
  | BadLivelitExpansion({
      declared: Typ.t,
      actual: Typ.t,
    })
  | BadMacroExpansion({
      expansion: Typ.t,
      splices: list(Typ.t),
      code: Typ.t,
      problem: macro_expansion_problem,
    })
  | InvalidLivelitDef(livelit_def_error)
  | LivelitNeedsTypeArgument(string)
  | LivelitNeedsArguments(string)
  | BadTheorem(Typ.t)
  | IsLivelitName({
      name: string,
      exp_t: Typ.t,
    })
  | ExpectationMismatch({
      ana: Typ.t,
      syn: Typ.t,
      /* How many entries the marked tuple is written with, if it is one:
         syn leaves out those that repeat a label. */
      written_size: option(int),
    })
  | ModuleTypeMemberMismatch({
      name: Var.t,
      expected: Typ.t,
      actual: Typ.t,
    })
  | BadToken(string)
  | BadLabel(Any.t)
  | InvalidLabel(LabeledTuple.label, list(LabeledTuple.label))
  | UnexpectedLabelSort(LabeledTuple.label)
  | ExplicitNonlabel
  | TPatShadowsType(string, tpat_shadow_src)
  | TPatNotAVar(tpat_var_err)
  | TypFreeTypeVariable(string)
  | TypDuplicateConstructor(Constructor.t)
  | TypDuplicateLabels(list(LabeledTuple.label), Typ.t)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(Typ.t)
  /* `M.T` where the module has no type member T, or `M.P.T` where it has
     no sub-module P: on the label. */
  | ModuleTypeMemberNotFound(TypExpectation.module_member, member_not_found)
  /* `m.T` where m is a value that is not a module. */
  | TypWantModule({
      name: Var.t,
      typ: Typ.t,
    })
  /* `N.T` where nothing named N is bound. */
  | TypFreePathRoot(Var.t)
  /* `S.T` where S is a signature alias and T is abstract in it: no module is
     named, so there is no T to name. */
  | TypAbstractMemberOfSignature(Var.t)
  | TypWantConstructorFoundType(Typ.t)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TupleLabelError({
      malformed_labels: list(Any.t),
      duplicate_labels: list(LabeledTuple.label),
      invalid_labels: list(LabeledTuple.label),
      typ: Typ.t,
    })
  | IsDeferral(Exp.deferral_position)
  | FreeConstructor(Constructor.t)
  /* A constructor that takes an argument, used as a pattern without one */
  | CtrPatMissingArg(Constructor.t)
  | CompareFun(compare_fun)
  | NoMeet(meet_type, list(Typ.source))
  | Redundant
  | ExpectedConstructor
  | IsMulti
  | DuplicateLabel(LabeledTuple.label, Typ.t)
  | DuplicateVar(string, Typ.t);
let compare: (t, t) => int;
let highest: list(t) => option(t);
/* A module's missing or extra members are its first error, and the Module
   arm in Statics can mark the module with missing and extra members both
   and with a member that doesn't fit its signature. The marks reported
   after the first: the extra members after the missing ones, then the
   mismatch. */
let beside_members: list(t) => list(t);
let is_syntax_error: (Sort.t, list(t)) => bool;
