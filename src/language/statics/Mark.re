open Util;

/* MARK.re — error marks from statics (unified Mark.t).
   Statics passes elab_syn_ty + list(t); principal type is elab_syn_ty, not carried on marks. */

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
type tpat_shadow_src =
  | BaseTyp
  | TyAlias
  | TyVar;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type tpat_var_err =
  | Other
  | NotCapitalized
  /* Where a type parameter is bound, rather than an alias. */
  | NotAParameter;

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

/* NOTE: Declaration order is load-bearing.
   The priority of a mark (for cursor inspector / error printer selection)
   is determined by its position in this type: earlier-declared constructors
   have higher priority. The `compare` function below uses
   `Variants.to_rank` (derived by ppx_variants_conv), which returns the
   zero-based declaration index — so reordering this type reorders priority.
   Do not reorder without understanding the impact on error selection. */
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
  /* The `T(a, b)` parameter-list form (a `TPat.Param`) is only valid
     as the outermost tpat of a type alias declaration:
     `type T(a, b) = ...`. It is rejected as a sub-tpat (e.g.
     `type T(A(a)) = ...`) and as the binder of `poly`, `typfun`,
     `abs`, or `rec` (e.g. `poly A(a) -> ...`). The associated
     string is the head name (or `"?"` if the head is a hole). */
  | TPatParamNotAtAliasHead(string)
  | TypFreeTypeVariable(string)
  | TypKindMismatch({
      expected: TypKind.t,
      actual: TypKind.t,
    })
  | TypParamApplyNonArrowKind(TypKind.t)
  | TypParamApplyArityMismatch({
      callee: Typ.t,
      callee_kind: TypKind.t,
      expected: int,
      actual: int,
    })
  /* Value-level type abstraction (`typfun`) applied with the wrong
     number of type arguments at `e@<T>`. `expected` is the number
     of binders on the function's `Poly` type (with multi-binder
     `Poly(TPat.Tuple([…]), …)` flattened via `TPat.binders_of`);
     `actual` is the number of types provided in the application's
     `TypTuple` (or 1 for a single-arg `e@<T>`). The mark sits on
     the `TypAp` node and the result type is `Unknown` (so the
     surrounding application doesn't surface a downstream
     mismatch on `e`'s arguments using free type variables that
     leaked from a partially-substituted body). */
  | TypFunApplyArityMismatch({
      expected: int,
      actual: int,
    })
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
  /* `S.T` where S is a signature alias that hides T: no module is named, so
     there is no T to name. */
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

/* The types a mark tells of, those of the marks in it as well. */
let rec types = (mark: t): list(Typ.t) =>
  switch (mark) {
  | BuiltinError(ToLvsMissingLabelsOnTuple(ty) | PivotLabelIsNotString(ty))
  | BadTrivAp(ty)
  | BadLivelitModel(ty)
  | BadTheorem(ty)
  | IsLivelitName({ exp_t: ty, _ })
  | TypParamApplyArityMismatch({ callee: ty, _ })
  | TypDuplicateLabels(_, ty)
  | TypWantProduct(ty)
  | TypWantModule({ typ: ty, _ })
  | TypWantConstructorFoundType(ty)
  | TupleLabelError({ typ: ty, _ })
  | CompareFun({ ty, _ })
  | DuplicateLabel(_, ty)
  | DuplicateVar(_, ty) => [ty]
  | InvalidUseMode({ bad_typ: ty1, inner_typ: ty2 })
  | ExpectationMismatch({ ana: ty1, syn: ty2, _ })
  | ModuleTypeMemberMismatch({ expected: ty1, actual: ty2, _ }) => [ty1, ty2]
  | NoMeet(_, sources) =>
    List.map(sources, ~f=({ ty, _ }: Typ.source) => ty)
  | InexhaustiveMatch(marks, _) => List.concat_map(marks, ~f=types)
  | BuiltinError(
      ProjectLabelsMissingLabels(_) | MissingLabels(_) | ArgumentMustBeTuple |
      ArgumentMustBeListOfTuples |
      AtLeast2Arguments |
      Exactly2Arguments,
    )
  | Free(_)
  | IsBadPartialAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | SigLetNotAName
  | BadOperator(_)
  | BadToken(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | ExplicitNonlabel
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFreeTypeVariable(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantLabel
  | ModuleTypeMemberNotFound(_)
  | TypFreePathRoot(_)
  | TypAbstractMemberOfSignature(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | Redundant
  | ExpectedConstructor
  | IsMulti => []
  };

/* Declaration-order tag index, derived by ppx_variants_conv. */
let compare = (a: t, b: t): int =>
  Int.compare(Variants.to_rank(a), Variants.to_rank(b));

/* Earliest-declared variant wins (highest priority). */
let highest = (marks: list(t)): option(t) =>
  switch (marks) {
  | [] => None
  | [h, ...tl] =>
    Some(
      List.fold_left(
        ~f=(best, cur) => compare(cur, best) < 0 ? cur : best,
        ~init=h,
        tl,
      ),
    )
  };

/* A module's missing members are its first error, and the Module arm in Statics
   can mark it with a member that doesn't fit its signature as well: the
   mismatch, reported after the first. */
let beside_members = (marks: list(t)): list(t) =>
  Option.exists(highest(marks), ~f=is_modulemissingmembers)
    ? List.filter(marks, ~f=is_expectationmismatch) : [];

/* The marks that report malformed syntax rather than a static (type) error.
   Exhaustive so that a new mark must be classified explicitly. */
type syntax_mark =
  | Token
  | Multi
  | TypParse;

let syntax_mark: t => option(syntax_mark) =
  fun
  | BadToken(_) => Some(Token)
  | IsMulti => Some(Multi)
  | TypParseFailure => Some(TypParse)
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | SigLetNotAName
  | BadOperator(_)
  | BadLivelitModel(_)
  | BadTheorem(_)
  | IsLivelitName(_)
  | ExpectationMismatch(_)
  | ModuleTypeMemberMismatch(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | ExplicitNonlabel
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFreeTypeVariable(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypDuplicateLabels(_)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypAbstractMemberOfSignature(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TupleLabelError(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | DuplicateLabel(_)
  | DuplicateVar(_) => None;

/* Determines whether a set of marks represents a syntax error (bad token or
   parse failure) as opposed to a static type error. Dispatches on sort because
   Exp/Pat/MPat look at the highest-ranked mark, while Typ looks for any BadToken or
   TypParseFailure anywhere in the list. */
let is_syntax_error = (sort: Sort.t, marks: list(t)): bool =>
  switch (sort) {
  | Exp
  | Pat
  | MPat =>
    switch (Option.bind(highest(marks), ~f=syntax_mark)) {
    | Some(Token | Multi) => true
    | Some(TypParse)
    | None => false
    }
  | Typ =>
    List.exists(
      ~f=
        m =>
          switch (syntax_mark(m)) {
          | Some(Token | TypParse) => true
          | Some(Multi)
          | None => false
          },
      marks,
    )
  /* No other sort's statics emits BadToken, IsMulti or TypParseFailure. */
  | Drv(_)
  | Any
  | TPat
  | Rul
  | Mod
  | Sig => false
  };
