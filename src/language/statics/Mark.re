open Util;

/* MARK.re — error marks from statics (unified Mark.t).
   Statics passes elab_syn_ty + list(t); principal type is elab_syn_ty, not carried on marks. */

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type meet_type =
  | Id
  | List
  | PolyEq;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type error_partial_ap =
  | NoDeferredArgs
  | ArityMismatch({
      expected: int,
      actual: int,
    });

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type error_builtin =
  | ToLvsMissingLabelsOnTuple(Ty.t)
  | ProjectLabelsMissingLabels(list(LabelName.t))
  | MissingLabels(list(LabelName.t))
  | PivotLabelIsNotString(Ty.t)
  | ArgumentMustBeTuple
  | ArgumentMustBeListOfTuples
  | AtLeast2Arguments
  | Exactly2Arguments;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type tpat_shadow_src =
  | BaseTyp
  | TyAlias
  | TyVar;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type tpat_var_err =
  | Other
  | NotCapitalized;

/* NOTE: Declaration order is load-bearing.
   The priority of a mark (for cursor inspector / error printer selection)
   is determined by its position in this type: earlier-declared constructors
   have higher priority. The `compare` function below uses
   `Variants.to_rank` (derived by ppx_variants_conv), which returns the
   zero-based declaration index — so reordering this type reorders priority.
   Do not reorder without understanding the impact on error selection. */
[@deriving (show({with_path: false}), sexp, yojson, variants)]
type t =
  | BuiltinError(error_builtin)
  | Free(Var.t)
  | FreeLivelit(LivelitName.t)
  | IsBadPartialAp(error_partial_ap)
  | InexhaustiveMatch(Ty.t, list(t), Grammar.any_t(IdTag.internal))
  | InvalidUseMode({
      bad_typ: Ty.t,
      inner_typ: Ty.t,
    })
  | BadTrivAp(Ty.t)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(LabeledTuple.label, list(LabeledTuple.label))
  | BadOperator(string)
  | BadLivelitModel(Ty.t)
  | BadTheorem(Ty.t)
  | IsLivelitName({
      name: LivelitName.t,
      exp_t: Ty.t,
    })
  | ExpectationMismatch({
      ana: Ty.t,
      /* The annotation [ana] was computed from, when it came from one.
         Computing a type resolves what the user wrote (a projection [T.a]
         becomes the field's type), so messages print this instead of [ana]
         to show the expectation the way it was written. */
      ana_written: option(SyntaxTerm.Typ.t),
      syn: Ty.t,
    })
  | BadToken(string)
  | BadLabel(SyntaxTerm.any)
  | InvalidLabel(LabeledTuple.label, list(LabeledTuple.label))
  | UnexpectedLabelSort(LabeledTuple.label)
  | TPatShadowsType(TypVar.t, tpat_shadow_src)
  | TPatNotAVar(tpat_var_err)
  | TypFreeTypeVariable(TypVar.t)
  | TypDuplicateConstructor(Constructor.t)
  | TypWantTypeFoundAp
  | TypWantProduct(Ty.t)
  | TypWantConstructorFoundType(Ty.t)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral
  | IsMetaVar
  | FreeConstructor(Constructor.t)
  | CompareFun(Ty.t)
  | NoMeet(meet_type, list(Ty.source))
  | Redundant
  | ExpectedConstructor
  | IsMulti
  | DuplicateLabel(LabeledTuple.label, Ty.t)
  | DuplicateVar(string, Ty.t);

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

/* Determines whether a set of marks represents a syntax error (bad token or
   parse failure) as opposed to a static type error. Dispatches on sort because
   Exp/Pat look at the highest-ranked mark, while Typ looks for any BadToken or
   TypParseFailure anywhere in the list. */
let is_syntax_error = (sort: Sort.t, marks: list(t)): bool =>
  switch (sort) {
  | Exp
  | Pat
  | Label =>
    switch (highest(marks)) {
    | Some(BadToken(_) | IsMulti) => true
    | _ => false
    }
  | Typ =>
    List.exists(
      ~f=
        fun
        | BadToken(_)
        | TypParseFailure => true
        | _ => false,
      marks,
    )
  | _ => false
  };
