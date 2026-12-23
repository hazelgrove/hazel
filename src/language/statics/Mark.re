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
type livelit_def_error =
  /* All that is left of the livelit-specific family. A definition that is
     not a module cannot be analyzed against the `Livelit` signature at
     all, so there is nothing for the module machinery to say about it.
     Every other way a definition can be wrong -- a missing member, a
     member of the wrong type -- is now reported by that machinery:
     ModuleMissingMembers, or an ordinary inconsistency at the member. */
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

/* What is wrong with a Macro use's expansion (Sec. 3.2.5, Fig. 5 premise 5).
   The code expand returns must be a function taking each listed splice, at
   the type its code has, to the declared Expansion; this says which part
   of that it fails, so the message can be about Expansion itself and not
   the arrow the check is phrased with. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type macro_expansion_problem =
  /* Fewer parameters than splices: the code is not a function of them. */
  | TooFewParameters
  /* Parameter i (from 0) cannot take splice i's code. */
  | SpliceParameter({
      index: int,
      param: Typ.t,
    })
  /* Applied to its splices, the code has this type, not Expansion. */
  | Result(Typ.t)
  /* The types fit, but the code has an error of its own. */
  | ErrorInCode;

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
  /* The livelit's expansion does not have the type the definition
     declares for it (`type Expansion`). The declared type is what
     clients type against, so the fault is the livelit's, not the use's. */
  | BadLivelitExpansion({
      declared: Typ.t,
      actual: Typ.t,
    })
  /* A Macro use: the code its expand returned, `code`, does not take the
     listed splices (their codes' types, in order) to `expansion`, the
     declared Expansion. */
  | BadMacroExpansion({
      expansion: Typ.t,
      splices: list(Typ.t),
      code: Typ.t,
      problem: macro_expansion_problem,
    })
  | InvalidLivelitDef(livelit_def_error)
  /* A use of a type-parameterized livelit, which needs its type argument
     first, through an abbreviation `let ^b = ^a@<T> in`. */
  | LivelitNeedsTypeArgument(string)
  /* A use of a livelit that takes value parameters, which it needs first,
     through an abbreviation `let ^b = ^a(args) in`. */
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

/* A module's missing members are its first error, and the Module arm in
   Statics can mark the module with missing members and with a member that
   doesn't fit its signature. The marks reported after the first: the
   mismatch. (Extra members are no error since part 2: a coercion site seals
   them away.) */
let beside_members = (marks: list(t)): list(t) =>
  Option.value_map(highest(marks), ~default=[], ~f=m =>
    if (is_modulemissingmembers(m)) {
      List.filter(marks, ~f=is_expectationmismatch);
    } else {
      [];
    }
  );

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
  | BadLivelitExpansion(_)
  | BadMacroExpansion(_)
  | InvalidLivelitDef(_)
  | LivelitNeedsTypeArgument(_)
  | LivelitNeedsArguments(_)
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
  | TypFreeTypeVariable(_)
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
   Exp/Pat look at the highest-ranked mark, while Typ looks for any BadToken or
   TypParseFailure anywhere in the list. */
let is_syntax_error = (sort: Sort.t, marks: list(t)): bool =>
  switch (sort) {
  | Exp
  | Pat =>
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
  | Sig
  | MPat => false
  };
