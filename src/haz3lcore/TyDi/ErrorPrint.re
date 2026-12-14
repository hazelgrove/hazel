open Language;
open Poly;

/* Print static errors to a string */

let remove_projectors = (segment: Segment.t) =>
  //TODO: Remove this when splices is merged
  ZipperBase.MapPiece.of_segment(
    fun
    | Projector(pr) => [pr.syntax]
    | x => [x],
    segment,
  );

module Print = {
  let seg = (~holes, segment: Segment.t): string => {
    let segment = remove_projectors(segment);
    Printer.of_segment(~holes, ~caret=None, segment);
  };

  let settings =
    ExpToSegment.Settings.of_core(~inline=false, CoreSettings.off);

  /* User-written terms: an empty hole is shown as nothing. */
  let term = (term: Any.t): string =>
    term
    |> Any.written_apart
    |> ExpToSegment.any_to_pretty(~settings)
    |> seg(~holes="");

  /* [ty], shown among other types as [show] says (see Typ.show_vars_in): a
     type variable's tag follows its name, as `T~3f2` or `T'`. Types in
     messages go through the editor's own type printer (parenthesized
     tuples, etc.); an unknown type or type hole is shown as "?". */
  let typ_among =
      (show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)), ty: Typ.t) => {
    let (segment, shown) =
      TypToSegment.typ_to_segment_shown(~settings, ~show, ty);
    let tagged: ZipperBase.MapPiece.updater =
      fun
      | Tile(t) as piece =>
        switch (Id.Map.find(shown, t.id)) {
        | Some({written, tag: Some(tag), _}) =>
          let (form, sort) = Form.classify_label(t.sort, [written ++ tag]);
          [
            Tile({
              ...t,
              form,
              sort,
            }),
          ];
        | Some({tag: None, _})
        | None => [piece]
        }
      | (Grout(_) | Secondary(_) | Projector(_)) as piece => [piece];
    segment |> ZipperBase.MapPiece.of_segment(tagged) |> seg(~holes="?");
  };

  let typ = (ty: Typ.t): string => typ_among(Typ.show_vars_in([ty]), ty);
};

let prn = sprintf;

/* A message the cursor inspector also shows, as parts: printed to a string
   here, rendered to a view there. */
type part =
  | Text(string)
  | Code(string)
  | Label(string)
  | Type(Typ.t);

let string_of_parts = (parts: list(part)): string =>
  parts
  |> List.map(
       ~f=
         fun
         | Text(s)
         | Code(s)
         | Label(s) => s
         | Type(ty) => Print.typ(ty),
     )
  |> String.concat(~sep="");

let codes = (names: list(Var.t)): list(part) =>
  Util.ListUtil.join(Text(", "), List.map(~f=name => Code(name), names));

/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts =
    (what: string, {name, members}: Mark.member_not_found): list(part) =>
  [Text("Module has no " ++ what ++ " "), Label(name)]
  @ (
    switch (members) {
    | [] => []
    | _ => [
        Text("; its " ++ what ++ "s are "),
        ...Util.ListUtil.join(
             Text(", "),
             List.map(~f=m => Label(m), members),
           ),
      ]
    }
  );

let type_member_mismatch_parts = (name, ~expected, ~actual): list(part) => [
  Text("Type member "),
  Code(name),
  Text(" is defined as "),
  Type(actual),
  Text(" but its signature declares "),
  Type(expected),
];

let module_missing_members_parts = (names: list(Var.t)): list(part) => [
  Text("Module is missing members required by its signature: "),
  ...codes(names),
];

/* A labeled tuple, in a term or a type, lacking the label projected. */
let label_not_found_parts =
    (name: LabeledTuple.label, labels: list(LabeledTuple.label)): list(part) =>
  [Text("Label "), Label(name)]
  @ (
    switch (labels) {
    | [] => [Text(" not found; the tuple has no labels")]
    | _ => [
        Text(" not found; the tuple's labels are "),
        ...Util.ListUtil.join(
             Text(", "),
             List.map(~f=l => Label(l), labels),
           ),
      ]
    }
  );

let dot_requires_module_or_tuple_parts: list(part) = [
  Text("Expected a module or tuple on the left of the dot"),
];

/* The root of a type path (`N` in `N.T`). */
let free_path_root_parts = (name: Var.t): list(part) => [
  Text("Module or type "),
  Code(name),
  Text(" is not bound"),
];

let want_module_parts = (name: Var.t, typ: Typ.t): list(part) => [
  Code(name),
  Text(" is a value of type "),
  Type(typ),
  Text(", not a module"),
];

let want_product_parts = (ty: Typ.t): list(part) => [
  Text("Expected a module or tuple type, found type "),
  Type(ty),
];

let module_member_is_type_parts = (name: Var.t): list(part) => [
  Code(name),
  Text(
    " is a type member of the module, not a value; use it in a type position",
  ),
];

let compare_fun_parts = ({ty, found}: Mark.compare_fun): list(part) =>
  [Text("Values of type "), Type(ty), Text(" cannot be compared: ")]
  @ (
    switch (found.members) {
    | [] when Typ.fast_equal(ty, found.ty) => [
        Text("functions have no equality"),
      ]
    | [] => [
        Text("the function type "),
        Type(found.ty),
        Text(" has no equality"),
      ]
    | members => [
        Text("member "),
        Code(String.concat(~sep=".", members)),
        Text(" has the function type "),
        Type(found.ty),
        Text(", which has no equality"),
      ]
    }
  );

let member_not_found_string = (what, not_found) =>
  string_of_parts(member_not_found_parts(what, not_found));

let type_member_mismatch_string = (name, ~expected, ~actual) =>
  string_of_parts(type_member_mismatch_parts(name, ~expected, ~actual));

let core_mark_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
  let ana = Statics.ana_skip_explicit_nonlabel(ana);
  let expectation = (ana: Typ.t, syn: Typ.t) =>
    switch (
      LabeledTupleStaticsHelpers.shape_mismatch_message(ctx, ~ana, ~syn)
    ) {
    | Some(message) => message
    | None =>
      let shown = Typ.show_vars_in(~ctx, [ana, syn]);
      Option.is_some(Typ.coercion(ctx, ~from=syn, ~to_=ana))
        ? prn(
            "Expecting type %s but got the wider type %s; an ascription seals the extra members",
            Print.typ_among(shown, ana),
            Print.typ_among(shown, syn),
          )
        : prn(
            "Expecting type %s but got inconsistent type %s",
            Print.typ_among(shown, ana),
            Print.typ_among(shown, syn),
          );
    };
  switch (m) {
  | BadLabel(_) => "Invalid label"
  | InvalidLabel(name, []) =>
    prn(
      "Unexpected label %s; no labels were expected",
      Token.quote_label_when_necessary(name),
    )
  | InvalidLabel(name, expected) =>
    prn(
      "Unexpected label %s; expecting %s %s",
      Token.quote_label_when_necessary(name),
      List.length(expected) == 1 ? "label" : "labels",
      String.concat(
        ~sep=", ",
        List.map(~f=Token.quote_label_when_necessary, expected),
      ),
    )
  | DuplicateLabel(_, _) => "Duplicate label"
  | DuplicateVar(_, _) => "Duplicate variable"
  | TupleLabelError({malformed_labels: [], duplicate_labels: [], typ, _}) =>
    LabeledTupleStaticsHelpers.shape_mismatch_message(ctx, ~ana, ~syn=typ)
    |> Option.value(~default="Invalid tuple label")
  | TupleLabelError(_) => "Invalid tuple label"
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(c) => string_of_parts(compare_fun_parts(c))
  | FreeConstructor(_name) => prn("Constructor is not defined")
  | ExpectationMismatch({ana, syn}) => expectation(ana, syn)
  | NoMeet(PolyEq, tys)
  | NoMeet(_, tys) when ana.term == Unknown(SynSwitch) =>
    prn(
      "Expecting %s to have consistent types but got types: %s",
      String.lowercase(Cls.elements_noun(cls)),
      {
        let tys = Typ.of_source(tys);
        List.map(~f=Print.typ_among(Typ.show_vars_in(~ctx, tys)), tys)
        |> String.concat(~sep=", ");
      },
    )
  | NoMeet(wrap, _tys) =>
    let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
    switch (Typ.meet(ctx, ana, syn)) {
    | Some(_) => "(static error)"
    | None =>
      switch (ana.term, syn.term) {
      | (Label(_), _) => "Invalid label"
      | _ => expectation(ana, syn)
      }
    };
  | ExplicitNonlabel => "(static error)"
  | ImplicitBinderNotModule(ty) =>
    prn("An implicit binder needs a signature type, not %s", Print.typ(ty))
  | ImplicitBinderPosition => "An implicit binder belongs in a function's parameter type"
  | _ => "(static error)"
  };
};

let drv_error: DrvInfo.error => string =
  fun
  | DrvInfo.BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | DrvInfo.MultiHole => "Multiple holes in term"
  | DrvInfo.FreeVar => "Free variable"
  | DrvInfo.VarNoJoin(expect, actual) =>
    prn(
      "Expecting variable to have a derivation sort %s but got %s",
      DrvSort.to_string(expect),
      Print.typ(actual),
    )
  | DrvInfo.NoJoin(expect, actuals) =>
    prn(
      "Expecting terms to have a derivation sort of %s but got potential derivation sorts: %s",
      DrvSort.to_string(expect),
      List.map(~f=DrvSort.to_string, actuals) |> String.concat(~sep=", "),
    );

let exp_mark_to_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
  let common_from_core = () => core_mark_string(~cls, ctx, ana, m);
  switch (m) {
  | Free(name) => "Variable " ++ name ++ " is not bound"
  | InexhaustiveMatch(_) => "Match is not exhaustive"
  | IsDeferral(InAp) => "(internal)"
  | IsDeferral(_) => "Unused deferral"
  | IsBadPartialAp(NoDeferredArgs) => "Bad partial application"
  | IsBadPartialAp(ArityMismatch(_)) => "Bad partial application"
  | BuiltinError(ArgumentMustBeTuple) => "Argument must be a tuple"
  | BuiltinError(ProjectLabelsMissingLabels(labels)) =>
    prn(
      "Projected tuple does not have the following labels: %s",
      String.concat(~sep=", ", labels),
    )
  | BuiltinError(MissingLabels(labels)) =>
    prn(
      "Tuple does not have the following labels: %s",
      String.concat(~sep=", ", labels),
    )
  | BuiltinError(ToLvsMissingLabelsOnTuple(ty)) =>
    prn(
      "All entries in the argument must have labels, but some were not provided: %s",
      Print.typ(ty),
    )
  | BuiltinError(AtLeast2Arguments) => "Must have 2 or more direct arguments"
  | BuiltinError(Exactly2Arguments) => "Must have exactly 2 direct arguments"
  | BuiltinError(ArgumentMustBeListOfTuples) => "Argument must be a list of labeled tuples"
  | BuiltinError(PivotLabelIsNotString(ty)) =>
    prn("Pivot column must be a string, but got: %s", Print.typ(ty))
  | InvalidUseMode({bad_typ, _}) =>
    prn(
      "Cannot use type %s for number operators and literals.",
      Print.typ(bad_typ),
    )
  | BadTrivAp(ty) =>
    prn("Function argument type \"%s\" inconsistent with ()", Print.typ(ty))
  | DotOperatorRequiresTuple =>
    string_of_parts(dot_requires_module_or_tuple_parts)
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | BadTheorem(typ) =>
    prn("Theorem pattern is not of the form p : t, got %s", Print.typ(typ))
  | LabelNotFound(name, labels) =>
    string_of_parts(label_not_found_parts(name, labels))
  | ModuleMissingMembers(names) =>
    string_of_parts(module_missing_members_parts(names))
  | ModuleMemberNotFound(not_found) =>
    member_not_found_string("member", not_found)
  | ModuleMemberIsType(name) =>
    string_of_parts(module_member_is_type_parts(name))
  | ModuleTypeMemberMismatch({name, expected, actual}) =>
    type_member_mismatch_string(name, ~expected, ~actual)
  | EscapedType({path, side}) =>
    switch (side) {
    | Required =>
      prn(
        "%s escaped the scope of its module, so nothing here can have that type; mark the parameter implicit, or annotate it with a manifest signature, to keep the caller's type",
        path,
      )
    | Supplied =>
      prn(
        "This has the abstract type %s, which escaped the scope of its module, so it cannot be used where a concrete type is required",
        path,
      )
    | TwoDifferent =>
      prn(
        "These are two different abstract types, each %s escaping the scope of its module at a different call",
        path,
      )
    }
  | ImplicitNotFound({binder, signature, constraints, candidates}) =>
    let of_sig =
      switch (Typ.term_of(signature)) {
      | Unknown(_) => "" /* an unannotated binder: nothing to name */
      | _ => " of " ++ Print.typ(signature)
      };
    let required =
      switch (constraints) {
      | [] => ""
      | _ =>
        " with "
        ++ String.concat(
             ~sep=", ",
             List.map(
               ~f=((name, ty)) => name ++ " = " ++ Print.typ(ty),
               constraints,
             ),
           )
      };
    let scope =
      switch (candidates) {
      | [] => "no implicit instances are in scope"
      | _ =>
        "the implicit instances in scope are "
        ++ String.concat(~sep=", ", candidates)
      };
    prn(
      "No implicit instance%s%s for %s; %s",
      of_sig,
      required,
      binder,
      scope,
    );
  | ImplicitAmbiguous({binder, signature, candidates}) =>
    prn(
      "Implicit %s%s is ambiguous: %s all fit",
      binder,
      switch (Typ.term_of(signature)) {
      | Unknown(_) => "" /* an unannotated binder: nothing to name */
      | _ => " : " ++ Print.typ(signature)
      },
      String.concat(~sep=", ", candidates),
    )
  | ImplicitBinderNotModule(ty) =>
    prn("An implicit binder needs a signature type, not %s", Print.typ(ty))
  | ImplicitBinderPosition => "An implicit binder belongs in a function's parameter type"
  | IsLivelitName({name, _}) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None => "Livelit unbound and not found"
    | Some(_) => "(internal)"
    }
  | TypFreeTypeVariable(_)
  | TypDuplicateConstructor(_)
  | TypDuplicateLabels(_, _)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypAbstractMemberOfSignature(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | SigDuplicateMember(_)
  | SigLetNotAName => "(internal)"
  | Redundant
  | ExpectedConstructor => "(internal)"
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | ExplicitNonlabel
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | TupleLabelError(_)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | ExpectationMismatch(_)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  };
};

let pat_marks_to_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, marks: list(Mark.t)): string =>
  switch (marks) {
  | [Redundant, ...tl] =>
    switch (Mark.highest(tl)) {
    | None => "Redundant"
    | Some(m) =>
      core_mark_string(~cls, ctx, ana, m) ++ "; pattern is redundant"
    }
  | [ExpectedConstructor, ..._] => "Expected a constructor"
  | _ =>
    switch (Mark.highest(marks)) {
    | None => "(static error)"
    | Some(m) => core_mark_string(~cls, ctx, ana, m)
    }
  };

let typ_mark_string: Mark.t => string =
  fun
  | TypFreeTypeVariable(name) => prn("Type variable %s is not bound", name)
  | BadToken(token) => prn("\"%s\" isn't a valid type token", token)
  | TypWantConstructorFoundAp => "Expected a constructor, found application"
  | TypWantConstructorFoundType(ty) =>
    prn("Expected a constructor, found type %s", Print.typ(ty))
  | TypWantTypeFoundAp => "Constructor application must be in sum"
  | TypDuplicateConstructor(name) =>
    prn("Constructor %s already used in this sum", name)
  | TypWantLabel => "Expected a label"
  | TypParseFailure => "Parse failure"
  | InvalidLabel(name, labels) =>
    string_of_parts(label_not_found_parts(name, labels))
  | TypDuplicateLabels(labels, ty) =>
    prn(
      "Duplicate labels in type %s: %s",
      Print.typ(ty),
      String.concat(~sep=", ", labels),
    )
  | DuplicateLabel(name, _) => prn("Type %s is already defined", name)
  | TypWantProduct({term: Atom(_), _} as ty) =>
    prn(
      "%s is a base type, not a module; a module with the name of a type cannot start a type path",
      Print.typ(ty),
    )
  | TypWantProduct(ty) => string_of_parts(want_product_parts(ty))
  | TypAbstractMemberOfSignature(name) =>
    prn(
      "%s is an abstract member of a signature, not of a module; name it through a module of that signature, as M.%s",
      name,
      name,
    )
  | ModuleTypeMemberNotFound(member, not_found) =>
    member_not_found_string(
      TypExpectation.module_member_to_string(member),
      not_found,
    )
  | TypWantModule({name, typ}) =>
    string_of_parts(want_module_parts(name, typ))
  | TypFreePathRoot(name) => string_of_parts(free_path_root_parts(name))
  | ModuleTypeMemberMismatch({name, expected, actual}) =>
    type_member_mismatch_string(name, ~expected, ~actual)
  | _ => "(static error)";

let sig_mark_string: Mark.t => string =
  fun
  | SigDuplicateMember(member) => {
      let (kind, name) =
        switch (member) {
        | Val(name, _) => ("Member", name)
        | TypeManifest(name, _)
        | TypeAbstract(name) => ("Type member", name)
        };
      prn("%s %s is declared more than once in this signature", kind, name);
    }
  | SigLetNotAName => "Not a member name: a signature declares members one at a time"
  | ImplicitBinderNotModule(ty) =>
    prn("An implicit binder needs a signature type, not %s", Print.typ(ty))
  | ImplicitBinderPosition => "An implicit binder belongs in a function's parameter type"
  | _ => "(static error)";

let tpat_mark_string: Mark.t => string =
  fun
  | TPatNotAVar(_) => "Not a valid type name" //TODO: elaborate
  | TPatShadowsType(name, _) => "Can't shadow type " ++ name //TODO: elaborate
  | _ => "(static error)";

let string_of_marks = (info: Info.t, marks: list(Mark.t)): string =>
  switch (info) {
  | InfoDrv(drv) =>
    switch (DrvInfo.error_of(drv)) {
    | Some(err) => drv_error(err)
    | None => "(static error)"
    }
  | InfoExp({ctx, ana, cls, _}) =>
    switch (Mark.highest(marks)) {
    | Some(m) => exp_mark_to_string(~cls, ctx, ana, m)
    | None => "(static error)"
    }
  | InfoPat({ctx, ana, cls, _}) => pat_marks_to_string(~cls, ctx, ana, marks)
  | InfoTyp(_) =>
    switch (marks) {
    | [] => "(static error)"
    | ms =>
      switch (Mark.highest(ms)) {
      | Some(m) => typ_mark_string(m)
      | None => ""
      }
    }
  | InfoTPat(_) =>
    switch (marks) {
    | [] => "(static error)"
    | ms =>
      switch (Mark.highest(ms)) {
      | Some(m) => tpat_mark_string(m)
      | None => ""
      }
    }
  | InfoMod({ctx, cls, _}) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  | InfoSig(_) =>
    switch (Mark.highest(marks)) {
    | Some(m) => sig_mark_string(m)
    | None => "(static error)"
    }
  | _ => "(static error)"
  };

let format_error = (term, error) =>
  prn("Error in term:\n  %s\nNature of error: %s", term, error);

let term_string_of: Info.t => string =
  fun
  | InfoDrv({term, _}) => Print.term(Drv(term))
  | InfoExp({user_term, _}) => Print.term(Exp(user_term))
  | InfoPat({user_term, _}) => Print.term(Pat(user_term))
  | InfoTyp({user_term, _}) => Print.term(Typ(user_term))
  | InfoTPat({user_term, _}) => Print.term(TPat(user_term))
  | InfoMod({user_term, _}) => Print.term(Mod(user_term))
  | InfoSig({user_term, _}) => Print.term(Sig(user_term))
  | InfoMPat({user_term, _}) => Print.term(MPat(user_term))
  | Secondary(_) => failwith("ChatLSP: term_string_of: Secondary");

let all = (info_map: Statics.Map.t): list(string) => {
  Id.Map.fold(
    info_map, ~init=[], ~f=(~key as _id: Id.t, ~data as info: Info.t, acc) =>
    Info.is_error(info) ? [info, ...acc] : acc
  )
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> List.map(~f=info => {
       let term = term_string_of(info);
       format_error(term, string_of_marks(info, Info.marks_of(info)));
     });
};
