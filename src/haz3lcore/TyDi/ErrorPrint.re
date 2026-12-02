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

  let term = (term: Any.t): string => {
    let settings =
      ExpToSegment.Settings.of_core(~inline=false, CoreSettings.off);
    term |> ExpToSegment.any_to_pretty(~settings) |> seg(~holes="");
  };

  let typ = (ty: Ty.t): string => term(Typ(Typ.of_ty(ty)));

  /* A term as the user wrote it */
  let written = (term: SyntaxTerm.any): string => {
    let settings =
      ExpToSegment.Settings.of_core(~inline=false, CoreSettings.off);
    term |> ExpToSegment.Syntax.any_to_pretty(~settings) |> seg(~holes="");
  };
};

let prn = sprintf;

let core_mark_string = (ctx: Ctx.t, ana: Ty.t, m: Mark.t): string => {
  let expectation = (ana: string, syn: Ty.t) =>
    prn(
      "Expecting type %s but got inconsistent type %s",
      ana,
      Print.typ(syn),
    );
  switch (m) {
  | BadLabel(_)
  | InvalidLabel(_, _) => "Invalid label"
  | DuplicateLabel(_, _) => "Duplicate label"
  | DuplicateVar(_, _) => "Duplicate variable"
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(ty) =>
    prn("values of type %s cannot be compared", Print.typ(ty))
  | FreeConstructor(_name) => prn("Constructor is not defined")
  | ExpectationMismatch({ana, ana_written: None, syn}) =>
    expectation(Print.typ(ana), syn)
  | ExpectationMismatch({ana_written: Some(written), syn, _}) =>
    expectation(Print.written(Typ(written)), syn)
  | NoMeet(PolyEq, tys)
  | NoMeet(_, tys) when ana.term == Unknown(SynSwitch) =>
    prn(
      "Expecting branches to have consistent types but got types: %s",
      List.map(~f=Print.typ, Ty.of_source(tys)) |> String.concat(~sep=", "),
    )
  | NoMeet(wrap, _tys) =>
    let syn: Ty.t = SynTy.meet_of(wrap, Unknown(Internal) |> Ty.temp);
    switch (Ty.meet(ctx, ana, syn)) {
    | Some(_) => "(static error)"
    | None =>
      switch (ana.term, syn.term) {
      | (Label(_), _) => "Invalid label"
      | _ => expectation(Print.typ(ana), syn)
      }
    };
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

let exp_mark_to_string = (ctx: Ctx.t, ana: Ty.t, m: Mark.t): string => {
  let common_from_core = () => core_mark_string(ctx, ana, m);
  switch (m) {
  | Free(name) => "Variable " ++ Var.to_string(name) ++ " is not bound"
  | FreeLivelit(name) =>
    "Livelit ^" ++ LivelitName.to_string(name) ++ " is not defined"
  | InexhaustiveMatch(_) => "Match is not exhaustive"
  | IsDeferral => "Unused deferral"
  | IsMetaVar => "Meta-variable outside a filter"
  | IsBadPartialAp(NoDeferredArgs) => "Bad partial application"
  | IsBadPartialAp(ArityMismatch(_)) => "Bad partial application"
  | BuiltinError(ArgumentMustBeTuple) => "Argument must be a tuple"
  | BuiltinError(ProjectLabelsMissingLabels(labels)) =>
    prn(
      "Projected tuple does not have the following labels: %s",
      String.concat(~sep=", ", List.map(~f=LabelName.to_string, labels)),
    )
  | BuiltinError(MissingLabels(labels)) =>
    prn(
      "Tuple does not have the following labels: %s",
      String.concat(~sep=", ", List.map(~f=LabelName.to_string, labels)),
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
  | DotOperatorRequiresTuple => "Expected a tuple"
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | BadTheorem(typ) =>
    prn("Theorem pattern is not of the form p : t, got %s", Print.typ(typ))
  | LabelNotFound(_, _) => "Label not found"
  | IsLivelitName({name, _}) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None => "Livelit unbound and not found"
    | Some(_) => "(internal)"
    }
  | TypFreeTypeVariable(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_) => "(internal)"
  | Redundant
  | ExpectedConstructor => "(internal)"
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | ExpectationMismatch(_)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  };
};

let pat_marks_to_string =
    (ctx: Ctx.t, ana: Ty.t, marks: list(Mark.t)): string =>
  switch (marks) {
  | [Redundant, ...tl] =>
    switch (Mark.highest(tl)) {
    | None => "Redundant"
    | Some(m) => core_mark_string(ctx, ana, m) ++ "; pattern is redundant"
    }
  | [ExpectedConstructor, ..._] => "Expected a constructor"
  | _ =>
    switch (Mark.highest(marks)) {
    | None => "(static error)"
    | Some(m) => core_mark_string(ctx, ana, m)
    }
  };

let typ_mark_string: Mark.t => string =
  fun
  | TypFreeTypeVariable(name) =>
    prn("Type variable %s is not bound", TypVar.to_string(name))
  | BadToken(token) => prn("\"%s\" isn't a valid type token", token)
  | TypWantConstructorFoundAp => "Expected a constructor, found application"
  | TypWantConstructorFoundType(ty) =>
    prn("Expected a constructor, found type %s", Print.typ(ty))
  | TypWantTypeFoundAp => "Constructor application must be in sum"
  | TypDuplicateConstructor(name) =>
    prn(
      "Constructor %s already used in this sum",
      Constructor.to_string(name),
    )
  | TypParseFailure => "Parse failure"
  | InvalidLabel(name, labels) =>
    prn(
      "Label %s is not valid. Valid labels are: %s",
      LabelName.to_string(name),
      String.concat(~sep=", ", List.map(~f=LabelName.to_string, labels)),
    )
  | DuplicateLabel(name, _) =>
    prn("Type %s is already defined", LabelName.to_string(name))
  | TypWantProduct(ty) =>
    prn("Expected a tuple type, found type %s", Print.typ(ty))
  | _ => "(static error)";

let tpat_mark_string: Mark.t => string =
  fun
  | TPatNotAVar(_) => "Not a valid type name" //TODO: elaborate
  | TPatShadowsType(name, _) =>
    "Can't shadow type " ++ TypVar.to_string(name) //TODO: elaborate
  | _ => "(static error)";

let string_of_marks = (info: Info.t, marks: list(Mark.t)): string =>
  switch (info) {
  | InfoDrv(drv) =>
    switch (DrvInfo.error_of(drv)) {
    | Some(err) => drv_error(err)
    | None => "(static error)"
    }
  | InfoExp({ctx, ana, _}) =>
    switch (Mark.highest(marks)) {
    | Some(m) => exp_mark_to_string(ctx, ana, m)
    | None => "(static error)"
    }
  | InfoPat({ctx, ana, _}) => pat_marks_to_string(ctx, ana, marks)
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
  | _ => "(static error)"
  };

let format_error = (term, error) =>
  prn("Error in term:\n  %s\nNature of error: %s", term, error);

/* The written term, printed */
let term_string_of: Info.t => string =
  fun
  | InfoDrv({term, _}) => Print.written(Drv(term))
  | (
      InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoLabel(_)
    ) as info =>
    Info.any_of(info) |> Option.value_exn |> Print.written
  | Secondary(_) => failwith("ChatLSP: term_string_of: Secondary");

let all = (info_map: Statics.Map.t): list(string) => {
  Id.Map.fold(
    (_id: Id.t, info: Info.t, acc) =>
      Info.is_error(info) ? [info, ...acc] : acc,
    info_map,
    [],
  )
  |> List.dedup_and_sort(~compare=Poly.compare)
  |> List.map(~f=info => {
       let term = term_string_of(info);
       format_error(term, string_of_marks(info, Info.marks_of(info)));
     });
};
