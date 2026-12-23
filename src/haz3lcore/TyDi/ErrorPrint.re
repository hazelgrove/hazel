open Language;
open Poly;

/* Print static errors to a string */

let remove_projectors = (segment: Segment.t) =>
  //TODO: Remove this when splices is merged
  ZipperBase.MapPiece.of_segment(
    fun
    | Projector(pr) => pr.syntax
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
        | Some({ written, tag: Some(tag), _ }) =>
          let (form, sort) = Form.classify_label(t.sort, [written ++ tag]);
          [
            Tile({
              ...t,
              form,
              sort,
            }),
          ];
        | Some({ tag: None, _ })
        | None => [piece]
        }
      | (Grout(_) | Secondary(_) | Projector(_) | Splice(_)) as piece => [
          piece,
        ];
    segment |> ZipperBase.MapPiece.of_segment(tagged) |> seg(~holes="?");
  };

  let typ = (ty: Typ.t): string => typ_among(Typ.show_vars_in([ty]), ty);
};

let prn = sprintf;

/* See member_mismatch_view in CursorInspector: one phrasing, and [what]
   names the kind of member. */
let member_mismatch_string = (~what, name, ~expected, ~actual) =>
  prn(
    "%s%s is %s but its signature declares %s",
    what,
    name,
    Print.typ(actual),
    Print.typ(expected),
  );

let type_member_mismatch_string = (name, ~expected, ~actual) =>
  member_mismatch_string(~what="Type member ", name, ~expected, ~actual);

/* Why `syn` does not fit `ana`: it is wider, and an ascription would seal
   it; how their tuple shapes differ, if they do; or else the two types. */
let expectation_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): string =>
  if (Option.is_some(Typ.coercion(ctx, ~from=syn, ~to_=ana))) {
    prn(
      "Expecting type %s but got the wider type %s; an ascription seals the extra members",
      Print.typ(ana),
      Print.typ(syn),
    );
  } else {
    switch (
      LabeledTupleStaticsHelpers.shape_mismatch_message(
        ~written_size?,
        ctx,
        ~ana,
        ~syn,
      )
    ) {
    | Some(message) => message
    | None =>
      let shown = Typ.show_vars_in(~ctx, [ana, syn]);
      prn(
        "Expecting type %s but got inconsistent type %s",
        Print.typ_among(shown, ana),
        Print.typ_among(shown, syn),
      );
    };
  };

let core_mark_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
  let ana = Statics.ana_skip_explicit_nonlabel(ana);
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
  | TupleLabelError({ malformed_labels: [], duplicate_labels: [], typ, _ }) =>
    LabeledTupleStaticsHelpers.shape_mismatch_message(ctx, ~ana, ~syn=typ)
    |> Option.value(~default="Invalid tuple label")
  | TupleLabelError(_) => "Invalid tuple label"
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(ty) =>
    prn("values of type %s cannot be compared", Print.typ(ty))
  | FreeConstructor(_name) => prn("Constructor is not defined")
  | CtrPatMissingArg(name) =>
    prn("Constructor %s needs an argument in a pattern", name)
  | ExpectationMismatch({ ana, syn, written_size }) =>
    expectation_message(~written_size?, ctx, ~ana, ~syn)
  | NoMeet(PolyEq, tys)
  | NoMeet(_, tys) when Typ.is_syn_switch(ana) =>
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
      /* Only a label has a message of its own. The general one shows the
         two types, whatever their forms. */
      | _ => expectation_message(ctx, ~ana, ~syn)
      }
    };
  /* Listed explicitly (no wildcard) so a new Mark.t constructor must be
     given a message here. */
  | ExplicitNonlabel
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | BadTheorem(_)
  | IsLivelitName(_)
  | IsDeferral(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TypFreeTypeVariable(_)
  | TypDuplicateConstructor(_)
  | TypDuplicateLabels(_)
  | TypWantTypeFoundAp
  | TypWantLabel
  | TypWantProduct(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | Redundant
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | BadLivelitExpansion(_)
  | BadMacroExpansion(_)
  | InvalidLivelitDef(_)
  | LivelitNeedsTypeArgument(_)
  | LivelitNeedsArguments(_)
  | ModuleTypeMemberMismatch(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypAbstractMemberOfSignature(_)
  | ExpectedConstructor => "(static error)"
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
  | InvalidUseMode({ bad_typ, _ }) =>
    prn(
      "Cannot use type %s for number operators and literals.",
      Print.typ(bad_typ),
    )
  | BadTrivAp(ty) =>
    prn("Function argument type \"%s\" inconsistent with ()", Print.typ(ty))
  | DotOperatorRequiresTuple => "Expected a module or tuple"
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | BadLivelitExpansion({ declared, actual }) =>
    prn(
      "Livelit expands to type %s, but declares Expansion = %s",
      Print.typ(actual),
      Print.typ(declared),
    )
  | BadMacroExpansion({ expansion, splices, code, problem }) =>
    let n = List.length(splices);
    let of_splices = n == 1 ? "its splice" : prn("its %d splices", n);
    switch (problem) {
    | TooFewParameters =>
      prn(
        "The expansion's code has type %s, but must be a function of %s, to Expansion = %s",
        Print.typ(code),
        of_splices,
        Print.typ(expansion),
      )
    | SpliceParameter({ index, param }) =>
      prn(
        "The expansion's code takes %s for splice %d, whose code has type %s",
        Print.typ(param),
        index + 1,
        Print.typ(List.nth_exn(splices, index)),
      )
    | Result(result) when n == 0 =>
      prn(
        "The expansion's code has type %s, but the livelit declares Expansion = %s",
        Print.typ(result),
        Print.typ(expansion),
      )
    | Result(result) =>
      prn(
        "Applied to %s, the expansion's code has type %s, but the livelit declares Expansion = %s",
        of_splices,
        Print.typ(result),
        Print.typ(expansion),
      )
    | ErrorInCode =>
      n == 0
        ? "The expansion's code has a type error"
        : prn("The expansion's code has a type error, given %s", of_splices)
    };
  | LivelitNeedsTypeArgument(name) =>
    prn(
      "^%s takes a type argument: give it one with let ^name = ^%s@<Type> in",
      name,
      name,
    )
  | LivelitNeedsArguments(name) =>
    prn(
      "^%s takes parameters: give them with let ^name = ^%s(args) in, then use ^name",
      name,
      name,
    )
  | InvalidLivelitDef(DefNotModule) => "Livelit definition should be a module declaring types Model, Action, Expansion and members init, update, view, expand"
  | BadTheorem(typ) =>
    prn("Theorem pattern is not of the form p : t, got %s", Print.typ(typ))
  | LabelNotFound(_, _) => "Label not found"
  | ModuleMissingMembers(names) =>
    prn("Module is missing members: %s", String.concat(~sep=", ", names))
  | ModuleMemberNotFound({ name, members, type_member }) =>
    if (type_member) {
      prn(
        "%s is a type member of the module, not a value; use it in a type position",
        name,
      );
    } else {
      switch (members) {
      | [] => prn("Module has no member %s; it has no members", name)
      | _ =>
        prn(
          "Module has no member %s; its members are %s",
          name,
          String.concat(~sep=", ", members),
        )
      };
    }
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(name, ~expected, ~actual)
  | IsLivelitName({ name, _ }) =>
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
  | TypAbstractMemberOfSignature(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_) => "(internal)"
  | Redundant
  | ExpectedConstructor
  | CtrPatMissingArg(_) => "(internal)"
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

let typ_mark_string = (ctx: Ctx.t, m: Mark.t): string =>
  switch (m) {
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
    prn(
      "Label %s is not valid. Valid labels are: %s",
      name,
      String.concat(~sep=", ", labels),
    )
  | TypDuplicateLabels(labels, ty) =>
    prn(
      "Duplicate labels in type %s: %s",
      Print.typ(ty),
      String.concat(~sep=", ", labels),
    )
  | DuplicateLabel(name, _) => prn("Type %s is already defined", name)
  | TypWantProduct(ty) =>
    switch (ty.term) {
    | Atom(_) =>
      prn(
        "%s is a base type, not a module; a module with the name of a type cannot start a type path",
        Print.typ(ty),
      )
    | _ =>
      prn("Expected a module or tuple type, found type %s", Print.typ(ty))
    }
  | TypAbstractMemberOfSignature(name) =>
    prn(
      "%s is an abstract member of a signature, not of a module; name it through a module of that signature, as M.%s",
      name,
      name,
    )
  | ModuleTypeMemberNotFound({ name, members, submodule }) => {
      let what = submodule ? "sub-module" : "type member";
      switch (members) {
      | [] => prn("Module has no %s %s; it has no %ss", what, name, what)
      | _ =>
        prn(
          "Module has no %s %s; its %ss are %s",
          what,
          name,
          what,
          String.concat(~sep=", ", members),
        )
      };
    }
  | TypWantModule({ name, typ }) =>
    prn("%s is a value of type %s, not a module", name, Print.typ(typ))
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(name, ~expected, ~actual)
  | ExpectationMismatch({ ana, syn, written_size }) =>
    expectation_message(~written_size?, ctx, ~ana, ~syn)
  /* Not marks statics puts on a type. */
  | BuiltinError(_)
  | Free(_)
  | IsBadPartialAp(_)
  | InexhaustiveMatch(_)
  | InvalidUseMode(_)
  | BadTrivAp(_)
  | DotOperatorRequiresTuple
  | TupleExtensionRequiresTuples
  | LabelNotFound(_)
  | BadOperator(_)
  | BadLivelitModel(_)
  | BadTheorem(_)
  | IsLivelitName(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | ExplicitNonlabel
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TupleLabelError(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | IsMulti
  | DuplicateVar(_)
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | BadLivelitExpansion(_)
  | BadMacroExpansion(_)
  | InvalidLivelitDef(_)
  | LivelitNeedsTypeArgument(_)
  | LivelitNeedsArguments(_) => "(static error)"
  };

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
  | InfoExp({ ctx, ana, cls, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(m) => exp_mark_to_string(~cls, ctx, ana, m)
    | None => "(static error)"
    }
  | InfoPat({ ctx, ana, cls, _ }) =>
    pat_marks_to_string(~cls, ctx, ana, marks)
  | InfoTyp({ ctx, _ }) =>
    switch (marks) {
    | [] => "(static error)"
    | ms =>
      switch (Mark.highest(ms)) {
      | Some(m) => typ_mark_string(ctx, m)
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

let term_string_of: Info.t => string =
  fun
  | InfoDrv({ term, _ }) => Print.term(Drv(term))
  | InfoExp({ user_term, _ }) => Print.term(Exp(user_term))
  | InfoPat({ user_term, _ }) => Print.term(Pat(user_term))
  | InfoTyp({ user_term, _ }) => Print.term(Typ(user_term))
  | InfoTPat({ user_term, _ }) => Print.term(TPat(user_term))
  | InfoMod({ user_term, _ }) => Print.term(Mod(user_term))
  | InfoSig({ user_term, _ }) => Print.term(Sig(user_term))
  | InfoMPat({ user_term, _ }) => Print.term(MPat(user_term))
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
