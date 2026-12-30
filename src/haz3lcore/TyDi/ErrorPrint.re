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

  /* An outermost implicit `poly` is left out before a type is printed
     (typ_among). Those of the types in a proposition show, as they can be all
     that two `proof_of` types differ in. */
  let typ_settings = {
    ...settings,
    show_ascriptions: true,
    show_implicit_quantifiers: true,
  };

  /* User-written terms: an empty hole is shown as nothing. Use
     any_to_segment so DynamicErrorHole and Filter(Residue(_)) are stripped
     by the parenthesizer instead of raising in exp_to_pretty. */
  let term = (term: Any.t): string =>
    term
    |> ExpToSegment.any_to_segment(
         ~settings={
           ...settings,
           parenthesization: Structural,
           show_ascriptions: true,
         },
       )
    |> seg(~holes="");

  /* [ty], shown in [ctx] among other types, [together] (see Typ.show_vars_in):
     a type variable's tag follows its name, as `T~3f2` or `T'`. Types in
     messages go through the editor's own type printer (parenthesized
     tuples, etc.); an unknown type or type hole is shown as "?". What shows of
     each type, [shown_type] gives. Given [ctx] and [together], it reads those
     types once for all that it then shows. */
  let typ_with =
      (~shown_type: Typ.t => Typ.t, ctx: Ctx.t, together: list(Typ.t))
      : (Typ.t => string) => {
    let show = Typ.show_vars_in(~ctx, List.map(together, ~f=shown_type));
    ty => {
      let (segment, shown) =
        TypToSegment.typ_to_segment_shown(
          ~settings=typ_settings,
          ~show,
          shown_type(ty),
        );
      let tagged: ZipperBase.MapPiece.updater =
        fun
        | Tile(t) as piece =>
          switch (Id.Map.find(shown, t.id)) {
          | Some({ written, tag: Some(tag), _ }) =>
            let (form, sort) =
              Form.classify_label(t.sort, [written ++ tag]);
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
        | (Grout(_) | Secondary(_) | Projector(_)) as piece => [piece];
      /* A function in a proposition is in a projector, which the tags are not
         looked for in. */
      segment
      |> remove_projectors
      |> ZipperBase.MapPiece.of_segment(tagged)
      |> seg(~holes="?");
    };
  };

  let reads_alike = (ctx: Ctx.t, together: list(Typ.t)): bool => {
    let has_implicit_poly = ty =>
      Option.is_some(
        ImplicitQuantification.split_implicit_poly(Typ.as_displayed(ty)),
      );
    /* [of_constructor]: also without a written `poly`. */
    let alike = (~of_constructor) => {
      let shown_type =
        ImplicitQuantification.shown_type(~of_constructor, ctx);
      let text = typ_with(~shown_type, ctx, together);
      let read = Hashtbl.create((module String));
      List.exists(
        together,
        ~f=ty => {
          let ty' = Hashtbl.find_or_add(read, text(ty), ~default=() => ty);
          !phys_equal(ty, ty')
          && !
               Typ.fast_equal(
                 Typ.normalize(ctx, ty),
                 Typ.normalize(ctx, ty'),
               );
        },
      );
    };
    List.exists(together, ~f=has_implicit_poly)
    && (alike(~of_constructor=false) || alike(~of_constructor=true));
  };

  /* An outermost `poly` that nobody wrote is left out, as in the inspector,
     unless the types would read alike. */
  let typ_among = (ctx: Ctx.t, together: list(Typ.t)): (Typ.t => string) => {
    let shown_type =
      reads_alike(ctx, together)
        ? Fn.id : ImplicitQuantification.shown_type(ctx);
    typ_with(~shown_type, ctx, together);
  };

  let typ_in = (ctx: Ctx.t, ty: Typ.t): string => typ_among(ctx, [ty], ty);
  let typ = typ_in(Ctx.empty);
};

let prn = sprintf;

let string_of_parts = (ctx: Ctx.t, parts: list(Message.part)): string =>
  parts
  |> List.map(
       ~f=
         fun
         | Message.Text(s)
         | Code(s) => s
         | Label(l) => Token.quote_label_when_necessary(l)
         | Typ(ty) => Print.typ_in(ctx, ty),
     )
  |> String.concat(~sep="");

/* The message, saying also what is at fault where the types it shows do not
   tell */
let with_unsaid =
    (ctx: Ctx.t, ~ana: option(Typ.t)=?, tys: list(Typ.t), message: string)
    : string =>
  switch (LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys)) {
  | Some(parts) => message ++ "; " ++ string_of_parts(ctx, parts)
  | None => message
  };

/* Why `syn` does not fit `ana`: how their tuple shapes differ, if they do,
   or else the two types. */
let expectation_message =
    (~written_size=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t): string =>
  switch (
    LabeledTupleStaticsHelpers.shape_mismatch_message(
      ~written_size?,
      ctx,
      ~ana,
      ~syn,
    )
  ) {
  | Some(parts) => string_of_parts(ctx, parts)
  | None =>
    let typ = Print.typ_among(ctx, [ana, syn]);
    prn(
      "Expecting type %s but got inconsistent type %s",
      typ(ana),
      typ(syn),
    )
    |> with_unsaid(ctx, ~ana, [syn]);
  };

let core_mark_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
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
  | ExpectedSignatureName => "Expected a variable name in a signature"
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(ty) =>
    prn("values of type %s cannot be compared", Print.typ_in(ctx, ty))
  | FreeConstructor(_name) => prn("Constructor is not defined")
  | CtrPatMissingArg(name) =>
    prn("Constructor %s needs an argument in a pattern", name)
  | ExpectationMismatch({ ana, syn, written_size }) =>
    expectation_message(~written_size?, ctx, ~ana, ~syn)
  | NoMeet(wrap, tys) =>
    let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
    switch (wrap, Typ.is_syn_switch(ana), Typ.meet(ctx, ana, syn)) {
    | (PolyEq, _, _)
    | (_, true, _)
    | (_, false, Some(_)) =>
      let tys = Typ.of_source(tys);
      prn(
        "Expecting %s to have consistent types but got types: %s",
        String.lowercase(Cls.elements_noun(cls)),
        List.map(~f=Print.typ_among(ctx, tys), tys)
        |> String.concat(~sep=", "),
      )
      |> with_unsaid(ctx, tys);
    | (_, false, None) =>
      switch (ana.term, syn.term) {
      | (Label(_), _) => "Invalid label"
      /* Only a label has a message of its own. The general one shows the
         two types, whatever their forms. */
      | _ => expectation_message(ctx, ~ana, ~syn)
      }
    };
  /* Sort-specific marks, printed by the callers */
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
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedStringLiteral => "(static error)"
  };
};

let drv_error = (ctx: Ctx.t): (DrvInfo.error => string) =>
  fun
  | DrvInfo.BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | DrvInfo.MultiHole => "Multiple holes in term"
  | DrvInfo.FreeVar => "Free variable"
  | DrvInfo.VarNoJoin(expect, actual) =>
    prn(
      "Expecting variable to have a derivation sort %s but got %s",
      DrvSort.to_string(expect),
      Print.typ_in(ctx, actual),
    )
  | DrvInfo.NoJoin(expect, actuals) =>
    prn(
      "Expecting terms to have a derivation sort of %s but got potential derivation sorts: %s",
      DrvSort.to_string(expect),
      List.map(~f=DrvSort.to_string, actuals) |> String.concat(~sep=", "),
    );

let exp_mark_to_string =
    (~cls: Cls.t, ~term: option(Exp.t)=?, ctx: Ctx.t, ana: Typ.t, m: Mark.t)
    : string => {
  let common_from_core = () => core_mark_string(~cls, ctx, ana, m);
  switch (m) {
  | Free("abs") when Typ.is_arrow(Typ.weak_head_normalize(ctx, ana)) => "Variable abs is not bound (for integer absolute value, use abs_int)"
  | Free(name) => "Variable " ++ name ++ " is not bound"
  | InexhaustiveMatch(_) => "Match is not exhaustive"
  | IsDeferral(InAp | InApNth(_)) => "(internal)"
  | IsDeferral(OutsideAp) => "Unused deferral"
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
      Print.typ_in(ctx, ty),
    )
  | BuiltinError(AtLeast2Arguments) => "Must have 2 or more direct arguments"
  | BuiltinError(Exactly2Arguments) => "Must have exactly 2 direct arguments"
  | BuiltinError(ArgumentMustBeListOfTuples) => "Argument must be a list of labeled tuples"
  | BuiltinError(PivotLabelIsNotString(ty)) =>
    prn("Pivot column must be a string, but got: %s", Print.typ_in(ctx, ty))
  | InvalidUseMode({ bad_typ, _ }) =>
    prn(
      "Cannot use type %s for number operators and literals.",
      Print.typ_in(ctx, bad_typ),
    )
  | BadTrivAp(ty) =>
    prn(
      "Function argument type \"%s\" inconsistent with ()",
      Print.typ_in(ctx, ty),
    )
  | DotOperatorRequiresTuple => "Expected a tuple"
  | ExpectedStringLiteral => "Expected a string literal"
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | BadTheorem(typ) =>
    prn(
      "Theorem pattern is not of the form p : t, got %s",
      Print.typ_in(ctx, typ),
    )
  | LabelNotFound(_) => "Label not found"
  | IsLivelitName({ name, _ }) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None => "Livelit unbound and not found"
    | Some(_) => "(internal)"
    }
  | TypFunApplyArityMismatch({ expected, actual }) =>
    prn(
      "The polymorphic value takes %d type argument%s, got %d",
      expected,
      expected == 1 ? "" : "s",
      actual,
    )
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_) => "(internal)"
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | CtrPatMissingArg(_) => "(internal)"
  | FreeConstructor(_)
  | BadToken(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  | ExpectationMismatch({ ana, syn, _ }) =>
    switch (
      Option.bind(term, ~f=term =>
        ImplicitQuantification.type_arguments_message(
          ctx,
          term,
          ~with_subject=true,
          ~ana,
          ~syn,
        )
      )
    ) {
    | Some(parts) => string_of_parts(ctx, parts)
    | None => common_from_core()
    }
  };
};

let pat_mark_to_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string =>
  switch (m) {
  | ExpectedConstructor => "Expected a constructor"
  /* Every other mark on a pattern is formatted by core_mark_string. */
  | _ => core_mark_string(~cls, ctx, ana, m)
  };

let pat_marks_to_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, marks: list(Mark.t)): string => {
  let (redundants, others) =
    List.partition_tf(marks, ~f=Poly.equal(Mark.Redundant));
  switch (redundants, Mark.highest(others)) {
  | ([_, ..._], None) => "Redundant"
  | ([_, ..._], Some(m)) =>
    pat_mark_to_string(~cls, ctx, ana, m) ++ "; pattern is redundant"
  | ([], Some(m)) => pat_mark_to_string(~cls, ctx, ana, m)
  | ([], None) => "(static error)"
  };
};

let typ_mark_string = (ctx: Ctx.t, m: Mark.t): string =>
  switch (m) {
  | TypFreeTypeVariable(name)
      when ImplicitQuantification.is_left_out(ctx, name) =>
    prn(
      "Type variable %s is not bound; write typfun %s -> ... to bind it",
      name,
      name,
    )
  | TypFreeTypeVariable(name) => prn("Type variable %s is not bound", name)
  | TypVariableCalled({ name, called }) =>
    prn("Type variable %s is called %s in this definition", name, called)
  | BadToken(token) => prn("\"%s\" isn't a valid type token", token)
  | TypWantConstructorFoundAp => "Expected a constructor, found application"
  | TypWantConstructorFoundType(ty) =>
    prn("Expected a constructor, found type %s", Print.typ_in(ctx, ty))
  | TypWantTypeFoundAp => "Constructor application must be in sum"
  | TypDuplicateConstructor(name) =>
    prn("Constructor %s already used in this sum", name)
  | TypParseFailure => "Parse failure"
  | TypEntryDependsOnItself(ty) =>
    prn("The type of entry %s depends on itself", Print.typ_in(ctx, ty))
  | TypWantProduct(ty) =>
    prn("Expected a tuple type, found type %s", Print.typ_in(ctx, ty))
  | TypKindMismatch({ expected: Type, actual: Arrow(_) as actual }) =>
    prn(
      "Expected a type, but found a type function of kind %s; apply it to type arguments, e.g. %s",
      TypKind.to_string(actual),
      TypKind.example_application(~name="T", actual),
    )
  | TypKindMismatch({ expected, actual }) =>
    prn(
      "Expected kind %s, found kind %s",
      TypKind.to_string(expected),
      TypKind.to_string(actual),
    )
  | TypParamApplyNonArrowKind(_) => "Only type functions take type arguments"
  | TypParamApplyArityMismatch({ expected, actual, _ }) =>
    prn(
      "The type function expects %d type argument%s, got %d",
      expected,
      expected == 1 ? "" : "s",
      actual,
    )
  | ExpectationMismatch({ ana, syn, written_size }) =>
    expectation_message(~written_size?, ctx, ~ana, ~syn)
  | BadLabel(_) => "Invalid label"
  /* Not marks statics puts on a type. The marks on a label in it are on the
     label's own node. */
  | InvalidLabel(_)
  | DuplicateLabel(_)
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
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | TypFunApplyArityMismatch(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateVar(_) => "(static error)"
  };

let tpat_mark_string: Mark.t => string =
  fun
  | TPatNotAVar(NotAParameter) => "Expected a type parameter, a name such as a"
  | TPatNotAVar(NotCapitalized | Other) => "Not a valid type name" //TODO: elaborate
  | TPatShadowsType(name, _) => "Can't shadow type " ++ name //TODO: elaborate
  | DuplicateVar(name, _) => prn("Duplicate type variable %s", name)
  | TPatParamNotAtAliasHead(name) =>
    prn(
      "%s(...) declares a parameterized type, which is only allowed as the name in a type alias",
      name,
    )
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
  | ExpectationMismatch(_)
  | BadToken(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | TypEntryDependsOnItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateLabel(_) => "(static error)";

let string_of_marks = (info: Info.t, marks: list(Mark.t)): string =>
  switch (info) {
  | InfoDrv(drv) =>
    switch (DrvInfo.error_of(drv)) {
    | Some(err) => drv_error(drv.ctx, err)
    | None => "(static error)"
    }
  | InfoExp({ ana, cls, user_term, _ } as exp) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      let ctx = Info.ctx_of_mark(exp, m);
      exp_mark_to_string(~cls, ~term=user_term, ctx, ana, m);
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
  /* A label has no expected type of its own; its marks read as they would
     on the expression holding it. */
  | InfoLabel({ ctx, cls, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(IsMulti) => "Expected a single label"
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  /* Likewise a module name or signature item. */
  | InfoSig({ ctx, cls, _ })
  | InfoMPat({ ctx, cls, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  | InfoMod(_)
  | Secondary(_) => "(static error)"
  };

let format_error = (term, error) =>
  prn("Error in term:\n  %s\nNature of error: %s", term, error);

let term_string_of: Info.t => string =
  fun
  | InfoDrv({ term, _ }) => Print.term(Drv(term))
  | InfoExp({ user_term, _ }) => Print.term(Exp(user_term))
  /* As it is written, without the label it is inferred to have. */
  | InfoPat({
      label_inference:
        Some(SingletonLabelInference({ pre_labeled_info: written, _ })),
      _,
    }) =>
    Print.term(Pat(written.user_term))
  | InfoPat({ user_term, _ }) => Print.term(Pat(user_term))
  | InfoTyp({ user_term, _ }) => Print.term(Typ(user_term))
  | InfoTPat({ user_term, _ }) => Print.term(TPat(user_term))
  | InfoMod({ user_term, _ }) => Print.term(Mod(user_term))
  | InfoSig({ user_term, _ }) => Print.term(Sig(user_term))
  | InfoMPat({ user_term, _ }) => Print.term(MPat(user_term))
  | InfoLabel({ user_term, _ }) => Print.term(Label(user_term))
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
