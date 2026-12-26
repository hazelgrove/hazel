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

  /* Types in error messages show outermost implicit `poly` quantifiers so
     mismatches like `id(1)` read `poly a -> a -> a` rather than `a -> a`,
     matching `CursorInspector.core_mark_err_view`. So do they the types in a
     proposition, which can be all that two `proof_of` types differ in. */
  let typ_settings = {
    ...settings,
    show_ascriptions: true,
    show_implicit_quantifiers: true,
  };

  /* A diagnostic quotes the user's term: with its annotations, even when
     evaluation hides them, and with no parentheses but the user's. Empty
     holes are shown as nothing. */
  let term = (term: Any.t): string => {
    let settings = {
      ...settings,
      show_ascriptions: true,
      parenthesization: Structural,
    };
    term
    |> ExpToSegment.any_to_segment(
         ~ctx=ExpToSegment.in_scope_everywhere,
         ~settings,
       )
    |> seg(~holes="");
  };

  /* [ty], shown among other types as [show] says (see Naming.show): a
     type variable's tag follows its name, as `T~3f2` or `T'`. Types in
     messages go through the editor's own type printer (parenthesized
     tuples, etc.); an unknown type or type hole is shown as "?". */
  let typ_among =
      (show: Typ.t => (Typ.t, Id.Map.t(Typ.shown_var)), ty: Typ.t) => {
    let (segment, shown) =
      TypToSegment.typ_to_segment_shown(~settings=typ_settings, ~show, ty);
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
      | (Grout(_) | Secondary(_) | Projector(_)) as piece => [piece];
    /* A function in a proposition is in a projector, which the tags are not
       looked for in. */
    segment
    |> remove_projectors
    |> ZipperBase.MapPiece.of_segment(tagged)
    |> seg(~holes="?");
  };

  let typ = (~ctx: Ctx.t, ty: Typ.t): string =>
    typ_among(Naming.show(~ctx, [ty]), ty);
};

let prn = sprintf;

let string_of_label_parts =
    (parts: list(LabeledTupleStaticsHelpers.message_part)): string =>
  parts
  |> List.map(
       ~f=
         fun
         | LabeledTupleStaticsHelpers.Text(s) => s
         | Label(l) => Token.quote_label_when_necessary(l),
     )
  |> String.concat(~sep="");

/* The message, saying also that a label is at fault where the types it shows
   do not tell */
let with_hidden_label =
    (ctx: Ctx.t, ~ana: option(Typ.t)=?, tys: list(Typ.t), message: string)
    : string =>
  switch (LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys)) {
  | Some(parts) => message ++ "; " ++ string_of_label_parts(parts)
  | None => message
  };

/* A message the cursor inspector also shows, as parts: printed to a string
   here, rendered to a view there. */
type part =
  | Text(string)
  | Code(string)
  | Label(string)
  /* the name of a module's member */
  | Member(string)
  | Type(Typ.t);

let string_of_parts = (~ctx: Ctx.t, parts: list(part)): string => {
  let shown =
    Naming.show(
      ~ctx,
      List.filter_map(
        parts,
        ~f=
          fun
          | Type(ty) => Some(ty)
          | Text(_)
          | Code(_)
          | Label(_)
          | Member(_) => None,
      ),
    );
  parts
  |> List.map(
       ~f=
         fun
         | Text(s)
         | Code(s)
         | Label(s)
         | Member(s) => s
         | Type(ty) => Print.typ_among(shown, ty),
     )
  |> String.concat(~sep="");
};

let codes = (names: list(Var.t)): list(part) =>
  List.intersperse(
    List.map(~f=name => Code(name), names),
    ~sep=Text(", "),
  );

/* What there is instead of a name that is not found. The first few of many: the
   inspector shows a message on one line. */
let most_listed = 5;
let some_of =
    (~sep=[Text(", ")], ~as_part: string => part, names: list(string))
    : list(part) => {
  let (listed, others) = List.split_n(names, most_listed);
  List.concat_mapi(listed, ~f=(i, name) =>
    (i == 0 ? [] : sep) @ [as_part(name)]
  )
  @ (
    switch (List.length(others)) {
    | 0 => []
    | n => [Text(sprintf(" and %d more", n))]
    }
  );
};

/* [what] names the sort of member, e.g. "type member". */
let member_not_found_parts =
    (what: string, { name, members }: Mark.member_not_found): list(part) =>
  [Text("Module has no " ++ what ++ " "), Member(name)]
  @ (
    switch (members) {
    | [] => []
    | [_, ..._] => [
        Text("; its " ++ what ++ "s are "),
        ...some_of(~as_part=m => Member(m), members),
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
    | [_, ..._] => [
        Text(" not found; the tuple's labels are "),
        ...List.intersperse(
             List.map(~f=l => Label(l), labels),
             ~sep=Text(", "),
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

/* A name nothing binds as a type: a module's says so, and which types it
   has. */
let free_type_parts = (~ctx: Ctx.t, name: Var.t): option(list(part)) =>
  Ctx.lookup_var(ctx, name)
  |> Option.bind(~f=(entry: Ctx.var_entry) => Typ.head_sig(ctx, entry.typ))
  |> Option.map(~f=s => {
       let types =
         Sig.items(s)
         |> Sig.members
         |> List.filter_map(~f=(member: Sig.member) =>
              switch (member) {
              | Type(t, _) => Some(name ++ "." ++ t)
              | Val(_) => None
              }
            );
       [Code(name), Text(" is a module, not a type")]
       @ (
         switch (types) {
         | [] => []
         | [_, ..._] => [
             Text("; its types are "),
             ...some_of(~as_part=t => Code(t), types),
           ]
         }
       );
     });

let sig_let_not_a_name = "Not a member name: a signature declares members one at a time, each as let name : Type or module Name : Type";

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

let compare_fun_parts = ({ ty, found }: Mark.compare_fun): list(part) =>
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

let member_not_found_string = (~ctx, what, not_found) =>
  string_of_parts(~ctx, member_not_found_parts(what, not_found));

let type_member_mismatch_string = (~ctx, name, ~expected, ~actual) =>
  string_of_parts(
    ~ctx,
    type_member_mismatch_parts(name, ~expected, ~actual),
  );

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
  | Some(parts) => string_of_label_parts(parts)
  | None =>
    let shown = Naming.show(~ctx, [ana, syn]);
    prn(
      "Expecting type %s but got inconsistent type %s",
      Print.typ_among(shown, ana),
      Print.typ_among(shown, syn),
    )
    |> with_hidden_label(ctx, ~ana, [syn]);
  };

let signature_hint =
    (~term: option(Exp.t)=?, ctx: Ctx.t, ~ana: Typ.t, ~syn: Typ.t) =>
  switch (ModuleHelpers.at_written_signature(ctx, ~ana, syn)) {
  | None => ""
  | Some(_) =>
    switch (Typ.head_sig(ctx, ana), Typ.head_sig(ctx, syn)) {
    | (Some(want), Some(have)) =>
      let extra =
        ModuleHelpers.missing_items(
          ~ana_items=Sig.items(have),
          Sig.items(want),
        );
      if (!List.is_empty(extra)) {
        "; to leave out its other members, write the signature at the module, e.g. (m : S)";
      } else if (Option.is_none(Typ.name_of(ana))) {
        "";
      } else {
        let name =
          switch (term) {
          | Some({ term: Var(x) | Constructor(x, _), _ }) => x
          /* Long expressions are clearer with a short example name. */
          | Some(_)
          | None => "m"
          };
        prn(
          "; give the argument its signature, e.g. (%s : %s)",
          name,
          Typ.pretty_print(ana),
        );
      };
    | (None, _)
    | (_, None) => ""
    }
  };

let path_error: Mark.path_error => string =
  fun
  | ComputedArgument => "Name the result of the call first, e.g. let m = f(1 + 1) in ... and use m.T"
  | SealedArgument => "This signature hides a type. Give the sealed module a name first and pass that name to the call"
  | MissingSelection(call) =>
    prn("A module is not a type. Select a type such as %s.T", call)
  | LiteralType => "A literal is not a type";

let hidden_error: Mark.hidden_error => string =
  fun
  | Unnamed(name) =>
    "Type "
    ++ name
    ++ " is hidden, and its module has no name; name the module with let first"
  | SignatureOnly(name) =>
    "The signature hides "
    ++ name
    ++ ", so only a module has it; name it through a module of that signature, as M."
    ++ name
  | Escapes(path, root) =>
    "Type "
    ++ path
    ++ " is hidden, and "
    ++ root
    ++ " is not in scope outside; return it in a module together with "
    ++ root
  | Dependent(path, root) =>
    "Type " ++ path ++ " is hidden, and " ++ root ++ " is not in scope outside"
  | Compare(path, owner) =>
    "Values of type "
    ++ path
    ++ " cannot be compared: "
    ++ owner
    ++ " hides what the type is"
  | Shadowed(path, root) =>
    "Expecting type " ++ path ++ " but got the type of another " ++ root
  | SeparateViews(name, owner) =>
    "These signatures hide "
    ++ name
    ++ " separately; write type "
    ++ name
    ++ " = "
    ++ owner
    ++ "."
    ++ name
    ++ " or make the type a parameter of the signature"
  | ExpectedSum => "Expected a sum type after readonly; type T without a definition hides it"
  | PatternOnly(ctr, owner, name, maker) =>
    "Constructor "
    ++ ctr
    ++ " of "
    ++ owner
    ++ "."
    ++ name
    ++ " can only be used in patterns outside of "
    ++ owner
    ++ Option.value_map(maker, ~default="", ~f=x =>
         "; " ++ owner ++ "." ++ x ++ " makes one"
       )
  | PrivateMember(name, owner) =>
    "Member " ++ name ++ " is private to " ++ owner
  | PrivateDeclared(name) =>
    "Member " ++ name ++ " is private but its signature declares it"
  | ReboundReadonly(name) =>
    "This member needs readonly type "
    ++ name
    ++ ", but a later declaration replaces "
    ++ name
  | ExposedReadonly(name) =>
    "Type member " ++ name ++ " is readonly but its signature shows it"
  | MisplacedPrivate => "private can only precede let in a module"
  | PrivateInSignature => "A signature cannot declare private members"
  | MisplacedReadonly => "readonly must precede a type with a sum definition in a module or signature";

let core_mark_string =
    (~term=?, ~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, m: Mark.t): string => {
  switch (m) {
  | HiddenType(problem) => hidden_error(problem)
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
  | UnexpectedLabelSort(_) => "Unexpected label sort"
  | BadToken(token) => prn("\"%s\" isn't a valid token", token)
  | IsMulti => "Broken expression"
  | CompareFun(c) => string_of_parts(~ctx, compare_fun_parts(c))
  | FreeConstructor(_name) => prn("Constructor is not defined")
  | CtrPatMissingArg(name) =>
    prn("Constructor %s needs an argument in a pattern", name)
  | ExpectationMismatch({ ana, syn, written_size }) =>
    expectation_message(~written_size?, ctx, ~ana, ~syn)
    ++ signature_hint(~term?, ctx, ~ana, ~syn)
  | NoMeet(PolyEq, tys)
  | NoMeet(_, tys) when Typ.is_syn_switch(ana) =>
    let tys = Typ.of_source(tys);
    prn(
      "Expecting %s to have consistent types but got types: %s",
      String.lowercase(Cls.elements_noun(cls)),
      List.map(~f=Print.typ_among(Naming.show(~ctx, tys)), tys)
      |> String.concat(~sep=", "),
    )
    |> with_hidden_label(ctx, tys);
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
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | SigLetNotAName
  | ModuleTypeMemberMismatch(_)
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
  | TypInvalidPath(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | IsDeferral(_)
  | Redundant
  | ExpectedConstructor
  | MisplacedParameters
  | ExpectedStringLiteral => "(static error)"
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
      /* The type of a derivation's variable is a builtin sort. */
      Print.typ(~ctx=Ctx.empty, actual),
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
  let common_from_core = () => core_mark_string(~term?, ~cls, ctx, ana, m);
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
      Print.typ(~ctx, ty),
    )
  | BuiltinError(AtLeast2Arguments) => "Must have 2 or more direct arguments"
  | BuiltinError(Exactly2Arguments) => "Must have exactly 2 direct arguments"
  | BuiltinError(ArgumentMustBeListOfTuples) => "Argument must be a list of labeled tuples"
  | BuiltinError(PivotLabelIsNotString(ty)) =>
    prn("Pivot column must be a string, but got: %s", Print.typ(~ctx, ty))
  | InvalidUseMode({ bad_typ, _ }) =>
    prn(
      "Cannot use type %s for number operators and literals.",
      Print.typ(~ctx, bad_typ),
    )
  | BadTrivAp(ty) =>
    prn(
      "Function argument type \"%s\" inconsistent with ()",
      Print.typ(~ctx, ty),
    )
  | DotOperatorRequiresTuple =>
    string_of_parts(~ctx, dot_requires_module_or_tuple_parts)
  | ExpectedStringLiteral => "Expected a string literal"
  | TupleExtensionRequiresTuples => "Expected tuples for both arguments"
  | BadOperator(_) => "Invalid operator"
  | BadLivelitModel(_) => "Bad internal livelit model"
  | BadTheorem(typ) =>
    prn(
      "Theorem pattern is not of the form p : t, got %s",
      Print.typ(~ctx, typ),
    )
  | LabelNotFound(name, labels) =>
    string_of_parts(~ctx, label_not_found_parts(name, labels))
  | HiddenType(problem) => hidden_error(problem)
  | ModuleMissingMembers(names) =>
    string_of_parts(~ctx, module_missing_members_parts(names))
  | ModuleMemberNotFound(not_found) =>
    member_not_found_string(~ctx, "member", not_found)
  | ModuleMemberIsType(name) =>
    string_of_parts(~ctx, module_member_is_type_parts(name))
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(~ctx, name, ~expected, ~actual)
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
  | TypInvalidPath(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | SigDuplicateMember(_)
  | SigLetNotAName => "(internal)"
  | Redundant
  | ExpectedConstructor
  | MisplacedParameters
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
    let example =
      Option.bind(term, ~f=term =>
        ImplicitQuantification.example_instantiation(ctx, term, ~ana, ~syn)
      );
    common_from_core()
    ++ (
      switch (example) {
      | Some(example) => "; apply it to type arguments, e.g. " ++ example
      | None => ""
      }
    );
  };
};

let misplaced_parameters = "Parameters belong on the name of a function or module definition";
let pat_marks_to_string =
    (~cls: Cls.t, ctx: Ctx.t, ana: Typ.t, marks: list(Mark.t)): string =>
  switch (marks) {
  | [Redundant, ...tl] =>
    switch (Mark.highest(tl)) {
    | None => "Redundant"
    | Some(m) =>
      core_mark_string(~cls, ctx, ana, m) ++ "; pattern is redundant"
    }
  | [MisplacedParameters, ..._] => misplaced_parameters
  | [ExpectedConstructor, ..._] => "Expected a constructor"
  /* As in the cursor inspector: any other mark is said by itself, the
     highest one first. */
  | _ =>
    switch (Mark.highest(marks)) {
    | None => "(static error)"
    | Some(m) => core_mark_string(~cls, ctx, ana, m)
    }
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
  | TypFreeTypeVariable(name) =>
    switch (free_type_parts(~ctx, name)) {
    | Some(parts) => string_of_parts(~ctx, parts)
    | None => prn("Type variable %s is not bound", name)
    }
  | TypVariableCalled({ name, called }) =>
    prn("Type variable %s is called %s in this definition", name, called)
  | BadToken(token) => prn("\"%s\" isn't a valid type token", token)
  | TypWantConstructorFoundAp => "Expected a constructor, found application"
  | TypWantConstructorFoundType(ty) =>
    prn("Expected a constructor, found type %s", Print.typ(~ctx, ty))
  | TypInvalidPath(problem) => path_error(problem)
  | TypWantTypeFoundAp => "Constructor application must be in sum"
  | TypDuplicateConstructor(name) =>
    prn("Constructor %s already used in this sum", name)
  | TypParseFailure => "Parse failure"
  | TypWantProduct(ty) => string_of_parts(~ctx, want_product_parts(ty))
  | HiddenType(problem) => hidden_error(problem)
  | ModuleTypeMemberNotFound(member, not_found) =>
    member_not_found_string(
      ~ctx,
      TypExpectation.module_member_to_string(member),
      not_found,
    )
  | TypWantModule({ name, typ }) =>
    string_of_parts(~ctx, want_module_parts(name, typ))
  | TypFreePathRoot(name) =>
    string_of_parts(~ctx, free_path_root_parts(name))
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    type_member_mismatch_string(~ctx, name, ~expected, ~actual)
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
  | MisplacedParameters
  | ExpectedStringLiteral
  | IsMulti
  | SigLetNotAName
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | DuplicateVar(_) => "(static error)"
  };

/* A token or a term where an item of a signature belongs. */
let sig_not_an_item = "A signature item begins with let, type or module";

let sig_mark_string: Mark.t => string =
  fun
  | HiddenType(problem) => hidden_error(problem)
  | SigDuplicateMember(member) => {
      let (kind, name) =
        switch (member) {
        | Val(name, _) => ("Member", name)
        | Type(name, _) => ("Type member", name)
        };
      prn("%s %s is declared more than once in this signature", kind, name);
    }
  | SigLetNotAName => sig_let_not_a_name
  | BadToken(_)
  | IsMulti => sig_not_an_item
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
  | BadOperator(_)
  | BadLivelitModel(_)
  | BadTheorem(_)
  | IsLivelitName(_)
  | ExpectationMismatch(_)
  | ModuleTypeMemberMismatch(_)
  | BadLabel(_)
  | InvalidLabel(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TPatParamNotAtAliasHead(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypFunApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypInvalidPath(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | ExpectedStringLiteral
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | MisplacedParameters
  | DuplicateLabel(_)
  | DuplicateVar(_) => "(static error)";

let tpat_mark_string: Mark.t => string =
  fun
  | HiddenType(problem) => hidden_error(problem)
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
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | ModuleTypeMemberMismatch(_)
  | ModuleTypeMemberNotFound(_)
  | TypWantModule(_)
  | TypFreePathRoot(_)
  | SigDuplicateMember(_)
  | SigLetNotAName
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
  | TypInvalidPath(_)
  | TypWantTypeFoundAp
  | TypWantProduct(_)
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
  | MisplacedParameters
  | ExpectedStringLiteral
  | IsMulti
  | DuplicateLabel(_) => "(static error)";

let string_of_marks = (info: Info.t, marks: list(Mark.t)): string =>
  switch (info) {
  | InfoDrv(drv) =>
    switch (DrvInfo.error_of(drv)) {
    | Some(err) => drv_error(err)
    | None => "(static error)"
    }
  | InfoExp({ ctx, ana, cls, user_term, _ }) =>
    switch (Mark.highest(marks)) {
    | Some(m) =>
      String.concat(
        ~sep="; ",
        List.map(
          [m, ...Mark.beside_members(marks)],
          ~f=exp_mark_to_string(~cls, ~term=user_term, ctx, ana),
        ),
      )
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
    | Some(ModuleTypeMemberNotFound(_) as m) => typ_mark_string(ctx, m)
    | Some(m) =>
      exp_mark_to_string(~cls, ctx, Unknown(Internal) |> Typ.temp, m)
    | None => "(static error)"
    }
  /* So has a module's name. */
  | InfoMPat({ ctx, cls, _ })
  | InfoMod({ ctx, cls, _ }) =>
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
