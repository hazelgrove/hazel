open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;
open Poly;
module Readings = Haz3lcore.TypeReadings;

let expanded = (place: TypeOutlineView.place) =>
  switch (place) {
  | Panel(_) => true
  | Bar
  | Context(_)
  | Probe(_)
  | Scope(_)
  | Comparison(_) => false
  };
let errc = "error";
let warnc = "warning";
let okc = "ok";
let div_err = div(~attrs=[clss(["status", errc])]);
let div_ok = div(~attrs=[clss(["status", okc])]);
/* Unmarked, but what is written does not fit what is expected: the error is
   marked further down. */
let div_ok_or_neutral = (types: Readings.types) =>
  switch (types) {
  | Inconsistent(_) => div(~attrs=[clss(["status", "neutral"])])
  | Self(_)
  | Expected(_)
  | Equal(_)
  | Consistent(_) => div_ok
  };
let code_box_container = x => div_c("code-box-container", [x]);
/* When true, prefixes type displays with ":" (e.g. ": Int").
   Appropriate in the cursor inspector but not in the error sidebar. */
let colon_prefix = show_type_colon => show_type_colon ? [text(":")] : [];

let code = (code: string): Node.t => div_c("code", [text(code)]);

/* An inline code name wearing its sort's token color (editor.css's
   `.code .token.<Sort>`), also inside error messages. */
let token_view = (cls: string, name: string): Node.t =>
  span(
    ~attrs=[clss(["code", "code-name"])],
    [span(~attrs=[clss(["token", cls])], [text(name)])],
  );

let label_view = (label: string): Node.t =>
  token_view("Label", Haz3lcore.Token.quote_label_when_necessary(label));

let member_view = (name: string): Node.t =>
  token_view("Mod", Haz3lcore.Token.quote_label_when_necessary(name));

let name_list_view = (view: string => Node.t, names: list(string)): Node.t =>
  span(List.intersperse(List.map(~f=view, names), ~sep=text(", ")));

let label_list_view = (labels: list(string)): Node.t =>
  name_list_view(label_view, labels);

/* A type is a piece of the line of its own, as in any message: its `div` would
   break a `span` around it. */
let parts_view =
    (~note_ctx=?, ~view_type: Typ.t => Node.t, parts: list(Message.part))
    : list(Node.t) => {
  let is_type: Message.part => bool =
    fun
    | Typ(_) => true
    | Text(_)
    | Label(_)
    | Member(_)
    | Code(_) => false;
  let part_view: Message.part => Node.t =
    fun
    | Text(s) => text(s)
    | Label(l) => label_view(l)
    | Member(s) => member_view(s)
    /* Within the line, which code's own `div` would break. */
    | Code(s) => span_c("code", [text(s)])
    | Typ(ty) => view_type(ty);
  parts
  |> List.group(~break=(a, b) => is_type(a) || is_type(b))
  |> List.map(
       ~f=
         fun
         | [Message.Typ(_) as part] => part_view(part)
         | parts => {
             let attrs =
               switch (note_ctx) {
               | None => []
               | Some(ctx) => [
                   clss(["ci-note"]),
                   Attr.title(
                     Haz3lcore.ErrorPrint.string_of_parts(ctx, parts),
                   ),
                 ]
               };
             span(~attrs, List.map(parts, ~f=part_view));
           },
     );
};

let invalid_label_view =
    (name: string, expected: list(string)): list(Node.t) =>
  switch (expected) {
  | [] => [
      span([
        text("Invalid label: "),
        label_view(name),
        text(". No labels were expected."),
      ]),
    ]
  | _ => [
      span([
        text("Invalid label: "),
        label_view(name),
        text(" is not part of the expected labels: "),
        label_list_view(expected),
      ]),
    ]
  };

let duplicate_label_view = (name: string): list(Node.t) => [
  span([text("Duplicate label: "), label_view(name)]),
];

let introduced_labels_parts =
    (~prefix: string, labels: list(LabeledTuple.label)): list(Node.t) =>
  switch (labels) {
  | [] => []
  | [a] => [text(prefix ++ " automatically adding label "), label_view(a)]
  | _ => [
      text(prefix ++ " automatically adding labels "),
      label_list_view(labels),
    ]
  };

let cls_view = (ci: Info.t): Node.t => {
  let cls = ci |> Info.cls_of;
  let cls_text =
    switch (Info.projector_kind_of(ci)) {
    | Some(kind) => "Projector (" ++ ProjectorKind.show(kind) ++ ")"
    | None =>
      switch (cls) {
      | Typ(EmptyHole)
      | Exp(EmptyHole)
      | Pat(EmptyHole) => Info.is_label(ci) ? "Label Hole" : Cls.show(cls)
      /* Info.cls_label names every class; only a hole for a label is called
         something else here. */
      | _ => Info.cls_label(ci)
      }
    };

  div_c("syntax-class", [text(cls_text)]);
};

let ctx_toggle = (~globals: Globals.t) =>
  InspectorPanel.context_toggle(~globals);
let term_view = (~globals: Globals.t, ~status, ci) => {
  /* Drv(_) sorts have verbose type-level names like "DrvJdmt"/"DrvProp"
     via Sort.to_string (needed for pretty-printing `DrvQuoteTy`). For the
     inspector header we prefer the terse form ("Jdmt", "Prop", ...),
     keeping the ALFA prefix for object-language sorts. */
  let sort_text =
    Info.is_label(ci)
      ? "Label"
      : (
        switch (Info.sort_of(ci)) {
        | Drv(s) => DrvSort.to_string_short(s)
        | s => Sort.to_string(s)
        }
      );
  let sort_class = Info.is_label(ci) ? "Label" : ci |> Info.class_of;
  div(
    ~attrs=[clss(["ci-header", sort_class, status])],
    [
      ctx_toggle(~globals),
      div_c("term-tag", [text(sort_text)]),
      div_c("divider", [text("/")]),
      cls_view(ci),
    ],
  );
};

let code_view_settings = CodeViewable.code_view_settings;

let view_any = (~globals, any: Any.t) =>
  any
  |> CodeViewable.view_any(~globals, ~settings=code_view_settings)
  |> code_box_container;

/* A type as it reads at the cursor among the types shown with it,
   [together] (by default just itself; see Naming.show). Each type
   variable the program binds is a link to where it is bound.
   [~of_constructor]: for a constructor's own type
   (CodeViewable.own_typ). */
let view_type =
    (
      ~place,
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      ~together=?,
      ~of_constructor=false,
      typ: Typ.t,
    )
    : Node.t => {
  CodeViewable.view_linked_typ(
    ~outline=place,
    ~globals,
    ~ctx,
    ~together?,
    ~of_constructor,
    typ,
  )
  |> code_box_container;
};

/* A name shown as type syntax that refers to no type variable in scope: a
   sum's constructor, or the binder at the cursor. Unlike view_type, it
   neither links to a binding nor carries a tag. */
let view_typ_name = (~globals, name: string): Node.t =>
  Var(TyVar.of_written(name))
  |> Typ.fresh
  |> CodeViewable.view_typ(~globals, ~settings=code_view_settings)
  |> code_box_container;

/* What follows the types of a message where a label is at fault that they do
   not show */
let hidden_label_view =
    (~place, ~globals: Globals.t, ~ctx, ~ana=?, tys: list(Typ.t))
    : list(Node.t) =>
  LabeledTupleStaticsHelpers.hidden_label_message(ctx, ~ana?, tys)
  |> Option.value_map(~default=[], ~f=parts =>
       parts_view(
         ~view_type=view_type(~place, ~globals, ~ctx),
         [Message.Text("; "), ...parts],
       )
     );

/* What follows a message on a value that labels were added to. */
let lifted_view =
    (
      ~view_type: Typ.t => Node.t,
      ~lifted_ty: option(Typ.t),
      ~introduced_labels: list(LabeledTuple.label),
    )
    : list(Node.t) =>
  (
    switch (lifted_ty) {
    | None => []
    | Some(lifted) => [text(" lifted to"), view_type(lifted)]
    }
  )
  @ (
    switch (introduced_labels) {
    | [] => []
    | [a] => [
        span([text("after automatically added label "), label_view(a)]),
      ]
    | _ => [
        span([
          text("after automatically added labels "),
          label_list_view(introduced_labels),
        ]),
      ]
    }
  );
let for_label_view = (label: option(LabeledTuple.label)): list(Node.t) =>
  switch (label) {
  | None => []
  | Some(l) => [span([text(" for label "), label_view(l)])]
  };

let core_mark_err_view =
    (
      ~place,
      ~globals,
      ~show_type_colon=true,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      cls: Cls.t,
      m: Mark.t,
    ) => {
  let view_type = view_type(~place, ~globals, ~ctx);
  let view_any = view_any(~globals);
  let shape_mismatch = (~written_size, ~ana, ~syn) =>
    LabeledTupleStaticsHelpers.shape_mismatch_message(
      ~written_size?,
      ctx,
      ~ana,
      ~syn,
    )
    |> Option.map(~f=parts_view(~view_type));
  let expectation_view =
      (~written_size: option(int), ~is_undecided, ~ana: Typ.t, ~syn: Typ.t) =>
    switch (shape_mismatch(~written_size, ~ana, ~syn), syn.term, ana.term) {
    | (Some(message), _, _) =>
      message @ lifted_view(~view_type, ~lifted_ty, ~introduced_labels)
    | (None, Label(syn_l), Label(an_label)) => [
        span([
          label_view(syn_l),
          text(" but expected label "),
          label_view(an_label),
        ]),
      ]
    | (None, _, _)
        when is_undecided || Haz3lcore.ErrorPrint.is_stopped(ctx, [ana, syn]) => [
        text(Haz3lcore.ErrorPrint.comparison_stopped),
      ]
    | (None, _, _) =>
      let together = [syn, ana, ...Option.to_list(lifted_ty)];
      colon_prefix(show_type_colon)
      @ TypeComparisonView.draw(
          ~place, ~globals, ~ctx, ~expected=ana, ~actual=syn, () =>
          [
            view_type(~together, syn) |> code_box_container,
            text("inconsistent with expected type"),
            view_type(~together, ana) |> code_box_container,
          ]
        )
      @ lifted_view(
          ~view_type=view_type(~together),
          ~lifted_ty,
          ~introduced_labels,
        )
      @ hidden_label_view(~place, ~globals, ~ctx, ~ana, [syn]);
    };
  (
    switch (m) {
    | BadToken(token) =>
      switch (Haz3lcore.Token.bad_token_cls(token)) {
      | BadInt => [text("Integer is too large or too small")]
      | Other => [text(sprintf("\"%s\" isn't a valid token", token))]
      }
    | BadLabel(label) => [text("Malformed label: "), view_any(label)]
    | FreeConstructor(name) => [code(name), text("not found")]
    | CtrPatMissingArg(name) => [
        code(name),
        text("needs an argument in a pattern"),
      ]
    | CtrExtraArg(name) => [code(name), text("takes no argument")]

    | InvalidLabel(name, expected_labels) =>
      invalid_label_view(name, expected_labels)
    | UnexpectedLabelSort(name) => [
        span([
          text("Label "),
          label_view(name),
          text(" is here, but another sort is expected."),
        ]),
      ]
    | IsMulti => [text("Broken expression")]

    | DuplicateVar(name, _) => [text("Duplicate Variable:"), code(name)]
    | DuplicateLabel(name, _) => duplicate_label_view(name)
    | CompareFun(c) =>
      parts_view(~view_type, Haz3lcore.ErrorPrint.compare_fun_parts(c))
    | ExpectationMismatch({ ana, syn, written_size, is_undecided }) =>
      expectation_view(~written_size, ~is_undecided, ~ana, ~syn)
      @ List.map(
          Option.to_list(
            Haz3lcore.ErrorPrint.signature_hint(ctx, ~ana, ~syn),
          ),
          ~f=text,
        )
    | NoMeet(_, tys)
        when
          Typ.is_syn_switch(ana)
          && Haz3lcore.ErrorPrint.is_stopped(ctx, Typ.of_source(tys)) => [
        text(Haz3lcore.ErrorPrint.comparison_stopped),
      ]
    | NoMeet(PolyEq, tys)
    | NoMeet(_, tys) when Typ.is_syn_switch(ana) =>
      let tys = Typ.of_source(tys);
      [
        text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
        ...List.intersperse(
             List.map(~f=ty => view_type(~together=tys, ty), tys),
             ~sep=text(","),
           ),
      ]
      @ hidden_label_view(~place, ~globals, ~ctx, tys);
    | NoMeet(wrap, _) =>
      let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
      switch (Typ.meet(ctx, ana, syn)) {
      | Some(_) => [text("Type error")]
      | None =>
        switch (ana.term, syn.term) {
        | (Label(_), _) => [
            text("Malformed label: "),
            view_any(Typ(Typ.as_shown(syn))),
          ]
        /* Only a label has a message of its own. The general one shows the
           two types, whatever their forms. */
        | _ =>
          expectation_view(
            ~written_size=None,
            ~is_undecided=false,
            ~ana,
            ~syn,
          )
        }
      };
    | ExpectedSignatureName => [
        text("Expected a variable name in a signature"),
      ]
    | ExpectedTheoremName => [text("Not a valid theorem name")]
    | Free(_)
    | InexhaustiveMatch(_)
    | IsDeferral(_)
    | IsBadPartialAp(_)
    | BuiltinError(_)
    | InvalidUseMode(_)
    | IsLivelitName(_)
    | BadTrivAp(_)
    | DotOperatorRequiresTuple
    | TupleExtensionRequiresTuples
    | LabelNotFound(_)
    | ModuleMissingMembers(_)
    | ModuleMemberNotFound(_)
    | ModuleMemberIsType(_)
    | ModuleTypeMemberMismatch(_)
    | BadOperator(_)
    | BadLivelitModel(_)
    | Redundant
    | ExpectedConstructor
    | ExpectedStringLiteral
    | TypFreeTypeVariable(_)
    | TypVariableCalled(_)
    | TypKindMismatch(_)
    | TypParamApplyNonArrowKind(_)
    | TypParamApplyArityMismatch(_)
    | TypFunApplyArityMismatch(_)
    | TypDuplicateConstructor(_)
    | TypWantPath
    | TypWantTypeFoundAp
    | TypWantProduct(_)
    | HiddenType(_)
    | ModuleTypeMemberNotFound(_)
    | TypDotOnType(_)
    | TypWantModule(_)
    | TypEntryDependsOnItself(_)
    | TypOnlyItself(_)
    | TypWantConstructorFoundType(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TPatShadowsType(_)
    | TPatNotAVar(_)
    | TPatParamNotAtAliasHead(_)
    | SigDuplicateMember(_) => [text("Type error")]
    }
  )
  @ for_label_view(inferred_label);
};

let label_not_found_view = (~view_type, name, labels): list(Node.t) =>
  parts_view(
    ~view_type,
    Haz3lcore.ErrorPrint.label_not_found_parts(name, labels),
  );

let warning_view = (~in_sidebar, warnings) => {
  /* Keep the tooltip and the styled line in the same words. */
  let words = s => (s, text(s));
  let literal = s => (s, code(s));
  /* The sidebar's notes are sentences; the inspector's end without a stop. */
  let stop = in_sidebar ? "." : "";
  let note = (warning: Warning.list_item) =>
    switch (warning) {
    | Pat(UnusedVar(name)) =>
      (in_sidebar ? [words("Warning: Variable")] : [])
      @ [literal(name), words("is unused" ++ stop)]
    };
  let (labels, nodes) = List.concat_map(warnings, ~f=note) |> List.unzip;
  let tooltip =
    in_sidebar ? [] : [Attr.title(String.concat(labels, ~sep=" "))];
  div(~attrs=[clss(["status", warnc]), ...tooltip], nodes);
};

let common_ok_view =
    (
      ~place,
      ~globals,
      ~show_type_colon=true,
      ~inferred_label,
      cls: Cls.t,
      { ctx, types, lifted_ty, introduced_labels, reordered, _ } as readings: Readings.t,
    ) => {
  let view_type =
    view_type(
      ~place,
      ~globals,
      ~ctx,
      ~together=?Readings.together(readings),
    );
  /* Why [ty], shown before this, goes by no name. */
  let names_disagree = ty =>
    Naming.disagreement(ctx, ty)
    |> Option.value_map(~default=[], ~f=((x, y)) =>
         [text("; "), view_type(x), text("and"), view_type(y)]
         @ [text("are two names for this type")]
       );
  (
    switch (cls, types) {
    | (Exp(MultiHole) | Pat(MultiHole), _) => [
        text("Expecting operator or delimiter"),
      ]
    | (Exp(EmptyHole), Self(_)) => [text("Fillable by any expression")]
    | (Pat(EmptyHole), Self(_)) => [text("Fillable by any pattern")]
    | (Exp(EmptyHole), Expected(ana)) => [
        text("Fillable by any expression of type"),
        view_type(ana),
      ]
    | (Pat(EmptyHole), Expected(ana)) => [
        text("Fillable by any pattern of type"),
        view_type(ana),
      ]
    | (_, Self({ typ, of_constructor })) =>
      switch (typ.term) {
      | Label(l) => [label_view(l)]
      | _ =>
        colon_prefix(show_type_colon)
        @ [view_type(~of_constructor, typ)]
        @ names_disagree(typ)
      }
    | (_, Expected(ana)) =>
      colon_prefix(show_type_colon) @ [view_type(ana)]
    | (_, Equal(syn)) =>
      switch (syn.term) {
      | Label(l) => [span([label_view(l), text(" is a valid label")])]
      /* Every type but a label is shown as a type. */
      | _ =>
        colon_prefix(show_type_colon)
        @ [view_type(syn)]
        @ (
          switch (lifted_ty) {
          | None => [
              span(
                [text("equals expected type")]
                @ introduced_labels_parts(~prefix=" by", introduced_labels)
                @ (reordered ? [text(" after reordering by labels")] : []),
              ),
            ]
          | Some(lifted) =>
            let tail =
              introduced_labels_parts(~prefix="by", introduced_labels)
              @ (reordered ? [text(" after reordering by labels")] : []);
            [text("equals expected type lifted to"), view_type(lifted)]
            @ (List.is_empty(tail) ? [] : [span(tail)]);
          }
        )
      }
    | (_, Consistent({ typ: syn, of_constructor }, ana)) =>
      let tail =
        introduced_labels_parts(~prefix="by", introduced_labels)
        @ (reordered ? [text(" after reordering by labels")] : []);
      (
        switch (syn.term) {
        | Label(l) => [span([label_view(l), text(" is a valid label")])]
        /* Every type but a label is shown as a type. */
        | _ =>
          colon_prefix(show_type_colon)
          @ [
            view_type(~of_constructor, syn),
            text("consistent with expected type"),
          ]
        }
      )
      @ [view_type(ana)]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (List.is_empty(tail) ? [] : [span(tail)]);
    | (_, Inconsistent(syn, ana)) =>
      colon_prefix(show_type_colon)
      @ TypeComparisonView.draw(
          ~place, ~globals, ~ctx, ~expected=ana, ~actual=syn, () =>
          [
            view_type(syn),
            text("inconsistent with expected type"),
            view_type(ana),
          ]
        )
      @ lifted_view(
          ~view_type=view_type(~of_constructor=false),
          ~lifted_ty,
          ~introduced_labels,
        )
      @ (reordered ? [text(" after reordering by labels")] : [])
      @ hidden_label_view(~place, ~globals, ~ctx, ~ana, [syn])
    }
  )
  @ for_label_view(inferred_label);
};

let entry_depends_on_itself = (view_type, ty) => [
  text("The type of entry"),
  view_type(ty),
  text("depends on itself"),
];

let underdetermined_typ_view =
    (
      ~place,
      ~globals,
      ~ctx: Ctx.t,
      underdetermined: Message.underdetermined_typ,
    ) => {
  let view_type = view_type(~place, ~globals, ~ctx);
  switch (underdetermined) {
  | EntryDependsOnItself(ty) =>
    entry_depends_on_itself(t => view_type(t), ty)
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...List.intersperse(
           List.map(~f=ty => view_type(~together=tys, ty), tys),
           ~sep=text(","),
         ),
    ]
  | ProdProjectionMissingLabel(label, labels) =>
    label_not_found_view(~view_type, label, labels)
  | ModuleMemberMissing(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        ~all=expanded(place),
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | ProdProjectionBadLabel(label) =>
    [text("Cannot determine projected type: ")]
    @ (
      switch (label.term) {
      | Invalid(token) => [code(token), text("is not a valid label")]
      | EmptyHole => [text("the label is missing")]
      | MultiHole(_) => [text("the label is not a single name")]
      | ExplicitNonlabel => [code("_"), text("names no entry")]
      | Label(name) => [label_view(name), text("names no entry")]
      }
    )
  | ProdProjectionUnknownLeft(left) => [
      text("Cannot determine projected type:"),
      view_type(left),
      text("is not a known module or tuple type"),
    ]
  };
};

let typ_ok_view = (~place, ~globals, info: Info.typ, ok: Message.ok_typ) => {
  let { ctx, cls, _ }: Info.typ = info;
  let view_definition = (name, ty) =>
    view_type(~place, ~globals, ~ctx=Naming.defining(ctx, name), ty);
  let view_type = view_type(~place, ~globals, ~ctx);
  switch (ok) {
  | Default => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label) => []
      /* The type Label is shown by the label alone; every other is said to
         be a type. */
      | _ =>
        let is_variable =
          Typ.var_of(ty) |> Option.exists(~f=Info.is_type_variable(info));
        [text(is_variable ? "is a type variable" : "is a type")];
      }
    )
  | ModulePath({ path, signature }) =>
    switch (Typ.head(ctx, signature).term) {
    | Unknown(_) => [
        view_type(path),
        text("is of unknown type, so it may be a module"),
      ]
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | Deferral
    | Label(_)
    | Parens(_)
    | Projector(_)
    | Rec(_)
    | Poly(_)
    | TypAbs(_)
    | TypParamAp(_)
    | TypTuple(_)
    | Path(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | TypeMember(_)
    | Sig(_) => [
        view_type(path),
        text("is a module with signature"),
        view_type(signature),
      ]
    }

  | TypeAlias(name, ty_lookup) => [
      view_type(Var(name) |> Typ.fresh),
      text("is equal to"),
      view_definition(name, ty_lookup),
    ]
  | WHNormalizedTo({ unnormalized, whnormalized }) => [
      view_type(unnormalized),
      text("is equal to"),
      view_type(Lazy.force(whnormalized)),
    ]
  | Kind(kind) => [text("has kind "), code(TypKind.to_string(kind))]
  | TypeFunction(ty, kind) => [
      view_type(ty),
      text("is a type function of kind "),
      code(TypKind.to_string(kind)),
    ]
  | Variant(name, sum_ty) => [
      view_typ_name(~globals, name),
      text("is a sum type constructor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~place, ~globals, ~ctx, underdetermined)
  };
};

let member_difference =
    (~place, ~globals, ~view_type, ~ctx, name, ~expected, ~actual) => {
  let ordinary = () =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.type_member_mismatch_parts(
        ~ctx,
        name,
        ~expected,
        ~actual,
      ),
    );
  if (Haz3lcore.ErrorPrint.is_stopped(ctx, [expected, actual])) {
    ordinary();
  } else {
    TypeComparisonView.draw(
      ~member=name,
      ~place,
      ~globals,
      ~ctx,
      ~expected,
      ~actual,
      ordinary,
    );
  };
};

let typ_mark_err_view = (~place, ~globals, info: Info.typ, m: Mark.t) => {
  let ctx = Haz3lcore.ErrorPrint.definition_context(info.ctx, m);
  let as_root = Cls.equal(info.cls, Typ(ModuleRef));
  let projection = TypExpectation.equal(info.expects, EntryExpected);
  let view_type = view_type(~place, ~globals, ~ctx);
  switch (m) {
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    member_difference(
      ~place,
      ~globals,
      ~view_type,
      ~ctx,
      name,
      ~expected,
      ~actual,
    )
  | TypFreeTypeVariable(name) when as_root =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.free_path_root_parts(name))
  | TypFreeTypeVariable(name)
      when ImplicitQuantification.is_left_out(ctx, name) => [
      view_typ_name(~globals, name),
      text("not found; write "),
      code("typfun " ++ name ++ " -> ..."),
      text(" to bind it"),
    ]
  | TypFreeTypeVariable(name) =>
    switch (
      Haz3lcore.ErrorPrint.free_type_parts(~all=expanded(place), ~ctx, name)
    ) {
    | Some(parts) => parts_view(~view_type, parts)
    /* Here the name means no variable: view_type would prime it, to tell it
       from the one that a `typfun` calls otherwise or leaves out. */
    | None => [view_typ_name(~globals, name), text("not found")]
    }
  /* [called] is the variable of the `typfun` that calls [name] so. Of those
     bound since, that is the first: another can have its name further in. */
  | TypVariableCalled({ name, called }) => [
      view_typ_name(~globals, name),
      text("is called"),
      {
        let written = TyVar.of_written(called);
        let is_called = (entry: Ctx.entry) =>
          switch (entry) {
          | TVarEntry({ in_term, kind: Called(_), _ }) =>
            TyVar.equal(in_term, TyVar.of_written(name))
          | TVarEntry({ kind: Singleton(_) | Abstract, _ })
          | VarEntry(_)
          | ConstructorEntry(_)
          | TheoremEntry(_)
          | LivelitEntry(_) => false
          };
        let meant =
          List.take_while(ctx.entries, ~f=entry => !is_called(entry))
          |> List.rev
          |> List.find_map(~f=(entry: Ctx.entry) =>
               switch (entry) {
               | TVarEntry({ name, in_term, kind: Abstract, _ })
                   when TyVar.equal(in_term, written) =>
                 Some(name)
               | TVarEntry(_)
               | VarEntry(_)
               | ConstructorEntry(_)
               | TheoremEntry(_)
               | LivelitEntry(_) => None
               }
             );
        view_type(Var(Option.value(meant, ~default=written)) |> Typ.fresh);
      },
      text("in this definition"),
    ]
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypKindMismatch({ expected: Type, actual: Arrow(_) as actual }) => [
      text("Expected a type, found a type function of kind "),
      code(TypKind.to_string(actual)),
      text("; apply it to type arguments, e.g. "),
      code(TypKind.example_application(~name="T", actual)),
    ]
  | TypKindMismatch({ expected, actual }) => [
      text("Expected kind "),
      code(TypKind.to_string(expected)),
      text(", found "),
      code(TypKind.to_string(actual)),
    ]
  | TypParamApplyNonArrowKind(_) => [
      text("Only type functions take type arguments"),
    ]
  | TypParamApplyArityMismatch({ callee, expected, actual, _ }) => [
      view_type(callee),
      text(" expects "),
      code(string_of_int(expected)),
      text(" argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypFunApplyArityMismatch({ expected, actual }) => [
      text("The polymorphic value takes "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantPath => [text(Haz3lcore.ErrorPrint.want_path)]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypDuplicateConstructor(name) => [
      view_typ_name(~globals, name),
      text("already used in this sum"),
    ]
  | TypParseFailure => [text("Parse failure")]
  | TypOnlyItself(name) => [text(Haz3lcore.ErrorPrint.only_itself(name))]
  | TypEntryDependsOnItself(ty) =>
    entry_depends_on_itself(t => view_type(t), ty)
  | TypWantProduct(ty) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.want_product_parts(~projection, ty),
    )
  | HiddenType(name) => [text(Haz3lcore.ErrorPrint.hidden_type(name))]
  | ModuleTypeMemberNotFound(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        ~all=expanded(place),
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | TypDotOnType(left, label) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.dot_on_type_parts(~ctx, left, label),
    )
  | TypWantModule({ name, typ }) =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.want_module_parts(name, typ))
  | BadLabel(label) => [
      text("Malformed label: "),
      view_any(~globals, label),
    ]
  /* Not of a type that is written: it is no module. */
  | ExpectationMismatch({ ana, syn, written_size, is_undecided: _ }) =>
    switch (
      LabeledTupleStaticsHelpers.shape_mismatch_message(
        ~written_size?,
        ctx,
        ~ana,
        ~syn,
      )
    ) {
    | Some(parts) => parts_view(~view_type, parts)
    | None =>
      TypeComparisonView.draw(
        ~place, ~globals, ~ctx, ~expected=ana, ~actual=syn, () =>
        [
          view_type(~together=[syn, ana], syn),
          text("inconsistent with expected type"),
          view_type(~together=[syn, ana], ana),
        ]
      )
      @ hidden_label_view(~place, ~globals, ~ctx, ~ana, [syn])
    }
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
  | IsLivelitName(_)
  | UnexpectedLabelSort(_)
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | IsDeferral(_)
  | FreeConstructor(_)
  | CtrPatMissingArg(_)
  | CtrExtraArg(_)
  | CompareFun(_)
  | NoMeet(_)
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | ExpectedStringLiteral
  | IsMulti
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | DuplicateVar(_) => [text("Type error")]
  };
};

let inexhaustive_view = (~globals, what: string, example): list(Node.t) => {
  let message =
    switch (example) {
    | Grammar.Exp(_) => "No pattern matches the value "
    | _ => what ++ " is inexhaustive. An example of a missing pattern is "
    };
  [text(message), view_any(~globals, example)];
};

let exp_mark_err_view =
    (
      ~place,
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      m: Mark.t,
      info: Info.exp,
      { ctx, lifted_ty, introduced_labels, suggestion, _ } as readings: Readings.t,
    ) => {
  let ctx = Haz3lcore.ErrorPrint.definition_context(ctx, m);
  let inferred_label = info.inferred_label;
  let view_type = view_type(~place, ~globals, ~ctx);
  let ana = info.ana;
  let from_core = () =>
    core_mark_err_view(
      ~place,
      ~globals,
      ~show_type_colon,
      ~introduced_labels,
      ~lifted_ty,
      ~inferred_label,
      ~ctx,
      ~ana,
      cls,
      m,
    );
  let common_from_core = () => div_err(from_core());
  switch (m) {
  | Free("abs") when Typ.is_arrow(Typ.head(ctx, ana)) =>
    div_err([
      code("abs"),
      text("not found; for integer absolute value, use"),
      code("abs_int"),
    ])
  | Free(name) => div_err([code(name), text("not found")])
  | InexhaustiveMatch(inner_marks, example) =>
    let cls_str = Cls.show(cls);
    let additional =
      switch (Mark.highest(inner_marks)) {
      | Some(NoMeet(PolyEq, tys)) => Some(Typ.of_source(tys))
      | Some(NoMeet(Id | List, tys)) =>
        Typ.is_syn_switch(ana) ? Some(Typ.of_source(tys)) : None
      | Some(
          BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
          InvalidUseMode(_) |
          BadTrivAp(_) |
          DotOperatorRequiresTuple |
          TupleExtensionRequiresTuples |
          LabelNotFound(_) |
          ModuleMissingMembers(_) |
          ModuleMemberNotFound(_) |
          ModuleMemberIsType(_) |
          SigDuplicateMember(_) |
          ExpectedSignatureName |
          BadOperator(_) |
          BadLivelitModel(_) |
          IsLivelitName(_) |
          ExpectationMismatch(_) |
          ModuleTypeMemberMismatch(_) |
          BadToken(_) |
          BadLabel(_) |
          InvalidLabel(_) |
          UnexpectedLabelSort(_) |
          TPatShadowsType(_) |
          TPatNotAVar(_) |
          TPatParamNotAtAliasHead(_) |
          TypFreeTypeVariable(_) |
          TypVariableCalled(_) |
          TypKindMismatch(_) |
          TypParamApplyNonArrowKind(_) |
          TypParamApplyArityMismatch(_) |
          TypFunApplyArityMismatch(_) |
          TypDuplicateConstructor(_) |
          TypWantPath |
          TypWantTypeFoundAp |
          TypWantProduct(_) |
          HiddenType(_) |
          ModuleTypeMemberNotFound(_) |
          TypDotOnType(_) |
          TypWantModule(_) |
          TypEntryDependsOnItself(_) |
          TypOnlyItself(_) |
          TypWantConstructorFoundType(_) |
          TypWantConstructorFoundAp |
          TypParseFailure |
          IsDeferral(_) |
          FreeConstructor(_) |
          CtrPatMissingArg(_) |
          CtrExtraArg(_) |
          CompareFun(_) |
          Redundant |
          ExpectedConstructor |
          ExpectedTheoremName |
          ExpectedStringLiteral |
          IsMulti |
          DuplicateLabel(_) |
          DuplicateVar(_),
        )
      | None => None
      };
    switch (additional) {
    | None => div_err(inexhaustive_view(~globals, cls_str, example))
    | Some(tys) =>
      div_err([
        div_err([
          text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
          ...List.intersperse(
               List.map(~f=ty => view_type(~together=tys, ty), tys),
               ~sep=text(","),
             )
             @ hidden_label_view(~place, ~globals, ~ctx, tys),
        ])
        |> code_box_container,
        text(". "),
        ...inexhaustive_view(~globals, cls_str, example),
      ])
    };
  | IsDeferral(InAp | InApNth(_)) =>
    div_err([
      text("(internal) deferral in application is not an error mark"),
    ])
  | IsDeferral(OutsideAp) =>
    div_err([text("Deferral must appear as a function argument")])
  | IsBadPartialAp(NoDeferredArgs) =>
    div_err([text("Expected at least one non-deferred argument")])
  | IsBadPartialAp(ArityMismatch({ expected, actual })) =>
    div_err([
      text(
        "Arity mismatch: expected "
        ++ string_of_int(expected)
        ++ " argument"
        ++ (expected == 1 ? "" : "s")
        ++ ", got "
        ++ Int.to_string(actual)
        ++ " arguments",
      ),
    ])
  | BuiltinError(e) =>
    switch (e) {
    | MissingLabels(labels) =>
      div_err([
        span([
          text("Labels not present in tuple: "),
          label_list_view(labels),
        ]),
      ])
    | ToLvsMissingLabelsOnTuple(_) =>
      div_err([
        text(
          "All entries in the argument must have labels, but some were not provided",
        ),
      ])
    | ProjectLabelsMissingLabels(labels) =>
      div_err([
        span([
          text("Projected tuple does not have the following labels: "),
          label_list_view(labels),
        ]),
      ])
    | ArgumentMustBeTuple => div_err([text("Argument must be a tuple")])
    | AtLeast2Arguments =>
      div_err([text("Must have 2 or more direct arguments")])
    | Exactly2Arguments =>
      div_err([text("Must have exactly 2 direct arguments")])
    | ArgumentMustBeListOfTuples =>
      div_err([text("First argument must be a list of labeled tuples")])
    | PivotLabelIsNotString(ty) =>
      div_err([
        text("Pivot column must be a string, but got: "),
        view_type(ty),
      ])
    }
  | InvalidUseMode({ bad_typ, _ }) =>
    div_err([
      text("Cannot use type "),
      view_type(bad_typ) |> code_box_container,
      text(" for number operators and literals."),
    ])
  | BadTrivAp(ty) =>
    div_err([
      text("Function argument type"),
      view_type(ty),
      text("inconsistent with"),
      view_type(Prod([]) |> Typ.fresh),
    ])
  | TupleExtensionRequiresTuples =>
    div_err([text("Tuple extension requires tuple")])
  | DotOperatorRequiresTuple =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.dot_requires_module_or_tuple_parts,
      ),
    )
  | ExpectedStringLiteral => div_err([text("Expected a string literal")])
  | IsLivelitName({ name, _ }) =>
    switch (Ctx.lookup_livelit(ctx, name)) {
    | None =>
      div_err([
        text("Livelit with name"),
        code(name),
        text("not found, and also, it's a livelit"),
      ])
    | Some(_) =>
      div_err([text("(internal) livelit should not surface as error")])
    }
  | BadOperator(msg) => div_err([text("Invalid operator: "), text(msg)])
  | LabelNotFound(name, labels) =>
    div_err(label_not_found_view(~view_type, name, labels))
  | HiddenType(error) =>
    div_err([text(Haz3lcore.ErrorPrint.hidden_type(error))])
  | ModuleMissingMembers(names) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.module_missing_members_parts(names),
      ),
    )
  | ModuleMemberNotFound(not_found) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.member_not_found_parts(
          ~all=expanded(place),
          "member",
          not_found,
        ),
      ),
    )
  | ModuleMemberIsType(name) =>
    div_err(
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.module_member_is_type_parts(name),
      ),
    )
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    div_err(
      member_difference(
        ~place,
        ~globals,
        ~view_type,
        ~ctx,
        name,
        ~expected,
        ~actual,
      ),
    )
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
  | TypFreeTypeVariable(_)
  | TypVariableCalled(_)
  | TypKindMismatch(_)
  | TypParamApplyNonArrowKind(_)
  | TypParamApplyArityMismatch(_)
  | TypDuplicateConstructor(_)
  | TypWantPath
  | TypWantTypeFoundAp
  | TypWantProduct(_)
  | ModuleTypeMemberNotFound(_)
  | TypDotOnType(_)
  | TypWantModule(_)
  | TypEntryDependsOnItself(_)
  | TypOnlyItself(_)
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_)
  | TPatParamNotAtAliasHead(_)
  | SigDuplicateMember(_) =>
    div_err([text("(internal) typ/tpat/sig mark on expression")])
  | TypFunApplyArityMismatch({ expected, actual }) =>
    div_err([
      text("The polymorphic value takes "),
      code(string_of_int(expected)),
      text(" type argument" ++ (expected == 1 ? "" : "s") ++ ", got "),
      code(string_of_int(actual)),
    ])
  | Redundant
  | ExpectedConstructor
  | ExpectedSignatureName
  | ExpectedTheoremName
  | CtrPatMissingArg(_) =>
    div_err([text("(internal) pattern-only mark on expression")])
  | FreeConstructor(_)
  | CtrExtraArg(_)
  | BadToken(_)
  | BadLabel(_)
  | UnexpectedLabelSort(_)
  | InvalidLabel(_, _)
  | IsMulti
  | DuplicateLabel(_, _)
  | DuplicateVar(_, _)
  | NoMeet(_)
  | CompareFun(_) => common_from_core()
  | ExpectationMismatch(_) =>
    switch (suggestion) {
    | Some(parts) =>
      let view_type = view_type(~together=?Readings.together(readings));
      div_err(
        colon_prefix(show_type_colon)
        @ parts_view(
            ~note_ctx=?show_type_colon ? Some(ctx) : None,
            ~view_type,
            parts,
          )
        @ lifted_view(~view_type, ~lifted_ty, ~introduced_labels)
        @ for_label_view(inferred_label),
      );
    | None => common_from_core()
    }
  };
};

let exp_view = (~place, ~globals, ~show_type_colon=true, info: Info.exp) => {
  let cls = info.cls;
  let readings = Readings.exp(~with_subject=!show_type_colon, info);
  switch (readings.mark) {
  | Some(m) =>
    let view = m =>
      exp_mark_err_view(
        ~place,
        ~globals,
        ~show_type_colon,
        cls,
        m,
        info,
        readings,
      );
    switch (Mark.beside_members(info.marks)) {
    | [] => view(m)
    | beside =>
      div_err(
        List.intersperse(
          List.map([m, ...beside], ~f=view),
          ~sep=text("; "),
        ),
      )
    };
  | None =>
    switch (info.message, readings.types) {
    | (Exp(AnaDeferralConsistent(_)), Expected(ana)) =>
      div_ok([
        text("Expecting type"),
        view_type(~place, ~globals, ~ctx=readings.ctx, ana),
      ])
    | (Exp(ModuleMemberNotFound(not_found)), _) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~place, ~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.member_not_found_parts(
            ~all=expanded(place),
            "member",
            not_found,
          ),
        ),
      )
    | (Exp(ModuleMemberIsType(name)), _) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~place, ~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.module_member_is_type_parts(name),
        ),
      )
    | _ =>
      div_ok_or_neutral(
        readings.types,
        common_ok_view(
          ~place,
          ~globals,
          ~show_type_colon,
          ~inferred_label=info.inferred_label,
          cls,
          readings,
        ),
      )
    }
  };
};

let pat_marks_err_view =
    (
      ~place,
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      info: Info.pat,
      { ctx, lifted_ty, introduced_labels, mark, _ }: Readings.t,
    ) => {
  let marks = info.marks;
  let ana = info.ana;
  let inferred_label = info.inferred_label;
  switch (marks) {
  | [Redundant, ..._] =>
    switch (mark) {
    | None => div_err([text("Pattern is redundant")])
    | Some(m) =>
      div_err([
        div_err(
          core_mark_err_view(
            ~place,
            ~globals,
            ~show_type_colon,
            ~inferred_label,
            ~introduced_labels,
            ~lifted_ty,
            ~ctx,
            ~ana,
            cls,
            m,
          ),
        )
        |> code_box_container,
        text("; pattern is redundant"),
      ])
    }
  | [ExpectedConstructor, ..._] => div_err([text("Expected a constructor")])
  /* Any other mark is said by itself, the highest one first (Mark.highest);
     the two above are about the pattern as a whole. */
  | _ =>
    switch (mark) {
    | None => div_err([text("(internal) pattern error but no pat syn mark")])
    | Some(m) =>
      div_err(
        core_mark_err_view(
          ~place,
          ~globals,
          ~show_type_colon,
          ~inferred_label,
          ~introduced_labels,
          ~lifted_ty,
          ~ctx,
          ~ana,
          cls,
          m,
        ),
      )
    }
  };
};

let pat_view = (~place, ~globals, ~show_type_colon=true, info: Info.pat) => {
  let cls = info.cls;
  let readings = Readings.pat(info);
  List.is_empty(info.marks)
    ? div_ok_or_neutral(
        readings.types,
        common_ok_view(
          ~place,
          ~globals,
          ~show_type_colon,
          ~inferred_label=info.inferred_label,
          cls,
          readings,
        ),
      )
    : pat_marks_err_view(
        ~place,
        ~globals,
        ~show_type_colon,
        cls,
        info,
        readings,
      );
};

let typ_view = (~place, ~globals: Globals.t, info: Info.typ): Node.t => {
  let { marks, message, _ }: Info.typ = info;
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TypOk(o)) => div_ok(typ_ok_view(~place, ~globals, info, o))
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~place, ~globals, info, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };
};

let mod_view =
    (
      ~place,
      ~globals,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~user_term: Mod.t,
      ~marks: list(Mark.t),
      ~ty: option(Typ.t),
    )
    : Node.t =>
  switch (Mark.highest(marks)) {
  | Some(InexhaustiveMatch(_, example)) =>
    div_err(inexhaustive_view(~globals, Cls.show(cls), example))
  | Some(
      BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      LabelNotFound(_) |
      ModuleMissingMembers(_) |
      ModuleMemberNotFound(_) |
      ModuleMemberIsType(_) |
      SigDuplicateMember(_) |
      ExpectedSignatureName |
      ExpectedTheoremName |
      BadOperator(_) |
      BadLivelitModel(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      BadToken(_) |
      BadLabel(_) |
      InvalidLabel(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypDuplicateConstructor(_) |
      TypWantPath |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      TypEntryDependsOnItself(_) |
      TypOnlyItself(_) |
      HiddenType(_) |
      ModuleTypeMemberNotFound(_) |
      TypDotOnType(_) |
      TypWantModule(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      ExpectedStringLiteral |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CtrExtraArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedConstructor |
      IsMulti |
      DuplicateLabel(_) |
      DuplicateVar(_),
    ) =>
    div_err([text("Type error")])
  | None =>
    /* The badge already names the class. A value item carries its
       member's name directly, even once the binder has gone. */
    let subject =
      (
        switch (user_term.term) {
        | ModType(tp, _) =>
          Option.map(TPat.alias_head(tp), ~f=((name, _, _)) =>
            TyVar.written(name)
          )
        | ModVal(x, _) => Some(x)
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModuleMod(_) => Option.bind(Mod.binder(user_term), ~f=Pat.is_var)
        }
      )
      |> Option.value_map(~default=[], ~f=x => [code(x)]);
    switch (user_term.term, ty) {
    | (EmptyHole, _) => div_ok([text("Fillable by any module item")])
    | (_, None) => div_ok(subject)
    | (_, Some(ty)) =>
      /* A type item gives its definition, the others their type. */
      let sep =
        switch (user_term.term) {
        | ModType(_) => "="
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModRenamed(_)
        | ModExp(_)
        | ModuleMod(_)
        | ModVal(_) => ":"
        };
      div_ok(subject @ [text(sep), view_type(~place, ~globals, ~ctx, ty)]);
    };
  };

let tpat_view =
    (
      ~place,
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      _: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
    )
    : Node.t => {
  let view_type = view_type(~place, ~globals, ~ctx);
  let kind_view = kind => [
    text("has kind "),
    code(TypKind.to_string(kind)),
  ];
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TPatOk(Message.Empty)) =>
      div_ok([text("Fillable with a new alias")])
    | Some(TPatOk(Message.Default)) => div_ok([])
    | Some(TPatOk(TypeAlias({ name, kind }))) =>
      div_ok([ContextInspector.alias_view(name), ...kind_view(kind)])
    | Some(TPatOk(TypeParameter({ name, kind }))) =>
      div_ok([
        ContextInspector.alias_view(name),
        text("is a type parameter and "),
        ...kind_view(kind),
      ])
    | Some(Pat(_) | Exp(_) | TypOk(_)) =>
      div_err([text("(internal) expected TPatOk")])
    | None => div_err([text("(internal) missing tpat ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | None => div_err([text("(internal) missing type pattern mark")])
    | Some(m) =>
      switch (m) {
      | TPatNotAVar(NotCapitalized) =>
        div_err([text("Not a valid type name")])
      | TPatNotAVar(NotAParameter) =>
        div_err([
          text("Expected a type parameter, a name such as"),
          code("a"),
        ])
      | TPatNotAVar(Other) => div_err([text("Expected an alias")])
      | TypOnlyItself(name) =>
        div_err([text(Haz3lcore.ErrorPrint.only_itself(name))])
      | TPatShadowsType(name, BaseTyp) =>
        div_err([
          text("Can't shadow base type"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyAlias) =>
        div_err([
          text("Can't shadow existing alias"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | TPatShadowsType(name, TyVar) =>
        div_err([
          text("Can't shadow existing type variable"),
          view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        ])
      | TPatParamNotAtAliasHead(_) =>
        div_err([
          text("This form is only allowed as the head of a type alias"),
        ])
      | DuplicateVar(name, _) =>
        div_err([text("Duplicate type variable"), code(name)])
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
      | TypWantPath
      | TypWantTypeFoundAp
      | TypWantProduct(_)
      | TypEntryDependsOnItself(_)
      | TypWantConstructorFoundType(_)
      | TypWantConstructorFoundAp
      | TypParseFailure
      | IsDeferral(_)
      | FreeConstructor(_)
      | CtrPatMissingArg(_)
      | CtrExtraArg(_)
      | CompareFun(_)
      | NoMeet(_)
      | Redundant
      | ExpectedConstructor
      | ExpectedSignatureName
      | ExpectedTheoremName
      | ExpectedStringLiteral
      | IsMulti
      | ModuleMissingMembers(_)
      | ModuleMemberNotFound(_)
      | ModuleMemberIsType(_)
      | ModuleTypeMemberMismatch(_)
      | HiddenType(_)
      | ModuleTypeMemberNotFound(_)
      | TypDotOnType(_)
      | TypWantModule(_)
      | SigDuplicateMember(_)
      | DuplicateLabel(_) => div_err([text("Type pattern error")])
      }
    }
  };
};

let label_info_view =
    (
      ~place,
      ~globals,
      { user_term, cls, ctx, marks, dot_labels, _ }: Info.label,
    ) => {
  let parts_view = parts_view(~view_type=view_type(~place, ~globals, ~ctx));
  let listed = (~as_part, sort, name, of_) =>
    parts_view(
      Message.[
        Text(sort),
        as_part(name),
        Text(of_),
        ...Haz3lcore.ErrorPrint.some_of(
             ~all=expanded(place),
             ~as_part,
             Lazy.force(dot_labels),
           ),
      ],
    );
  let is_member =
    List.mem(
      [Cls.Exp(ModuleMember), Typ(ModuleMember), Typ(ModuleRef)],
      cls,
      ~equal=Cls.equal,
    );
  switch (Mark.highest(marks)) {
  | None =>
    switch (user_term.term, Lazy.force(dot_labels)) {
    | (Label(name), []) =>
      div_ok([
        span([
          text(is_member ? Cls.show(cls) ++ " " : "Label "),
          is_member ? member_view(name) : label_view(name),
        ]),
      ])
    | (Label(name), _) when is_member =>
      div_ok(
        listed(
          ~as_part=m => Member(m),
          Cls.show(cls) ++ " ",
          name,
          " of a module with members: ",
        ),
      )
    | (Label(name), _) =>
      div_ok(
        listed(
          ~as_part=l => Label(l),
          "Label ",
          name,
          " of a tuple with labels: ",
        ),
      )
    | (EmptyHole, _) => div_ok([text("Fillable by any label")])
    | (ExplicitNonlabel, _) => div_ok([text("Explicitly unlabeled entry")])
    | (Invalid(_) | MultiHole(_), _) => div_ok([text(Cls.show(cls))])
    }
  | Some(BadToken(token)) =>
    div_err([code(token), text("is not a valid label")])
  | Some(TypWantPath) =>
    div_err([text(Haz3lcore.ErrorPrint.constructor_path)])
  | Some(ExpectedConstructor) => div_err([text("Expected a constructor")])
  | Some(IsMulti) => div_err([text("Expected a single label")])
  | Some(InvalidLabel(name, expected)) =>
    div_err(invalid_label_view(name, expected))
  | Some(DuplicateLabel(name, _)) => div_err(duplicate_label_view(name))
  | Some(LabelNotFound(name, labels)) =>
    div_err(
      parts_view(Haz3lcore.ErrorPrint.label_not_found_parts(name, labels)),
    )
  | Some(ModuleMemberNotFound(not_found)) =>
    div_err(
      parts_view(
        Haz3lcore.ErrorPrint.member_not_found_parts(
          ~all=expanded(place),
          "member",
          not_found,
        ),
      ),
    )
  | Some(ModuleMemberIsType(name)) =>
    div_err(
      parts_view(Haz3lcore.ErrorPrint.module_member_is_type_parts(name)),
    )
  | Some(HiddenType(name)) =>
    div_err([text(Haz3lcore.ErrorPrint.hidden_type(name))])
  | Some(ModuleTypeMemberNotFound(member, not_found)) =>
    div_err(
      parts_view(
        Haz3lcore.ErrorPrint.member_not_found_parts(
          ~all=expanded(place),
          TypExpectation.module_member_to_string(member),
          not_found,
        ),
      ),
    )
  /* `_` where a projection names a field. The terms a malformed label holds
     have this mark on their own infos, which own its tiles. */
  | Some(BadLabel(_)) => div_err([text("Invalid label")])
  /* Not marks statics puts on a label. */
  | Some(
      BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
      InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      BadOperator(_) |
      BadLivelitModel(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypDuplicateConstructor(_) |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      TypDotOnType(_) |
      TypWantModule(_) |
      ModuleMissingMembers(_) |
      ModuleTypeMemberMismatch(_) |
      SigDuplicateMember(_) |
      ExpectedSignatureName |
      TypEntryDependsOnItself(_) |
      TypOnlyItself(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CtrExtraArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedTheoremName |
      ExpectedStringLiteral |
      DuplicateVar(_),
    ) =>
    div_err([text("Invalid label")])
  };
};

/* A signature item: the member it declares, as a module item shows its
   own, or the error the signature attributes to it. */
let sig_view =
    (~place, ~globals, { cls, marks, member, ctx, user_term, _ }: Info.sig_)
    : Node.t =>
  switch (Mark.highest(marks)) {
  | None =>
    switch (member) {
    | Some(Val(name, ty)) =>
      div_ok([
        code(name),
        text(":"),
        view_type(~place, ~globals, ~ctx, ty),
      ])
    | Some(TypeAbstract(name, _)) =>
      let head =
        switch (user_term.term) {
        | SigType(tp, _) => Typ.pretty_print_tvar(tp)
        | _ => name
        };
      div_ok([text("Hidden type "), code(head)]);
    | Some(TypeManifest(name, ty)) =>
      div_ok([
        code(name),
        text("="),
        view_type(~place, ~globals, ~ctx, ty),
      ])
    | None =>
      switch (cls) {
      | Sig(EmptyHole) => div_ok([text("Fillable by any signature item")])
      | _ => div_ok([text(cls |> Cls.show)])
      }
    }
  | Some(SigDuplicateMember(member)) =>
    let (kind, name) =
      switch (member) {
      | Val(name, _) => ("Member ", name)
      | TypeAbstract(name, _)
      | TypeManifest(name, _) => ("Type member ", name)
      };
    div_err([
      text(kind),
      code(name),
      text(" is declared more than once in this signature"),
    ]);
  | Some((BadToken(_) | IsMulti) as mark) =>
    div_err([text(Haz3lcore.ErrorPrint.sig_mark_string(mark))])
  | Some(ExpectedSignatureName) => div_err([text("Signature error")])
  | Some(
      BuiltinError(_) | Free(_) | IsBadPartialAp(_) | InexhaustiveMatch(_) |
      InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      LabelNotFound(_) |
      ModuleMissingMembers(_) |
      ModuleMemberNotFound(_) |
      ModuleMemberIsType(_) |
      BadOperator(_) |
      BadLivelitModel(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      BadLabel(_) |
      InvalidLabel(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypDuplicateConstructor(_) |
      TypWantPath |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      TypEntryDependsOnItself(_) |
      TypOnlyItself(_) |
      HiddenType(_) |
      ModuleTypeMemberNotFound(_) |
      TypDotOnType(_) |
      TypWantModule(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      ExpectedStringLiteral |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CtrExtraArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedTheoremName |
      ExpectedConstructor |
      DuplicateLabel(_) |
      DuplicateVar(_),
    ) =>
    div_err([text("Signature error")])
  };

let mpat_view = (cls: Cls.t, user_term: MPat.t, marks: list(Mark.t)) =>
  switch (Mark.highest(marks)) {
  | None =>
    switch (user_term.term) {
    | Var(name) => div_ok([code(name), text("names a module")])
    | EmptyHole => div_ok([text("Fillable by any module name")])
    | Invalid(_)
    | MultiHole(_)
    | Arguments(_)
    | TypeParams(_)
    | Asc(_) => div_ok([text(Cls.show(cls))])
    }
  | Some(BadToken(_) | IsMulti) => div_err([text("Invalid module name")])
  /* Not marks statics puts on a module's name. */
  | Some(
      InvalidLabel(_) | LabelNotFound(_) | BadLabel(_) | BuiltinError(_) |
      Free(_) |
      IsBadPartialAp(_) |
      InexhaustiveMatch(_) |
      InvalidUseMode(_) |
      BadTrivAp(_) |
      DotOperatorRequiresTuple |
      TupleExtensionRequiresTuples |
      ModuleMissingMembers(_) |
      ModuleMemberNotFound(_) |
      ModuleMemberIsType(_) |
      SigDuplicateMember(_) |
      ExpectedSignatureName |
      ExpectedTheoremName |
      BadOperator(_) |
      BadLivelitModel(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      UnexpectedLabelSort(_) |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TPatParamNotAtAliasHead(_) |
      TypFreeTypeVariable(_) |
      TypVariableCalled(_) |
      TypKindMismatch(_) |
      TypParamApplyNonArrowKind(_) |
      TypParamApplyArityMismatch(_) |
      TypFunApplyArityMismatch(_) |
      TypDuplicateConstructor(_) |
      TypWantPath |
      TypWantTypeFoundAp |
      TypWantProduct(_) |
      TypEntryDependsOnItself(_) |
      TypOnlyItself(_) |
      HiddenType(_) |
      ModuleTypeMemberNotFound(_) |
      TypDotOnType(_) |
      TypWantModule(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CtrExtraArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedConstructor |
      ExpectedStringLiteral |
      DuplicateLabel(_) |
      DuplicateVar(_),
    ) =>
    div_err([text("Invalid module name")])
  };

/* A well-formed label of a tuple's entry, with its value's type: `b : Int` */
let entry_view =
    (~place, ~globals, label: Info.label, value: Info.t): option(Node.t) => {
  open Util.OptUtil.Syntax;
  let+ (ctx, ty) =
    switch (value) {
    | _
        when
          !List.is_empty(label.marks)
          || Option.is_none(Label.name(label.user_term)) =>
      None
    | InfoExp(info) => Some((info.ctx, Statics.refined_by_ana(info)))
    | InfoPat({ ctx, ty, _ }) => Some((ctx, ty))
    | InfoTyp({ ctx, user_term, _ }) => Some((ctx, user_term))
    | InfoDrv(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => None
    };
  div_ok(
    [view_any(~globals, Label(label.user_term))]
    @ colon_prefix(true)
    @ [view_type(~place, ~globals, ~ctx, ty)],
  );
};

let view_of_info =
    (
      ~place: TypeOutlineView.place,
      ~globals: Globals.t,
      ~entry_value: option(Info.t),
      ci,
    )
    : list(Node.t) => {
  let wrapper = status_view =>
    [status_view]
    @ (
      switch (Info.warnings_of(ci)) {
      | [_, ..._] as warnings
          when globals.settings.core.display_warnings && !Info.is_error(ci) => [
          warning_view(~in_sidebar=false, warnings),
        ]
      | []
      | [_, ..._] => []
      }
    );
  switch (ci) {
  | Secondary(_) => wrapper(div([]))
  | InfoMod({ cls, user_term, marks, ty, ctx, _ }) =>
    wrapper(mod_view(~place, ~globals, ~ctx, cls, ~user_term, ~marks, ~ty))
  | InfoSig(info) => wrapper(sig_view(~place, ~globals, info))
  | InfoMPat({ cls, user_term, marks, _ }) =>
    wrapper(mpat_view(cls, user_term, marks))
  | InfoHyp({ cls, marks, _ }) =>
    wrapper(
      switch (Mark.highest(marks)) {
      | None => div_ok([text(Cls.show(cls))])
      | Some(mark) =>
        div_err([text(Haz3lcore.ErrorPrint.string_of_marks(ci, [mark]))])
      },
    )
  | InfoLabel(info) =>
    wrapper(
      Option.bind(entry_value, ~f=entry_view(~place, ~globals, info))
      |> Option.value(~default=label_info_view(~place, ~globals, info)),
    )
  | InfoExp(ie) =>
    wrapper(exp_view(~place, ~show_type_colon=place == Bar, ~globals, ie))
  | InfoPat(ip) =>
    wrapper(pat_view(~place, ~show_type_colon=place == Bar, ~globals, ip))
  | InfoTyp(info) => wrapper(typ_view(~place, ~globals, info))
  | InfoTPat({ cls, marks, message, ctx, _ }) =>
    wrapper(tpat_view(~place, ~globals, ~ctx, cls, ~marks, ~message))
  | InfoDrv(ci) => wrapper(DrvCursorInspector.drv_view(~globals, ci))
  };
};

let info_for_view = (~quiver: bool, cursor: Cursor.cursor('action)) =>
  switch (
    quiver && !cursor.editor_read_only
      ? Lazy.force(cursor.implied_hole) : None
  ) {
  | Some(_) as info => info
  | None => cursor.inspected
  };

let hidden_errors_message = n =>
  Printf.sprintf("%d hidden error%s", n, n == 1 ? "" : "s");

let hidden_errors_view = (~own_error, folded_error_ids) =>
  switch (folded_error_ids) {
  | [] => []
  | [_, ..._] =>
    let message = hidden_errors_message(List.length(folded_error_ids));
    [
      div(
        ~attrs=[clss(["status", errc, "hidden-errors"])],
        [text(own_error ? "(+" ++ message ++ ")" : message)],
      ),
    ];
  };

/* The panel and the bar share diagnostic priority and the hidden count. */
let inspector_contents =
    (
      ~place,
      ~globals: Globals.t,
      cursor: Cursor.cursor(Editors.Update.t),
      ci,
    ) => {
  let folded_error_ids = cursor.folded_error_ids;
  /* Look up projector error for the indicated piece */
  let projector_error =
    switch (cursor.indicated_piece, cursor.editor) {
    | (Some(Projector({ id, _ })), Some(editor)) =>
      Id.Map.find(editor.syntax.projector_errors, id)
    | (Some(Projector(_)), None)
    | (Some(Tile(_) | Grout(_) | Secondary(_)) | None, _) => None
    };
  let statics_error = Info.is_error(ci);
  let own_error = statics_error || Option.is_some(projector_error);
  /* A statics error takes precedence over the projector's own message. */
  let contents =
    switch (statics_error, projector_error, folded_error_ids) {
    | (true, _, _)
    | (false, None, []) =>
      view_of_info(~place, ~globals, ~entry_value=cursor.entry_value, ci)
    | (false, Some(err), _) => [div_err([text(err.message)])]
    | (false, None, [_, ..._]) => []
    };
  let status =
    own_error || !List.is_empty(folded_error_ids)
      ? errc
      : Info.is_warning(ci) && globals.settings.core.display_warnings
          ? warnc : okc;
  (status, contents @ hidden_errors_view(~own_error, folded_error_ids));
};

let view = (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) => {
  let bar_view = contents =>
    div(
      ~attrs=[Attr.id("bottom-bar")],
      contents @ [InspectorPanel.details_toggle(~globals)],
    );
  let err_view = err =>
    bar_view([
      div(
        ~attrs=[Attr.id("cursor-inspector"), clss(["no-info"])],
        [div_c("icon", [Icons.magnify]), text(err)],
      ),
    ]);
  if (!globals.settings.core.statics) {
    div_empty;
  } else {
    switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
    | None => err_view("Whitespace or Comment")
    | Some(ci) =>
      let (status, contents) =
        inspector_contents(~place=Bar, ~globals, cursor, ci);
      bar_view([
        div(
          ~attrs=[Attr.id("cursor-inspector"), clss([status])],
          [term_view(~globals, ~status, ci), ...contents],
        ),
      ]);
    };
  };
};

/* Matthew Hammer's #2676. Render the same status, including warnings,
   in the panel's available rows. */
let expanded_view =
    (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) =>
  InspectorPanel.view(
    ~globals,
    ~details=
      place =>
        switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
        | None => [text("Whitespace or comment")]
        | Some(ci) =>
          let place =
            switch ((place: TypeOutlineView.place)) {
            | Panel(_, width, rows) =>
              TypeOutlineView.Panel(
                Id.to_string(Info.id_of(ci)),
                width,
                rows,
              )
            | Bar
            | Context(_)
            | Probe(_)
            | Scope(_)
            | Comparison(_) => place
            };
          snd(inspector_contents(~place, ~globals, cursor, ci));
        },
    ~context=
      (~width, ~rows) =>
        ContextInspector.view(~width, ~rows, ~globals, cursor.info),
  );

/* The one-line views also serve the problems sidebar. */
let view_type = view_type(~place=Bar);
let exp_view = exp_view(~place=Bar);
let pat_view = pat_view(~place=Bar);
let typ_view = typ_view(~place=Bar);
let mod_view = mod_view(~place=Bar);
let sig_view = sig_view(~place=Bar);
let tpat_view = tpat_view(~place=Bar);
let label_info_view = label_info_view(~place=Bar);
