/* Uses Effect.Prevent_default, deprecated in virtual_dom v0.18 (#3124). */
[@alert "-deprecated"];

open Virtual_dom.Vdom;
open Node;
open Util.WebUtil;
open Language;
open Poly;

let errc = "error";
let warnc = "warning";
let okc = "ok";
let div_err = div(~attrs=[clss(["status", errc])]);
let div_ok = div(~attrs=[clss(["status", okc])]);
let div_warn = div(~attrs=[clss(["status", warnc])]);
/* Unmarked, but what is written does not fit what is expected: the error is
   marked further down. */
let div_ok_or_neutral = (ok: Message.ok_common) =>
  switch (ok) {
  | Ana(Inconsistent(_)) => div(~attrs=[clss(["status", "neutral"])])
  | Syn(_)
  | Ana(Consistent(_) | InternallyInconsistent(_)) => div_ok
  };
let code_box_container = x => div_c("code-box-container", [x]);
/* When true, prefixes type displays with ":" (e.g. ": Int").
   Appropriate in the cursor inspector but not in the error sidebar. */
let colon_prefix = show_type_colon => show_type_colon ? [text(":")] : [];

let code = (code: string): Node.t => div_c("code", [text(code)]);

let label_view = (label: string): Node.t =>
  div_c("code", [text(Haz3lcore.Token.quote_label_when_necessary(label))]);

let parts_view = (~view_type, parts: list(Haz3lcore.ErrorPrint.part)) =>
  List.map(
    ~f=
      (part: Haz3lcore.ErrorPrint.part) =>
        switch (part) {
        | Text(s) => text(s)
        | Code(s) => code(s)
        | Label(s) => label_view(s)
        | Type(ty) => view_type(ty)
        },
    parts,
  );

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
      | _ => Info.cls_label(ci)
      }
    };

  div_c("syntax-class", [text(cls_text)]);
};

let ctx_toggle = (~globals: Globals.t): Node.t =>
  div(
    ~attrs=[
      Attr.on_click_js_of_ocaml(_ =>
        globals.inject_global(Set(ContextInspector))
      ),
      clss(
        ["gamma"] @ (globals.settings.context_inspector ? ["visible"] : []),
      ),
    ],
    [Icons.gamma],
    //[text("Γ")],
  );

let term_view = (~globals: Globals.t, ~force_error=false, ci) => {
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
    ~attrs=[
      clss(
        ["ci-header", sort_class]
        @ (
          force_error || Info.is_error(ci)
            ? [errc]
            : Info.is_warning(ci) && globals.settings.core.display_warnings
                ? [warnc] : [okc]
        ),
      ),
    ],
    [
      ctx_toggle(~globals),
      div_c("term-tag", [text(sort_text)]),
      div_c("divider", [text("/")]),
      cls_view(ci),
    ],
  );
};

let code_view_settings: Haz3lcore.ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: true,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: false,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

/* The bar prints on one line, and cuts off what does not fit; the panel
   over it (expanded_view) prints the same things whole, broken over lines
   and indented, so a big type -- a module's, a livelit's -- can be read.
   Which one is being drawn is the globals' inspector_expanded: the bar is
   drawn with it off (see `view`). */
let print_settings = (globals: Globals.t) =>
  globals.settings.inspector_expanded
    ? {
      ...code_view_settings,
      inline: false,
    }
    : code_view_settings;

/* The panel's width in columns of code: the window's, less the panel's
   padding and scrollbar, and a few columns for the words a type follows
   (":", "lifted to"). */
let panel_columns = (globals: Globals.t): int => {
  let px = float_of_int(Js_of_ocaml.Dom_html.window##.innerWidth) -. 64.;
  max(30, int_of_float(px /. globals.font_metrics.col_width) - 4);
};

/* In the panel, a term or type is laid out to the panel's width, broken
   over lines and indented, so it scrolls down and never across. A layout
   that fails leaves it on one line rather than losing the view. */
let view_segment = (~globals: Globals.t, seg) => {
  let seg =
    globals.settings.inspector_expanded
      ? CodeViewable.lay_out(~width=panel_columns(globals), seg) : seg;
  CodeViewable.view_segment(~globals, seg);
};

let view_any = (~globals, any: Any.t) =>
  any
  |> Haz3lcore.ExpToSegment.any_to_segment(
       ~settings=print_settings(globals),
     )
  |> view_segment(~globals)
  |> code_box_container;

/* A type as it reads at the cursor among the types shown with it,
   [together] (by default just itself; see Typ.show_vars_in). Each type
   variable the program binds is a link to where it is bound. */
let view_type =
    (~globals: Globals.t, ~ctx: Ctx.t, ~together=?, typ: Typ.t): Node.t => {
  let tys = Option.value(together, ~default=[typ]);
  let (segment, vars) =
    Haz3lcore.TypToSegment.typ_to_segment_shown(
      ~settings=print_settings(globals),
      ~show=Typ.show_vars_in(~ctx, tys),
      typ,
    );
  /* In the panel, laid out to its width (see view_segment) */
  let segment =
    globals.settings.inspector_expanded
      ? CodeViewable.lay_out(~width=panel_columns(globals), segment)
      : segment;
  /* The click is the link's alone: a type is also shown inside things that
     are themselves clicked, such as a row of the problems sidebar. */
  let link = site => [
    Attr.class_("binding-link"),
    Attr.on_click(_ =>
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(JumpToTileInActiveEditor(site)),
      ])
    ),
  ];
  let after_tag = tag => [span_c("binder-tag", [text(tag)])];
  let extras = (tile: Id.t): option(Code.extras) =>
    switch (Id.Map.find(vars, tile)) {
    | Some({ site: None, tag: None, _ })
    | None => None
    | Some({ site, tag, _ }) =>
      Some({
        attrs: Option.value_map(site, ~default=[], ~f=link),
        after: Option.value_map(tag, ~default=[], ~f=after_tag),
      })
    };
  CodeViewable.view_segment(~extras, ~globals, segment) |> code_box_container;
};

/* A name shown as type syntax that refers to no type variable in scope: a
   sum's constructor, or the binder at the cursor. Unlike view_type, it
   neither links to a binding nor carries a tag. */
let view_typ_name = (~globals, name: string): Node.t =>
  Var(TyVar.of_written(name))
  |> Typ.fresh
  |> CodeViewable.view_typ(~globals, ~settings=code_view_settings)
  |> code_box_container;

let core_mark_err_view =
    (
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
  let view_type = view_type(~globals, ~ctx);
  let view_any = view_any(~globals);
  let ana = Statics.ana_skip_explicit_nonlabel(ana);
  let shape_mismatch = (~written_size, ~ana, ~syn) =>
    LabeledTupleStaticsHelpers.shape_mismatch_message(
      ~written_size?,
      ctx,
      ~ana,
      ~syn,
    )
    |> Option.map(~f=message => [text(message)]);
  let expectation_view =
      (~written_size: option(int), ~ana: Typ.t, ~syn: Typ.t) =>
    switch (shape_mismatch(~written_size, ~ana, ~syn), syn.term, ana.term) {
    | (Some(message), _, _) => message
    | (None, Label(syn_l), Label(an_label)) => [
        code(syn_l),
        text("but expected label"),
        code(an_label),
      ]
    | (None, _, _)
        when
          switch (Typ.coercion(ctx, ~from=syn, ~to_=ana)) {
          | Some(_) => true
          | None
          | exception Sig.OpenSignature => false
          } =>
      colon_prefix(show_type_colon)
      @ [
        view_type(syn) |> code_box_container,
        text("is wider than expected type"),
        view_type(ana) |> code_box_container,
        text("; an ascription seals the extra members"),
      ]
    | (None, _, _) =>
      let together = [syn, ana, ...Option.to_list(lifted_ty)];
      colon_prefix(show_type_colon)
      @ [
        view_type(~together, syn) |> code_box_container,
        text("inconsistent with expected type"),
        view_type(~together, ana) |> code_box_container,
      ]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [
            text(" lifted to"),
            view_type(~together, lifted),
          ]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("after automatically added label "), code(a)]
        | _ => [
            text("after automatically added labels "),
            ...List.intersperse(
                 List.map(~f=code, introduced_labels),
                 ~sep=text(","),
               ),
          ]
        }
      );
    };
  (
    switch (m) {
    | BadToken(token) =>
      switch (Haz3lcore.Token.bad_token_cls(token)) {
      | BadInt => [text("Integer is too large or too small")]
      | Other => [text(sprintf("\"%s\" isn't a valid token", token))]
      }
    | BadLabel(label) => [text("Malformed Label: "), view_any(label)]
    | FreeConstructor(name) => [code(name), text("not found")]
    | CtrPatMissingArg(name) => [
        code(name),
        text("needs an argument in a pattern"),
      ]

    | InvalidLabel(name, expected_labels) =>
      switch (expected_labels) {
      | [] => [
          text("Invalid label: "),
          label_view(name),
          text(". No labels were expected."),
        ]
      | _ => [
          text("Invalid label: "),
          label_view(name),
          text(" is not part of the expected labels: "),
          ...List.map(~f=code, expected_labels),
        ]
      }
    | UnexpectedLabelSort(name) => [
        text("Label "),
        label_view(name),
        text(" is here, but another sort is expected."),
      ]
    | IsMulti => [text("Broken expression")]

    | TupleLabelError({
        malformed_labels,
        duplicate_labels,
        invalid_labels,
        typ,
      }) =>
      switch (
        malformed_labels,
        duplicate_labels,
        shape_mismatch(~written_size=None, ~ana, ~syn=typ),
      ) {
      | ([], [], Some(message)) => message
      | _ =>
        (
          List.is_empty(malformed_labels)
            ? []
            : [
              text("Malformed labels: "),
              ...List.map(~f=view_any, malformed_labels),
            ]
        )
        @ (
          List.is_empty(duplicate_labels)
            ? []
            : [
              text("Duplicate labels: "),
              ...List.map(~f=code, duplicate_labels),
            ]
        )
        @ (
          List.is_empty(invalid_labels)
            ? []
            : [
              text("Invalid labels: "),
              ...List.map(~f=code, invalid_labels),
            ]
        )
      }
    | DuplicateVar(name, _) => [text("Duplicate Variable:"), code(name)]
    | DuplicateLabel(name, _) => [
        text("Duplicate Label:"),
        label_view(name),
      ]
    | CompareFun(c) =>
      parts_view(~view_type, Haz3lcore.ErrorPrint.compare_fun_parts(c))
    | ExpectationMismatch({ ana, syn, written_size }) =>
      expectation_view(~written_size, ~ana, ~syn)
    | NoMeet(PolyEq, tys)
    | NoMeet(_, tys) when Typ.is_syn_switch(ana) => [
        text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
        ...List.intersperse(
             {
               let tys = Typ.of_source(tys);
               List.map(~f=ty => view_type(~together=tys, ty), tys);
             },
             ~sep=text(","),
           ),
      ]
    | NoMeet(wrap, _) =>
      let syn: Typ.t = SynTy.meet_of(wrap, Unknown(Internal) |> Typ.temp);
      switch (Typ.meet(ctx, ana, syn)) {
      | Some(_) => [text("Type error")]
      | None =>
        switch (ana.term, syn.term) {
        | (Label(_), _) => [text("Malformed Label: "), view_any(Typ(syn))]
        /* Only a label has a message of its own. The general one shows the
           two types, whatever their forms. */
        | _ => expectation_view(~written_size=None, ~ana, ~syn)
        }
      };
    | ExplicitNonlabel => [text("Type error")]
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
    | BadLivelitExpansion(_)
    | BadMacroExpansion(_)
    | LivelitNeedsTypeArgument(_)
    | LivelitNeedsArguments(_)
    | InvalidLivelitDef(_)
    | BadTheorem(_)
    | Redundant
    | ExpectedConstructor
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
    | SigLetNotAName => [text("Type error")]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let label_not_found_view = (~view_type, name, labels): list(Node.t) =>
  parts_view(
    ~view_type,
    Haz3lcore.ErrorPrint.label_not_found_parts(name, labels),
  );

let common_warn_view = (~globals, warning: Warning.list_item): list(Node.t) =>
  switch (warning) {
  | Pat(UnusedVar(name)) => [
      text("Warning: Variable"),
      code(name),
      text("is unused."),
    ]
  | TPat(NonContractive(name)) => [
      text("Warning: Type"),
      view_typ_name(~globals, name),
      text("is defined as itself."),
    ]
  | Typ(NonContractive(name)) => [
      text("Warning: Recursive type"),
      code("rec " ++ name),
      text("is defined as itself."),
    ]
  };

/* [warnings] when there are any and warnings are displayed, else [ok]. */
let warn_or_ok_view =
    (
      ~globals: Globals.t,
      ~ok_div=div_ok,
      warnings: list(Warning.list_item),
      ok: list(Node.t),
    )
    : Node.t =>
  switch (warnings) {
  | [_, ..._] when globals.settings.core.display_warnings =>
    div_warn(List.concat_map(warnings, ~f=common_warn_view(~globals)))
  | _ => ok_div(ok)
  };
let common_ok_view =
    (
      ~globals,
      ~ctx: Ctx.t,
      ~show_type_colon=true,
      ~reordered: bool,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~label_sort: bool,
      cls: Cls.t,
      ok: Message.ok_common,
    ) => {
  let view_type = view_type(~globals, ~ctx);
  (
    switch (cls, ok) {
    | (Pat(EmptyHole), _) when label_sort => []
    | (Exp(EmptyHole), _) when label_sort => []
    | (Pat(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(ExplicitNonlabel), _) when label_sort => [
        text("Explicitly unlabeled entry"),
      ]
    | (Exp(MultiHole) | Pat(MultiHole), _) => [
        text("Expecting operator or delimiter"),
      ]
    | (Exp(EmptyHole), Syn(_)) => [text("Fillable by any expression")]
    | (Pat(EmptyHole), Syn(_)) => [text("Fillable by any pattern")]
    | (Exp(EmptyHole), Ana(Consistent({ ana, _ }))) => [
        text("Fillable by any expression of type"),
        view_type(ana),
      ]
    | (Pat(EmptyHole), Ana(Consistent({ ana, _ }))) => [
        text("Fillable by any pattern of type"),
        view_type(ana),
      ]
    | (_, Syn(syn)) =>
      switch (syn.term) {
      | Label(l) => [label_view(l)]
      | _ => colon_prefix(show_type_colon) @ [view_type(syn)]
      }
    | (Pat(Var) | Pat(Wild) | Pat(ApFunc), Ana(Consistent({ ana, _ }))) =>
      /* Pat(ApFunc) is only produced by the `let f(args) = ...` function
         sugar (see FunctionSugar.re), where it denotes the function binder
         as a whole. Render it the same way as a plain variable binder. */
      colon_prefix(show_type_colon) @ [view_type(ana)]
    | (_, Ana(Consistent({ ana, syn, _ })))
        when Equality.semantic.typ(ana, syn) =>
      switch (syn.term) {
      | Label(l) => [label_view(l), text(" is a valid label")]
      | _ =>
        colon_prefix(show_type_colon)
        @ [view_type(syn)]
        @ [text("equals expected type")]
        @ (
          switch (lifted_ty) {
          | None => []
          | Some(lifted) => [text(" lifted to"), view_type(lifted)]
          }
        )
        @ (
          switch (introduced_labels) {
          | [] => []
          | [a] => [text("by automatically adding label "), label_view(a)]
          | _ => [
              text("by automatically adding labels "),
              ...List.intersperse(
                   List.map(~f=label_view, introduced_labels),
                   ~sep=text(","),
                 ),
            ]
          }
        )
        @ (
          switch (reordered) {
          | false => []
          | true => [text(" after reordering by labels ")]
          }
        )
      }
    | (_, Ana(Consistent({ ana, syn, _ }))) =>
      (
        switch (syn.term) {
        | Label(l) => [code(l), text(" is a valid label")]
        | _ =>
          colon_prefix(show_type_colon)
          @ [view_type(syn), text("consistent with expected type")]
        }
      )
      @ [view_type(ana)]
      @ (
        switch (lifted_ty) {
        | None => []
        | Some(lifted) => [text(" lifted to"), view_type(lifted)]
        }
      )
      @ (
        switch (introduced_labels) {
        | [] => []
        | [a] => [text("by automatically adding label "), label_view(a)]
        | _ => [
            text("by automatically adding labels "),
            ...List.intersperse(
                 List.map(~f=label_view, introduced_labels),
                 ~sep=text(","),
               ),
          ]
        }
      )
      @ (
        switch (reordered) {
        | false => []
        | true => [text(" after reordering by labels ")]
        }
      )
    | (_, Ana(Inconsistent({ ana, syn }))) =>
      colon_prefix(show_type_colon)
      @ [
        view_type(~together=[syn, ana], syn),
        text("inconsistent with expected type"),
        view_type(~together=[syn, ana], ana),
      ]
    | (_, Ana(InternallyInconsistent({ ana, nomeet: tys }))) =>
      [
        text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
        ...List.intersperse(
             List.map(~f=ty => view_type(~together=tys, ty), tys),
             ~sep=text(","),
           ),
      ]
      @ [text("but consistent with expected"), view_type(ana)]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

let underdetermined_typ_view =
    (~globals, ~ctx: Ctx.t, underdetermined: Message.underdetermined_typ) => {
  let view_type = view_type(~globals, ~ctx);
  switch (underdetermined) {
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...List.intersperse(List.map(~f=view_type, tys), ~sep=text(",")),
    ]
  | ProdProjectionMissingLabel(label, labels) =>
    label_not_found_view(~view_type, label, labels)
  | ModuleMemberMissing(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | ProdProjectionBadLabel(label) => [
      text("Cannot determine projected type:"),
      view_type(label),
      text("is not a label"),
    ]
  | ProdProjectionUnknownLeft(left) => [
      text("Cannot determine projected type:"),
      view_type(left),
      text("is not a known module or tuple type"),
    ]
  | AbstractMemberOfSignature(name) => [
      label_view(name),
      text(
        "is abstract in this signature and no module is named here; a module M of this signature names it as M."
        ++ name,
      ),
    ]
  };
};

let typ_ok_view = (~globals, ~ctx: Ctx.t, cls: Cls.t, ok: Message.ok_typ) => {
  let view_type = view_type(~globals, ~ctx);
  switch (ok) {
  | EmptyLabel => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label | ModuleMember) => []
      | _ => [text("is a type")]
      }
    )
  | ModulePath({ path, signature }) =>
    switch (signature.term) {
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
    | ExplicitNonlabel
    | Label(_)
    | TupLabel(_)
    | Parens(_)
    | Projector(_)
    | Splice(_)
    | Rec(_)
    | Poly(_)
    | ProofOf(_)
    | ProdProjection(_)
    | ProdExtension(_)
    | Sig(_)
    | TypeMember(_) => [
        view_type(path),
        text("is a module with signature"),
        view_type(signature),
      ]
    }

  | TypeAlias(name, ty_lookup) => [
      view_type(Var(name) |> Typ.fresh),
      text("is equal to"),
      view_type(ty_lookup),
    ]
  | WHNormalizedTo({ unnormalized, whnormalized }) => [
      view_type(unnormalized),
      text("is equal to"),
      view_type(whnormalized),
    ]
  | PathAbstract(ty) => [
      view_type(ty),
      text("is an abstract type: its definition is hidden by the signature"),
    ]
  | Variant(name, sum_ty) => [
      view_typ_name(~globals, name),
      text("is a sum type constuctor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~globals, ~ctx, underdetermined)
  };
};

/* What a type name that is not found may have meant (^ticket(469)): a
   module of that name, as Html is (its type is Html.T), or one of the old
   global aliases, which live in the builtin modules now (HTML is Html.T).
   On the livelits slides, `type X = Html in`, the way to ask the full view
   what Html is, said only "Html not found". */
type free_type_hint =
  | ModuleTypes(list(string))
  | MovedTo(string);

let free_type_hint = (ctx: Ctx.t, name: string): option(free_type_hint) =>
  switch (
    Typ.path_sig(
      ctx,
      Typ.resolve_vars(ctx, Var(TyVar.of_written(name)) |> Typ.temp),
    )
  ) {
  | Some(items) =>
    Some(
      ModuleTypes(
        Sig.type_names(Sig.members(ClosedSig.items(items)))
        |> List.map(~f=t => name ++ "." ++ t),
      ),
    )
  | None =>
    switch (
      List.Assoc.find(
        BuiltinsADT.HtmlModules.homes,
        ~equal=String.equal,
        name,
      )
    ) {
    | Some((m, t)) => Some(MovedTo(m ++ "." ++ t))
    | None => None
    }
  };

let typ_mark_err_view = (~globals, ~ctx: Ctx.t, m: Mark.t) => {
  let view_type = view_type(~globals, ~ctx);
  switch (m) {
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.type_member_mismatch_parts(
        name,
        ~expected,
        ~actual,
      ),
    )
  | TypFreeTypeVariable(name) =>
    switch (free_type_hint(ctx, name)) {
    | Some(ModuleTypes([])) => [
        code(name),
        text("is a module, not a type"),
      ]
    | Some(ModuleTypes(types)) =>
      [code(name), text("is a module, not a type; its types:")]
      @ List.concat(
          List.mapi(types, ~f=(i, t) =>
            i == 0 ? [code(t)] : [text(","), code(t)]
          ),
        )
    | Some(MovedTo(path)) => [
        view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        text("not found: it is"),
        code(path),
        text("now"),
      ]
    | None => [
        view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
        text("not found"),
      ]
    }
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypWantLabel => [text("Expect a valid label")]
  | InvalidLabel(name, expected_labels) =>
    label_not_found_view(~view_type, name, expected_labels)
  | TypDuplicateLabels(labels, _) => [
      text("Duplicate labels within tuple: "),
      ...List.map(~f=label_view, labels),
    ]
  | DuplicateLabel(name, _) => [
      text("Duplicate Label: "),
      label_view(name),
    ]
  | TypDuplicateConstructor(name) => [
      view_typ_name(~globals, name),
      text("already used in this sum"),
    ]
  | TypParseFailure => [text("Parse failure")]
  | TypWantProduct(ty) =>
    switch (ty.term) {
    | Atom(_) => [
        view_type(ty),
        text(
          "is a base type, not a module; a module with the name of a type cannot start a type path",
        ),
      ]
    | _ =>
      parts_view(~view_type, Haz3lcore.ErrorPrint.want_product_parts(ty))
    }
  | TypAbstractMemberOfSignature(name) => [
      label_view(name),
      text(
        "is an abstract member of a signature, not of a module; name it through a module of that signature, as M."
        ++ name,
      ),
    ]
  | ModuleTypeMemberNotFound(member, not_found) =>
    parts_view(
      ~view_type,
      Haz3lcore.ErrorPrint.member_not_found_parts(
        TypExpectation.module_member_to_string(member),
        not_found,
      ),
    )
  | TypWantModule({ name, typ }) =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.want_module_parts(name, typ))
  | TypFreePathRoot(name) =>
    parts_view(~view_type, Haz3lcore.ErrorPrint.free_path_root_parts(name))
  | ExpectationMismatch({ ana, syn, written_size }) =>
    switch (
      LabeledTupleStaticsHelpers.shape_mismatch_message(
        ~written_size?,
        ctx,
        ~ana,
        ~syn,
      )
    ) {
    | Some(message) => [text(message)]
    | None => [
        view_type(~together=[syn, ana], syn),
        text("inconsistent with expected type"),
        view_type(~together=[syn, ana], ana),
      ]
    }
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
  | BadLivelitExpansion(_)
  | BadMacroExpansion(_)
  | InvalidLivelitDef(_)
  | LivelitNeedsTypeArgument(_)
  | LivelitNeedsArguments(_)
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
  | SigLetNotAName
  | ModuleMissingMembers(_)
  | ModuleMemberNotFound(_)
  | ModuleMemberIsType(_)
  | SigDuplicateMember(_)
  | DuplicateVar(_) => [text("Type error")]
  };
};

let rec automatic_inserted_labels_exp =
        (info: option(Info.exp)): list(string) =>
  switch (Option.bind(info, ~f=i => i.label_inference)) {
  | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
  | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
    [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
  | _ => []
  };

let rec automatic_inserted_labels_pat =
        (info: option(Info.pat)): list(string) =>
  switch (Option.bind(info, ~f=i => i.label_inference)) {
  | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
  | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
    [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
  | _ => []
  };

let inexhaustive_view = (~globals, what: string, example): list(Node.t) => [
  text(what ++ " is inexhaustive. An example of a missing pattern is "),
  view_any(~globals, example),
];

let exp_mark_err_view =
    (~globals, ~show_type_colon=true, cls: Cls.t, m: Mark.t, info: Info.exp) => {
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
    | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(Statics.refined_by_ana(info))
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let view_type = view_type(~globals, ~ctx=info.ctx);
  let ctx = info.ctx;
  let ana = info.ana;
  let common_from_core = () =>
    div_err(
      core_mark_err_view(
        ~globals,
        ~show_type_colon,
        ~introduced_labels,
        ~lifted_ty,
        ~inferred_label,
        ~ctx,
        ~ana,
        cls,
        m,
      ),
    );
  switch (m) {
  | Free(name) => div_err([code(name), text("not found")])
  | InexhaustiveMatch(inner_marks, example) =>
    let cls_str = Cls.show(cls);
    let additional =
      switch (Mark.highest(inner_marks)) {
      | Some(NoMeet(PolyEq, tys)) => Some(Typ.of_source(tys))
      | Some(NoMeet(Id | List, tys)) =>
        Typ.is_syn_switch(Statics.ana_skip_explicit_nonlabel(ana))
          ? Some(Typ.of_source(tys)) : None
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
          SigLetNotAName |
          BadOperator(_) |
          BadLivelitModel(_) |
          BadTheorem(_) |
          IsLivelitName(_) |
          ExpectationMismatch(_) |
          ModuleTypeMemberMismatch(_) |
          BadToken(_) |
          BadLabel(_) |
          InvalidLabel(_) |
          UnexpectedLabelSort(_) |
          ExplicitNonlabel |
          TPatShadowsType(_) |
          TPatNotAVar(_) |
          TypFreeTypeVariable(_) |
          TypDuplicateConstructor(_) |
          TypDuplicateLabels(_) |
          TypWantTypeFoundAp |
          TypWantLabel |
          TypWantProduct(_) |
          ModuleTypeMemberNotFound(_) |
          TypWantModule(_) |
          TypFreePathRoot(_) |
          TypAbstractMemberOfSignature(_) |
          TypWantConstructorFoundType(_) |
          TypWantConstructorFoundAp |
          TypParseFailure |
          TupleLabelError(_) |
          IsDeferral(_) |
          FreeConstructor(_) |
          CtrPatMissingArg(_) |
          CompareFun(_) |
          Redundant |
          ExpectedConstructor |
          IsMulti |
          DuplicateLabel(_) |
          DuplicateVar(_) |
          BadLivelitExpansion(_) |
          BadMacroExpansion(_) |
          InvalidLivelitDef(_) |
          LivelitNeedsTypeArgument(_) |
          LivelitNeedsArguments(_),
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
             ),
        ])
        |> code_box_container,
        ...inexhaustive_view(
             ~globals,
             "; " ++ String.uncapitalize(cls_str),
             example,
           ),
      ])
    };
  | IsDeferral(InAp) =>
    div_err([
      text("(internal) deferral in application is not an error mark"),
    ])
  | IsDeferral(_) =>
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
        text("Labels not present in tuple: "),
        ...List.map(~f=label_view, labels),
      ])
    | ToLvsMissingLabelsOnTuple(_) =>
      div_err([
        text(
          "All entries in the argument must have labels, but some were not provided",
        ),
      ])
    | ProjectLabelsMissingLabels(labels) =>
      div_err([
        text("Projected tuple does not have the following labels: "),
        ...List.map(~f=label_view, labels),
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
        Haz3lcore.ErrorPrint.member_not_found_parts("member", not_found),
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
      parts_view(
        ~view_type,
        Haz3lcore.ErrorPrint.type_member_mismatch_parts(
          name,
          ~expected,
          ~actual,
        ),
      ),
    )
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
  | BadLivelitExpansion({ declared, actual }) =>
    div_err([
      text("Livelit expands to type "),
      view_type(actual),
      text(", but declares "),
      code("Expansion"),
      text(" = "),
      view_type(declared),
    ])
  | BadMacroExpansion({ expansion, splices, code: code_ty, problem }) =>
    let n = List.length(splices);
    let of_splices =
      n == 1 ? "its splice" : Printf.sprintf("its %d splices", n);
    let expansion_is = [
      code("Expansion"),
      text(" = "),
      view_type(expansion),
    ];
    div_err(
      switch (problem) {
      | TooFewParameters =>
        [
          text("The expansion's code has type "),
          view_type(code_ty),
          text(", but must be a function of " ++ of_splices ++ ", to "),
        ]
        @ expansion_is
      | SpliceParameter({ index, param }) => [
          text("The expansion's code takes "),
          view_type(param),
          text(
            Printf.sprintf(" for splice %d, whose code has type ", index + 1),
          ),
          view_type(List.nth_exn(splices, index)),
        ]
      | Result(result) =>
        [
          text(
            n == 0
              ? "The expansion's code has type "
              : "Applied to "
                ++ of_splices
                ++ ", the expansion's code has type ",
          ),
          view_type(result),
          text(", but the livelit declares "),
        ]
        @ expansion_is
      | ErrorInCode => [
          text(
            n == 0
              ? "The expansion's code has a type error"
              : "The expansion's code has a type error, given " ++ of_splices,
          ),
        ]
      },
    );
  | LivelitNeedsTypeArgument(name) =>
    div_err([
      code("^" ++ name),
      text(" takes a type argument: give it one with "),
      code("let ^name = ^" ++ name ++ "@<Type> in"),
    ])
  | LivelitNeedsArguments(name) =>
    div_err([
      code("^" ++ name),
      text(" takes parameters: give them with "),
      code("let ^name = ^" ++ name ++ "(args) in"),
      text(", then use "),
      code("^name"),
    ])
  | InvalidLivelitDef(DefNotModule) =>
    div_err([
      text("Livelit definition should be a module declaring "),
      code("type Model, Action, Expansion"),
      text(" and members "),
      code("init, update, view, expand"),
    ])
  | BadTheorem(typ) =>
    div_err([
      text("Theorem pattern is not of the form p : t, got "),
      view_type(typ),
    ])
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
  | SigLetNotAName =>
    div_err([text("(internal) typ/tpat/sig mark on expression")])
  | Redundant
  | ExpectedConstructor
  | CtrPatMissingArg(_) =>
    div_err([text("(internal) pattern-only mark on expression")])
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

let exp_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      message: Message.t,
      info: Info.exp,
    ) => {
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
    | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
      [label] @ automatic_inserted_labels_exp(Some(pre_labeled_info))
    | _ => []
    };
  let reordered =
    switch (info.label_inference) {
    | Some(MultiLabelInference({ reordered, _ })) => reordered
    | _ => false
    };
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(Statics.refined_by_ana(info))
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let marks = info.marks;
  switch (marks != []) {
  | false =>
    switch (message) {
    | Exp(Default) =>
      div_ok(
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          Message.Syn(info.syn_ty),
        ),
      )
    | Exp(AnaDeferralConsistent(ana)) =>
      div_ok([
        text("Expecting type"),
        view_type(~globals, ~ctx=info.ctx, ana),
      ])
    | Exp(ModuleMemberNotFound(not_found)) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.member_not_found_parts("member", not_found),
        ),
      )
    | Exp(TupleLabelNotFound(name, labels)) =>
      div_ok(
        label_not_found_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          name,
          labels,
        ),
      )
    | Exp(ModuleMemberIsType(name)) =>
      div_ok(
        parts_view(
          ~view_type=view_type(~globals, ~ctx=info.ctx),
          Haz3lcore.ErrorPrint.module_member_is_type_parts(name),
        ),
      )
    | Exp(Common(ok)) =>
      div_ok_or_neutral(
        ok,
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered,
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          ok,
        ),
      )
    | Pat(_)
    | TypOk(_)
    | TPatOk(_) =>
      failwith("CursorInspector.exp_view: expected Message.Exp(...)")
    }
  | true =>
    switch (Mark.highest(marks), Mark.beside_members(marks)) {
    | (Some(m), []) =>
      exp_mark_err_view(~globals, ~show_type_colon, cls, m, info)
    | (Some(m), [_, ..._] as beside) =>
      /* Joined by "; ", as ErrorPrint joins them. */
      div_err(
        List.intersperse(
          List.map([m, ...beside], ~f=m =>
            exp_mark_err_view(~globals, ~show_type_colon, cls, m, info)
          ),
          ~sep=text("; "),
        ),
      )
    | (None, _) =>
      div_err([
        text("(internal) expression marks indicate error but no syn mark"),
      ])
    }
  };
};

let pat_marks_err_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      marks: list(Mark.t),
      info: Info.pat,
    ) => {
  let ctx = info.ctx;
  let ana = info.ana;
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
    | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  switch (marks) {
  | [Redundant, ...tl] =>
    let additional = Mark.highest(tl);
    switch (additional) {
    | None => div_err([text("Pattern is redundant")])
    | Some(m) =>
      div_err([
        div_err(
          core_mark_err_view(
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
    };
  | [ExpectedConstructor, ..._] => div_err([text("Expected a constructor")])
  | _ =>
    switch (Mark.highest(marks)) {
    | None => div_err([text("(internal) pattern error but no pat syn mark")])
    | Some(m) =>
      div_err(
        core_mark_err_view(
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

let pat_view =
    (
      ~globals,
      ~show_type_colon=true,
      cls: Cls.t,
      message: Message.t,
      info: Info.pat,
    ) => {
  let lifted_ty =
    switch (info.label_inference) {
    | Some(SingletonLabelInference(_)) => Some(info.ty)
    | _ => None
    };
  let inferred_label = info.inferred_label;
  let introduced_labels =
    switch (info.label_inference) {
    | Some(MultiLabelInference({ introduced_labels, _ })) => introduced_labels
    | Some(SingletonLabelInference({ label, pre_labeled_info })) =>
      [label] @ automatic_inserted_labels_pat(Some(pre_labeled_info))
    | _ => []
    };

  let marks = info.marks;
  marks != []
    ? pat_marks_err_view(~globals, ~show_type_colon, cls, marks, info)
    : {
      let ok =
        switch (message) {
        | Pat(Default) => Message.Syn(info.syn_ty)
        | Pat(Common(ok)) => ok
        | Exp(_)
        | TypOk(_)
        | TPatOk(_) =>
          failwith("CursorInspector.pat_view: expected Message.Pat(...)")
        };
      let ok_view =
        common_ok_view(
          ~globals,
          ~ctx=info.ctx,
          ~show_type_colon,
          ~lifted_ty,
          ~reordered=
            switch (info.label_inference) {
            | Some(MultiLabelInference({ reordered, _ })) => reordered
            | _ => false
            },
          ~introduced_labels,
          ~inferred_label,
          ~label_sort=info.label_sort,
          cls,
          ok,
        );
      warn_or_ok_view(
        ~globals,
        ~ok_div=div_ok_or_neutral(ok),
        info.warnings,
        ok_view,
      );
    };
};

let typ_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
      ~warnings: list(Warning.list_item),
    )
    : Node.t =>
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TypOk(o)) =>
      warn_or_ok_view(
        ~globals,
        warnings,
        typ_ok_view(~globals, ~ctx, cls, o),
      )
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~globals, ~ctx, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };

let mod_view =
    (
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
      SigLetNotAName |
      BadOperator(_) |
      BadLivelitModel(_) |
      BadLivelitExpansion(_) |
      BadMacroExpansion(_) |
      InvalidLivelitDef(_) |
      LivelitNeedsTypeArgument(_) |
      LivelitNeedsArguments(_) |
      BadTheorem(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      BadToken(_) |
      BadLabel(_) |
      InvalidLabel(_) |
      UnexpectedLabelSort(_) |
      ExplicitNonlabel |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TypFreeTypeVariable(_) |
      TypDuplicateConstructor(_) |
      TypDuplicateLabels(_) |
      TypWantTypeFoundAp |
      TypWantLabel |
      TypWantProduct(_) |
      ModuleTypeMemberNotFound(_) |
      TypWantModule(_) |
      TypFreePathRoot(_) |
      TypAbstractMemberOfSignature(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      TupleLabelError(_) |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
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
    /* The member the item declares, `x : Int` or `T = Bool`; an item
       binding a pattern that is not a name shows its class instead (the
       term view already names the class). */
    let subject =
      switch (user_term.term) {
      | ModType({ term: Var(name), _ }, _) => code(TyVar.written(name))
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | ModLet(_)
      | ModType(_)
      | ModExp(_)
      | ModuleMod(_)
      | ModVal(_) =>
        switch (Option.bind(Mod.binder(user_term), ~f=Pat.is_var)) {
        | Some(name) => code(name)
        | None => text(Cls.show(cls))
        }
      };
    switch (ty) {
    | None => div_ok([subject])
    | Some(ty) =>
      /* A type item gives its definition, the others their type. */
      let sep =
        switch (user_term.term) {
        | ModType(_) => "="
        | Invalid(_)
        | EmptyHole
        | MultiHole(_)
        | ModLet(_)
        | ModExp(_)
        | ModuleMod(_)
        | ModVal(_) => ":"
        };
      div_ok([subject, text(sep), view_type(~globals, ~ctx, ty)]);
    };
  };

let tpat_view =
    (
      ~globals: Globals.t,
      ~ctx: Ctx.t,
      _: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
      ~warnings: list(Warning.list_item),
    )
    : Node.t => {
  let view_type = view_type(~globals, ~ctx);
  switch (marks) {
  | [] =>
    switch (message) {
    | Some(TPatOk(Message.Empty)) =>
      div_ok([text("Fillable with a new alias")])
    | Some(TPatOk(Var(name))) =>
      warn_or_ok_view(
        ~globals,
        warnings,
        [ContextInspector.alias_view(name)],
      )
    /* The bar names the alias; the full view also prints what it is an
       alias for, laid out like any type there. */
    | Some(TPatOk(Alias(name, def))) =>
      /* ...and when the definition only names a type (`type X = Html.T`),
         what that type is (^ticket(469)) */
      let named =
        switch (def.term) {
        | Var(_)
        | ProdProjection(_) =>
          let whole =
            Typ.weak_head_normalize(ctx, Typ.resolve_vars(ctx, def));
          Typ.fast_equal(whole, def)
            ? [] : [text("which is"), view_type(whole)];
        | _ => []
        };
      warn_or_ok_view(
        ~globals,
        warnings,
        globals.settings.inspector_expanded
          ? [ContextInspector.alias_view(name), text("="), view_type(def)]
            @ named
          : [ContextInspector.alias_view(name)],
      );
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
        div_err([text("Must begin with a capital letter")])
      | TPatNotAVar(Other) => div_err([text("Expected an alias")])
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
      | _ => div_err([text("Type pattern error")])
      }
    }
  };
};

/* A signature item: the member it declares, as a module item shows its
   own, or the error the signature attributes to it. */
let sig_view =
    (
      ~globals,
      ~ctx: Ctx.t,
      cls: Cls.t,
      ~marks: list(Mark.t),
      ~member: option(Sig.member),
    )
    : Node.t =>
  switch (Mark.highest(marks)) {
  | None =>
    switch (member) {
    | Some(Val(name, ty)) =>
      div_ok([code(name), text(":"), view_type(~globals, ~ctx, ty)])
    | Some(TypeManifest(name, ty)) =>
      div_ok([code(name), text("="), view_type(~globals, ~ctx, ty)])
    | Some(TypeAbstract(name)) =>
      div_ok([code(name), text("is abstract")])
    | None => div_ok([text(cls |> Cls.show)])
    }
  | Some(SigDuplicateMember(member)) =>
    let (kind, name) =
      switch (member) {
      | Val(name, _) => ("Member ", name)
      | TypeManifest(name, _)
      | TypeAbstract(name) => ("Type member ", name)
      };
    div_err([
      text(kind),
      code(name),
      text(" is declared more than once in this signature"),
    ]);
  | Some(SigLetNotAName) =>
    div_err([
      text("Not a member name: a signature declares members one at a time"),
    ])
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
      BadLivelitExpansion(_) |
      BadMacroExpansion(_) |
      InvalidLivelitDef(_) |
      LivelitNeedsTypeArgument(_) |
      LivelitNeedsArguments(_) |
      BadTheorem(_) |
      IsLivelitName(_) |
      ExpectationMismatch(_) |
      ModuleTypeMemberMismatch(_) |
      BadToken(_) |
      BadLabel(_) |
      InvalidLabel(_) |
      UnexpectedLabelSort(_) |
      ExplicitNonlabel |
      TPatShadowsType(_) |
      TPatNotAVar(_) |
      TypFreeTypeVariable(_) |
      TypDuplicateConstructor(_) |
      TypDuplicateLabels(_) |
      TypWantTypeFoundAp |
      TypWantLabel |
      TypWantProduct(_) |
      ModuleTypeMemberNotFound(_) |
      TypWantModule(_) |
      TypFreePathRoot(_) |
      TypAbstractMemberOfSignature(_) |
      TypWantConstructorFoundType(_) |
      TypWantConstructorFoundAp |
      TypParseFailure |
      TupleLabelError(_) |
      IsDeferral(_) |
      FreeConstructor(_) |
      CtrPatMissingArg(_) |
      CompareFun(_) |
      NoMeet(_) |
      Redundant |
      ExpectedConstructor |
      IsMulti |
      DuplicateLabel(_) |
      DuplicateVar(_),
    ) =>
    div_err([text("Signature error")])
  };

let view_of_info = (~globals, ci): list(Node.t) => {
  let wrapper = status_view => [term_view(~globals, ci), status_view];
  switch (ci) {
  | Secondary(_) => wrapper(div([]))
  | InfoMod({ cls, user_term, marks, ty, ctx, _ }) =>
    wrapper(mod_view(~globals, ~ctx, cls, ~user_term, ~marks, ~ty))
  | InfoSig({ cls, marks, member, ctx, _ }) =>
    wrapper(sig_view(~globals, ~ctx, cls, ~marks, ~member))
  | InfoMPat({ cls, _ }) => wrapper(div_ok([text(cls |> Cls.show)]))
  | InfoExp({ cls, message, _ } as ie) =>
    wrapper(exp_view(~globals, cls, message, ie))
  | InfoPat({ cls, message, _ } as ip) =>
    wrapper(pat_view(~globals, cls, message, ip))
  | InfoTyp({ cls, marks, message, ctx, warnings, _ }) =>
    wrapper(typ_view(~globals, ~ctx, cls, ~marks, ~message, ~warnings))
  | InfoTPat({ cls, marks, message, ctx, warnings, _ }) =>
    wrapper(tpat_view(~globals, ~ctx, cls, ~marks, ~message, ~warnings))
  | InfoDrv(ci) => wrapper(DrvCursorInspector.drv_view(~globals, ci))
  };
};

let inspector_view = (~globals: Globals.t, ci): Node.t =>
  div(
    ~attrs=[
      Attr.id("cursor-inspector"),
      clss([
        Info.is_error(ci)
          ? errc
          : Info.is_warning(ci) && globals.settings.core.display_warnings
              ? warnc : okc,
      ]),
    ],
    view_of_info(~globals, ci),
  );

let projector_error_inspector =
    (
      ~globals: Globals.t,
      ci: Language.Info.t,
      err: Haz3lcore.ProjectorBase.error,
    ) =>
  div(
    ~attrs=[Attr.id("cursor-inspector"), clss([errc])],
    [
      term_view(~globals, ~force_error=true, ci),
      div_err([text(err.message)]),
    ],
  );

let info_for_view = (~quiver: bool, cursor: Cursor.cursor('action)) =>
  switch (
    quiver && !cursor.editor_read_only
      ? Lazy.force(cursor.implied_hole) : None
  ) {
  | Some(_) as info => info
  | None => cursor.inspected
  };

/* The bar's toggle for the panel above it: shows the inspected item with
   its types whole (#2674). */
let expand_toggle = (~globals: Globals.t): Node.t => {
  let open_ = globals.settings.inspector_expanded;
  div(
    ~attrs=[
      clss(["ci-expand"] @ (open_ ? ["open"] : [])),
      Attr.title(
        open_
          ? "Close the full view" : "Show the types in full, on several lines",
      ),
      Attr.on_click(_ => globals.inject_global(Set(InspectorExpanded))),
    ],
    [text(open_ ? "\u{2921}" : "\u{2922}")],
  );
};

let view = (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)) => {
  let toggle = expand_toggle(~globals);
  /* the bar prints on one line, however the panel prints */
  let globals = {
    ...globals,
    settings: {
      ...globals.settings,
      inspector_expanded: false,
    },
  };
  let bar_view = children =>
    div(~attrs=[Attr.id("bottom-bar")], children @ [toggle]);
  let err_view = err =>
    bar_view([
      div(
        ~attrs=[Attr.id("cursor-inspector"), clss(["no-info"])],
        [div_c("icon", [Icons.magnify]), text(err)],
      ),
    ]);
  /* Look up projector error for the indicated piece */
  let projector_err =
    switch (cursor.indicated_piece, cursor.editor) {
    | (Some(Projector({ id, kind, _ })), Some(editor)) =>
      Id.Map.find(editor.syntax.projector_errors, id)
      |> Option.map(~f=err => (kind, err))
    | _ => None
    };
  switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
  | _ when !globals.settings.core.statics => div_empty
  | None => err_view("Whitespace or Comment")
  | Some(ci) =>
    /* Show projector error instead of normal status,
     * unless there's a statics error (which takes priority) */
    switch (projector_err) {
    | Some((_, err)) when !Info.is_error(ci) =>
      bar_view([projector_error_inspector(~globals, ci, err)])
    | _ => bar_view([inspector_view(~globals, ci)])
    }
  };
};

/* The panel's height once its top edge has been dragged, in pixels. Until
   then it is as tall as what it shows, up to a limit (the CSS). Kept here,
   not in the settings: a drag sets it many times a second. */
let panel_height: ref(option(int)) = ref(Stdlib.Option.None);

/* The panel's top edge: drag it to make the panel any height, up to the
   top of the window. The drag sets the panel's style directly, as the
   sidebar's resize handle does, and panel_height keeps it for redraws. */
let resize_grip = (): Node.t => {
  open Js_of_ocaml;
  let bottom = ref(0.);
  let rec handle_mousemove = event => {
    let y: float = Js.Unsafe.coerce(event)##.clientY;
    let h =
      max(60, min(int_of_float(bottom^ -. y), int_of_float(bottom^)));
    panel_height := Some(h);
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      Js.Unsafe.coerce(elem)##.style##.height :=
        Js.string(string_of_int(h) ++ "px")
    | None => ()
    };
  }
  and handle_mouseup = _ => {
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##removeEventListener("mousemove", handle_mousemove);
    let _ = doc##removeEventListener("mouseup", handle_mouseup);
    ();
  };
  let handle_mousedown = _ => {
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      bottom := Js.to_float(elem##getBoundingClientRect##.bottom)
    | None => ()
    };
    let doc = Js.Unsafe.coerce(Dom_html.document);
    let _ = doc##addEventListener("mousemove", handle_mousemove);
    let _ = doc##addEventListener("mouseup", handle_mouseup);
    /* no text selection while dragging */
    Effect.Prevent_default;
  };
  div(
    ~attrs=[
      clss(["ci-expanded-grip"]),
      Attr.title("Drag to resize"),
      Attr.on_mousedown(handle_mousedown),
    ],
    [],
  );
};

/* The panel over the bar, while it is open: what the bar inspects, its
   types and terms printed whole, on several lines (#2674). It follows the
   caret, and closes from the bar's toggle. */
let expanded_view =
    (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)): Node.t =>
  switch (globals.settings.inspector_expanded, globals.settings.core.statics) {
  | (false, _)
  | (_, false) => div_empty
  | (true, true) =>
    switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
    | None => div_empty
    | Some(ci) =>
      /* the status -- the types, and what is wrong -- not the header,
         which the bar still shows */
      let status =
        switch (view_of_info(~globals, ci)) {
        | [_term, status] => [status]
        | parts => parts
        };
      let height =
        switch (panel_height^) {
        | Some(h) => [
            Attr.create("style", "height: " ++ string_of_int(h) ++ "px"),
          ]
        | None => []
        };
      div(
        ~attrs=[Attr.id("ci-expanded"), clss(["ci-expanded"]), ...height],
        [resize_grip(), div(~attrs=[clss(["ci-expanded-body"])], status)],
      );
    }
  };
