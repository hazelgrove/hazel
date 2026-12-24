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

/* One drawing of the inspector's views. The bar prints on one line, and
   cuts off what does not fit; the panel over it (expanded_view) prints the
   same things whole, broken over lines and indented, so a big type -- a
   module's, a livelit's -- can be read. [panel] says which is drawing:
   the bar, the problems sidebar and the panel all share the views below.
   [shown] is what the panel has printed so far, types and their alias
   expansions, each on one line, so that an expansion showing twice
   ("Picture is equal to [Shape]") shows once. [toggle] is
   the bar's toggle until a type takes it: the first type the bar prints
   takes it, so it sits beside the type it shows whole; `view` puts it at
   the bar's end when no type took it. */
type draw = {
  panel: bool,
  shown: ref(list(string)),
  toggle: ref(option(Node.t)),
};

let bar_draw = (~toggle=?, ()): draw => {
  panel: false,
  shown: ref([]),
  toggle: ref(toggle),
};

let panel_draw = (): draw => {
  panel: true,
  shown: ref([]),
  toggle: ref(Stdlib.Option.none),
};

let print_settings = (~draw: draw) =>
  draw.panel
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
  /* a zero column width (before the font is measured) would divide to
     infinity */
  let col_width = Float.max(1., globals.font_metrics.col_width);
  max(30, int_of_float(px /. col_width) - 4);
};

/* In the panel, a term or type is laid out to the panel's width, broken
   over lines and indented, so it scrolls down and never across. A layout
   that fails (the prettifier's Failure or Invalid_argument) leaves it on
   one line rather than losing the view; other exceptions, such as running
   out of stack or memory, are not hidden. Layout keeps each tile's id, so
   [extras], looked up by tile, still find their tiles. */
let view_segment = (~extras=?, ~globals: Globals.t, ~draw: draw, seg) => {
  let seg =
    draw.panel
      ? try(
          Haz3lcore.PrettySegment.prettify(
            ~width=panel_columns(globals),
            seg,
          )
        ) {
        | Failure(_)
        | Invalid_argument(_) => seg
        }
      : seg;
  CodeViewable.view_segment(~extras?, ~globals, seg);
};

let view_any = (~globals, ~draw, any: Any.t) =>
  any
  |> Haz3lcore.ExpToSegment.any_to_segment(~settings=print_settings(~draw))
  |> view_segment(~globals, ~draw)
  |> code_box_container;

/* A type on one line, to tell whether expanding its aliases changed it */
let type_text = (typ: Typ.t): string =>
  typ
  |> Haz3lcore.TypToSegment.typ_to_segment(~settings=code_view_settings)
  |> Haz3lcore.Printer.of_segment;

/* In the full view, a type that names an alias also shows what it stands
   for, where ctx is in scope: each alias replaced by its definition, and
   the aliases in that, and so on (Typ.normalize). Only aliases are
   expanded: a type variable ctx binds otherwise, such as a recursive
   alias's own name in its definition, or one it does not bind, stays as
   it is written. None when the expansion reads as the type does, or as
   something the view has printed already: an expansion, or a type itself
   ("T is equal to (a = Int)": T's expansion would print the record
   twice). The type is recorded as printed, since view_type prints it. */
let alias_expansion = (~draw: draw, ~ctx: Ctx.t, typ: Typ.t): option(Typ.t) =>
  if (draw.panel) {
    /* normalize does not raise: past 1000 nested expansions it gives the
       type back unexpanded */
    let expanded = Typ.normalize(~expand=Ctx.is_alias(ctx), ctx, typ);
    let plain = type_text(typ);
    let shown = type_text(expanded);
    let repeats =
      String.equal(shown, plain)
      || List.mem(draw.shown^, shown, ~equal=String.equal);
    draw.shown := (repeats ? [plain] : [shown, plain]) @ draw.shown^;
    repeats ? None : Some(expanded);
  } else {
    None;
  };

/* [typ] as it reads where ctx is in scope, among the types shown with it,
   [together] (see Typ.show_vars_in). Each type variable the program binds
   is a link to where it is bound. */
let view_type_segment =
    (
      ~globals: Globals.t,
      ~draw: draw,
      ~ctx: Ctx.t,
      ~together: list(Typ.t),
      typ: Typ.t,
    )
    : Node.t => {
  let (segment, vars) =
    Haz3lcore.TypToSegment.typ_to_segment_shown(
      ~settings=print_settings(~draw),
      ~show=Typ.show_vars_in(~ctx, together),
      typ,
    );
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
  view_segment(~extras, ~globals, ~draw, segment);
};

/* A type as it reads at the cursor among the types shown with it,
   [together] (by default just itself; see Typ.show_vars_in), and in the
   full view, what its aliases stand for, which is read with them. */
let view_type =
    (~globals: Globals.t, ~draw: draw, ~ctx: Ctx.t, ~together=?, typ: Typ.t)
    : Node.t => {
  let expansion = alias_expansion(~draw, ~ctx, typ);
  let together =
    Option.value(together, ~default=[typ]) @ Option.to_list(expansion);
  let view = view_type_segment(~globals, ~draw, ~ctx, ~together);
  let box = view(typ) |> code_box_container;
  let box =
    switch (expansion) {
    | None => box
    | Some(expanded) =>
      div(
        ~attrs=[clss(["ci-type-expanded"])],
        [
          box,
          div(
            ~attrs=[clss(["ci-alias-expansion"])],
            [text("="), view(expanded)],
          ),
        ],
      )
    };
  switch (draw.toggle^) {
  | Some(toggle) =>
    draw.toggle := None;
    div(~attrs=[clss(["ci-type-with-expand"])], [box, toggle]);
  | None => box
  };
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
      ~draw,
      ~show_type_colon=true,
      ~introduced_labels: list(LabeledTuple.label),
      ~lifted_ty: option(Typ.t),
      ~inferred_label: option(LabeledTuple.label),
      ~ctx: Ctx.t,
      ~ana: Typ.t,
      cls: Cls.t,
      m: Mark.t,
    ) => {
  let view_type = view_type(~globals, ~draw, ~ctx);
  let view_any = view_any(~globals, ~draw);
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
    | CompareFun(ty) => [text("values cannot be compared:"), view_type(ty)]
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
    | BadOperator(_)
    | BadLivelitModel(_)
    | BadTheorem(_)
    | Redundant
    | ExpectedConstructor
    | ExpectedStringLiteral
    | TypFreeTypeVariable(_)
    | TypDuplicateConstructor(_)
    | TypDuplicateLabels(_, _)
    | TypWantTypeFoundAp
    | TypWantLabel
    | TypWantProduct(_)
    | TypWantConstructorFoundType(_)
    | TypWantConstructorFoundAp
    | TypParseFailure
    | TPatShadowsType(_)
    | TPatNotAVar(_) => [text("Type error")]
    }
  )
  @ (
    switch (inferred_label) {
    | None => []
    | Some(l) => [text(" for label "), label_view(l)]
    }
  );
};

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
      ~draw,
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
  let view_type = view_type(~globals, ~draw, ~ctx);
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
    (
      ~globals,
      ~draw,
      ~ctx: Ctx.t,
      underdetermined: Message.underdetermined_typ,
    ) => {
  let view_type = view_type(~globals, ~draw, ~ctx);
  switch (underdetermined) {
  | ProdExtensionUnderdetermined(tys) => [
      text("Cannot determine type of product extension with argument types:"),
      ...List.intersperse(List.map(~f=view_type, tys), ~sep=text(",")),
    ]
  | ProdProjectionMissingLabel(label, labels) => [
      text("Cannot project label "),
      label_view(label),
      text(". Valid labels are: "),
      ...List.map(~f=code, labels),
    ]
  | ProdProjectionBadArgs({ product, label }) =>
    let product_error =
      switch (product) {
      | Some(ty) => [
          text("type"),
          view_type(ty),
          text("is not a tuple type"),
        ]
      | None => []
      };
    let label_error =
      switch (label) {
      | Some(ty) => [
          text("label"),
          view_type(ty),
          text("is not a valid label: "),
        ]
      | None => []
      };

    [text("Cannot determine projected type because ")]
    @ (
      List.intersperse(
        [product_error, label_error] |> List.filter(~f=x => x != []),
        ~sep=[text(" and ")],
      )
      |> List.concat
    );
  };
};

let typ_ok_view =
    (~globals, ~draw, ~ctx: Ctx.t, cls: Cls.t, ok: Message.ok_typ) => {
  let view_type = view_type(~globals, ~draw, ~ctx);
  /* "[short] is equal to [long]". The long side is drawn first, in a
     binding of its own, so that in the full view it is the one that takes
     the alias expansion ("T is equal to [S] = [Int]"), and the short side
     does not repeat what the long side has printed; in the bar it is the
     one that takes the toggle. A list of the two calls would leave which
     is drawn first to the compiler. */
  let equal_types = (short: Typ.t, long: Typ.t) => {
    let long = view_type(long);
    let short = view_type(short);
    [short, text("is equal to"), long];
  };
  switch (ok) {
  | EmptyLabel => []
  | Type(_) when cls == Typ(EmptyHole) => [text("Fillable by any type")]
  | Type(ty) =>
    [view_type(ty)]
    @ (
      switch (cls) {
      | Typ(Label) => []
      | _ => [text("is a type")]
      }
    )

  | TypeAlias(name, ty_lookup) =>
    equal_types(Var(name) |> Typ.fresh, ty_lookup)
  | WHNormalizedTo({ unnormalized, whnormalized }) =>
    equal_types(unnormalized, whnormalized)
  | Variant(name, sum_ty) => [
      view_typ_name(~globals, name),
      text("is a sum type constuctor of type"),
      view_type(sum_ty),
    ]
  | TypeUnderdetermined(underdetermined) =>
    underdetermined_typ_view(~globals, ~draw, ~ctx, underdetermined)
  };
};

let typ_mark_err_view = (~globals, ~draw, ~ctx: Ctx.t, m: Mark.t) => {
  let view_type = view_type(~globals, ~draw, ~ctx);
  switch (m) {
  | TypFreeTypeVariable(name) => [
      view_type(Var(TyVar.of_written(name)) |> Typ.fresh),
      text("not found"),
    ]
  | BadToken(token) => [code(token), text("not a type or type operator")]
  | TypWantConstructorFoundAp
  | TypWantConstructorFoundType(_) => [text("Expected a constructor")]
  | TypWantTypeFoundAp => [text("Must be part of a sum type")]
  | TypWantLabel => [text("Expect a valid label")]
  | InvalidLabel(name, expected_labels) =>
    switch (expected_labels) {
    | [] => [
        text("Member "),
        label_view(name),
        text(" not found — no members available"),
      ]
    | _ => [
        text("Member "),
        label_view(name),
        text(" not found. Available: "),
        text(String.concat(~sep=", ", expected_labels)),
      ]
    }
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
  | TypWantProduct(ty) => [
      text("Expected a tuple type, found type"),
      view_type(ty),
    ]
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
  | ExpectedStringLiteral
  | IsMulti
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

let exp_mark_err_view =
    (
      ~globals,
      ~draw,
      ~show_type_colon=true,
      cls: Cls.t,
      m: Mark.t,
      info: Info.exp,
    ) => {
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
  let view_type = view_type(~globals, ~draw, ~ctx=info.ctx);
  let view_any = view_any(~globals, ~draw);
  let ctx = info.ctx;
  let ana = info.ana;
  let common_from_core = () =>
    div_err(
      core_mark_err_view(
        ~globals,
        ~draw,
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
  | InexhaustiveMatch(_, inner_marks, example) =>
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
          BadOperator(_) |
          BadLivelitModel(_) |
          BadTheorem(_) |
          IsLivelitName(_) |
          ExpectationMismatch(_) |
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
          ExpectedStringLiteral |
          IsMulti |
          DuplicateLabel(_) |
          DuplicateVar(_),
        )
      | None => None
      };
    switch (additional) {
    | None =>
      div_err([
        text(
          cls_str ++ " is inexhaustive. An example of a missing pattern is ",
        ),
        view_any(example),
      ])
    | Some(tys) =>
      let cls_str = String.uncapitalize(cls_str);
      div_err([
        div_err([
          text(Cls.elements_noun(cls) ++ " have inconsistent types:"),
          ...List.intersperse(
               List.map(~f=ty => view_type(~together=tys, ty), tys),
               ~sep=text(","),
             ),
        ])
        |> code_box_container,
        text(
          "; "
          ++ cls_str
          ++ " is inexhaustive. An example of a missing pattern is ",
        ),
        view_any(example),
      ]);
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
        ++ string_of_int(actual)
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
    div_err([text("Requires tuple for first argument")])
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
    div_err([
      text("Label "),
      label_view(name),
      text(" not found in tuple's labels: "),
      ...List.map(~f=label_view, labels),
    ])
  | BadLivelitModel(_) => div_err([text("Bad internal livelit model")])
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
  | TypWantConstructorFoundType(_)
  | TypWantConstructorFoundAp
  | TypParseFailure
  | TPatShadowsType(_)
  | TPatNotAVar(_) =>
    div_err([text("(internal) typ/tpat mark on expression")])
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
      ~draw,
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
          ~draw,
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
        view_type(~globals, ~draw, ~ctx=info.ctx, ana),
      ])
    | Exp(Common(ok)) =>
      div_ok_or_neutral(
        ok,
        common_ok_view(
          ~globals,
          ~draw,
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
    switch (Mark.highest(marks)) {
    | Some(m) =>
      exp_mark_err_view(~globals, ~draw, ~show_type_colon, cls, m, info)
    | None =>
      div_err([
        text("(internal) expression marks indicate error but no syn mark"),
      ])
    }
  };
};

let pat_marks_err_view =
    (
      ~globals,
      ~draw,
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
            ~draw,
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
          ~draw,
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
      ~draw,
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
    ? pat_marks_err_view(~globals, ~draw, ~show_type_colon, cls, marks, info)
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
          ~draw,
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
      ~draw: draw,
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
        typ_ok_view(~globals, ~draw, ~ctx, cls, o),
      )
    | Some(Pat(_) | Exp(_) | TPatOk(_)) =>
      div_err([text("(internal) expected TypOk")])
    | None => div_err([text("(internal) missing type ok payload")])
    }
  | ms =>
    switch (Mark.highest(ms)) {
    | Some(m) => div_err(typ_mark_err_view(~globals, ~draw, ~ctx, m))
    | None => div_err([text("(internal) missing type mark")])
    }
  };

let tpat_view =
    (
      ~globals: Globals.t,
      ~draw: draw,
      ~ctx: Ctx.t,
      ~binder: TPat.t,
      _: Cls.t,
      ~marks: list(Mark.t),
      ~message: option(Message.t),
      ~warnings: list(Warning.list_item),
    )
    : Node.t => {
  let view_type_in = view_type(~globals, ~draw);
  let view_type = view_type(~globals, ~draw, ~ctx);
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
       alias for, laid out like any type there. The definition is read
       where statics resolves its names (Typ.bind_alias_self), with the
       alias bound as an abstract type: a recursive alias's own name links
       to its binder and is not expanded. */
    | Some(TPatOk(Alias(name, def))) =>
      warn_or_ok_view(
        ~globals,
        warnings,
        draw.panel
          ? {
            let ctx_def =
              switch (TPat.tyvar_of_utpat(binder)) {
              | Some(name) =>
                let (ctx_def, _, _) =
                  Typ.bind_alias_self(ctx, ~name, binder);
                ctx_def;
              /* Unreached: statics gives Alias only for a named binder. */
              | None => ctx
              };
            [
              ContextInspector.alias_view(name),
              text("="),
              view_type_in(~ctx=ctx_def, def),
            ];
          }
          : [ContextInspector.alias_view(name)],
      )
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
      | ExplicitNonlabel
      | TypFreeTypeVariable(_)
      | TypDuplicateConstructor(_)
      | TypDuplicateLabels(_)
      | TypWantTypeFoundAp
      | TypWantLabel
      | TypWantProduct(_)
      | TypWantConstructorFoundType(_)
      | TypWantConstructorFoundAp
      | TypParseFailure
      | TupleLabelError(_)
      | IsDeferral(_)
      | FreeConstructor(_)
      | CtrPatMissingArg(_)
      | CompareFun(_)
      | NoMeet(_)
      | Redundant
      | ExpectedConstructor
      | ExpectedStringLiteral
      | IsMulti
      | DuplicateLabel(_)
      | DuplicateVar(_) => div_err([text("Type pattern error")])
      }
    }
  };
};

/* What the inspector says of the item: its types, and what is wrong. The
   bar puts it after the header (view_of_info); the panel shows it alone. */
let status_of_info = (~globals, ~draw, ci: Info.t): Node.t =>
  switch (ci) {
  | Secondary(_) => div([])
  | InfoMod({ cls, _ }) => div_ok([text(cls |> Cls.show)])
  | InfoSig({ cls, _ }) => div_ok([text(cls |> Cls.show)])
  | InfoMPat({ cls, _ }) => div_ok([text(cls |> Cls.show)])
  | InfoExp({ cls, message, _ } as ie) =>
    exp_view(~globals, ~draw, cls, message, ie)
  | InfoPat({ cls, message, _ } as ip) =>
    pat_view(~globals, ~draw, cls, message, ip)
  | InfoTyp({ cls, marks, message, ctx, warnings, _ }) =>
    typ_view(~globals, ~draw, ~ctx, cls, ~marks, ~message, ~warnings)
  | InfoTPat({ cls, marks, message, ctx, warnings, user_term, _ }) =>
    tpat_view(
      ~globals,
      ~draw,
      ~ctx,
      ~binder=user_term,
      cls,
      ~marks,
      ~message,
      ~warnings,
    )
  | InfoDrv(ci) => DrvCursorInspector.drv_view(~globals, ci)
  };

let view_of_info = (~globals, ~draw, ci): list(Node.t) => [
  term_view(~globals, ci),
  status_of_info(~globals, ~draw, ci),
];

let inspector_view = (~globals: Globals.t, ~draw, ci): Node.t =>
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
    view_of_info(~globals, ~draw, ci),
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
   its types whole (#2674). A button, so it takes focus and the keyboard;
   the command palette's Toggle Full Type View does the same. */
let expand_toggle = (~globals: Globals.t): Node.t => {
  let open_ = globals.settings.inspector_expanded;
  button(
    ~attrs=[
      Attr.type_("button"),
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
  /* the bar prints on one line, however the panel prints */
  let draw = bar_draw(~toggle=expand_toggle(~globals), ());
  /* children are built first, so a type among them has taken the toggle;
     if none did, it goes at the bar's end */
  let bar_view = children => {
    let rest = Option.to_list(draw.toggle^);
    draw.toggle := None;
    div(~attrs=[Attr.id("bottom-bar")], children @ rest);
  };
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
    | _ => bar_view([inspector_view(~globals, ~draw, ci)])
    }
  };
};

/* The panel's height once its top edge has been dragged, in pixels. Until
   then it is as tall as what it shows, up to a limit (the CSS). Kept here,
   not in the settings: a drag sets it many times a second. */
let panel_height: ref(option(int)) = ref(Stdlib.Option.none);

/* The document's listeners while a drag of the panel's top edge lasts.
   Kept here, not in resize_grip: the panel redraws during and after a
   drag, and a new grip must still find the listeners an old one added. */
let grip_listeners: ref(list(Js_of_ocaml.Dom_html.event_listener_id)) =
  ref([]);

/* The panel's top edge: drag it to make the panel any height that leaves
   the editor, which it takes the room from, editor_room to show the caret
   in. The drag sets the panel's style directly, as the sidebar's resize
   handle does, and panel_height keeps it for redraws. */
let editor_room = 120.;

let resize_grip = (): Node.t => {
  open Js_of_ocaml;
  let bottom = ref(0.);
  /* the tallest the panel can be: from its bottom to the editor's top,
     less the editor's room */
  let tallest = ref(0.);
  let stop_listening = () => {
    List.iter(grip_listeners^, ~f=Dom_html.removeEventListener);
    grip_listeners := [];
  };
  let handle_mousemove = (event: Js.t(Dom_html.mouseEvent)) => {
    let y = Js.to_float(event##.clientY);
    let h =
      max(60, min(int_of_float(bottom^ -. y), int_of_float(tallest^)));
    panel_height := Some(h);
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      elem##.style##.height := Js.string(string_of_int(h) ++ "px")
    | None => ()
    };
    Js._true;
  };
  /* the editor is shorter now: keep the caret in it */
  let handle_mouseup = _ => {
    stop_listening();
    Util.JsUtil.scroll_cursor_into_view_if_needed();
    Js._true;
  };
  let handle_mousedown = evt => {
    switch (Util.JsUtil.get_elem_by_id_opt("ci-expanded")) {
    | Some(elem) =>
      bottom := Js.to_float(elem##getBoundingClientRect##.bottom)
    | None => ()
    };
    tallest :=
      (
        switch (Util.JsUtil.get_elem_by_id_opt("main")) {
        | Some(main) =>
          bottom^
          -. Js.to_float(main##getBoundingClientRect##.top)
          -. editor_room
        | None => bottom^
        }
      );
    /* a drag whose mouseup was missed (released outside the window) has
       left its listeners: one drag listens at a time */
    stop_listening();
    grip_listeners :=
      [
        Dom_html.addEventListener(
          Dom_html.document,
          Dom_html.Event.mousemove,
          Dom_html.handler(handle_mousemove),
          Js._false,
        ),
        Dom_html.addEventListener(
          Dom_html.document,
          Dom_html.Event.mouseup,
          Dom_html.handler(handle_mouseup),
          Js._false,
        ),
      ];
    /* no text selection while dragging */
    Js_of_ocaml.Dom.preventDefault(evt);
    Effect.Ignore;
  };
  div(
    ~attrs=[
      clss(["ci-expanded-grip"]),
      Attr.title("Drag to resize"),
      Attr.on_mousedown_js_of_ocaml(handle_mousedown),
    ],
    [],
  );
};

/* The panel over the bar, while it is open: what the bar inspects, its
   types and terms printed whole, on several lines (#2674). It is a row of
   the page, between the editor and the bar, so it never covers the
   caret. It follows the caret, and closes from the bar's toggle or the
   command palette. */
let expanded_view =
    (~globals: Globals.t, cursor: Cursor.cursor(Editors.Update.t)): Node.t =>
  switch (globals.settings.inspector_expanded, globals.settings.core.statics) {
  | (false, _) =>
    /* a dragged height is for this opening only: a smaller window later
       must not inherit a panel taller than it */
    panel_height := Stdlib.Option.none;
    div_empty;
  | (true, false) => div_empty
  | (true, true) =>
    switch (info_for_view(~quiver=globals.settings.quiver, cursor)) {
    | None => div_empty
    | Some(ci) =>
      /* the status -- the types, and what is wrong -- not the header,
         which the bar still shows */
      let status = status_of_info(~globals, ~draw=panel_draw(), ci);
      let height =
        switch (panel_height^) {
        | Some(h) => [
            Attr.create("style", "height: " ++ string_of_int(h) ++ "px"),
          ]
        | None => []
        };
      div(
        ~attrs=[Attr.id("ci-expanded"), clss(["ci-expanded"]), ...height],
        [
          resize_grip(),
          div(~attrs=[clss(["ci-expanded-body"])], [status]),
        ],
      );
    }
  };
