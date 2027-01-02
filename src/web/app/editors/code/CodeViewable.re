open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

let view =
    (
      ~classes=?,
      ~extras=?,
      ~globals: Globals.t,
      ~measured,
      ~term_data,
      ~buffer_ids,
      ~shape_map,
      ~refractor_rows,
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      segment,
    )
    : Node.t => {
  let code =
    Code.view(
      ~classes?,
      ~extras?,
      ~measured,
      ~settings=globals.settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics=globals.live.font_metrics,
      ~term_data,
      ~refine_sort,
      ~buffer_ids,
      segment,
    );
  div_c("code", [span_c("code-text", code)]);
};

let view_segment =
    (~classes=?, ~extras=?, ~globals: Globals.t, segment: Segment.t) => {
  let shape_map = ProjectorCore.Shape.Map.empty; // assume no projectors
  let refractor_rows = Id.Map.empty; //assume no refractors
  let term_data = TermData.empty; //assume no indication/selection decoratinos
  view(
    ~classes?,
    ~extras?,
    ~globals,
    ~measured=Measured.of_segment(segment, shape_map, refractor_rows),
    ~term_data,
    ~buffer_ids=[],
    ~shape_map,
    ~refractor_rows,
    segment,
  );
};

/* What shows of a type. */
type what_shows =
  | Whole(Language.Typ.t)
  /* Without its outermost `poly`, which bound these. */
  | Poly_left_out(list(Language.TyVar.t), Language.Typ.t)
  /* The whole type, with its outermost `poly`, which binds these, dimmed. */
  | Poly_dimmed(list(Language.TyVar.t), Language.Typ.t);

/* How an implicit `poly` (ImplicitQuantification) shows, for every view of
   a type (this overrides [settings.show_implicit_quantifiers]):
   - without [polys], an outermost one is left out
     (ImplicitQuantification.leave_out_poly), so that a definition's type reads
     as written;
   - with [polys], an outermost one is shown dimmed, before the type as written;
   - nested ones are always shown, as ordinary `poly`s: hiding one would
     show a different type.
   Without a ctx there is no saying what the rest means: the whole type shows.
   The `poly` of a constructor's own type ([of_constructor]) is over the
   parameters of its type. Nobody wrote that either, and it is hidden alike. */
let what_shows =
    (
      ~polys: bool,
      ~of_constructor: bool,
      ctx: option(Language.Ctx.t),
      typ: Language.Typ.t,
    )
    : what_shows => {
  let typ =
    switch (ctx) {
    | Some(ctx) => Language.Naming.called_applied(ctx, typ)
    | None => Language.Typ.as_displayed(typ)
    };
  if (polys) {
    switch (Language.ImplicitQuantification.split_implicit_poly(typ)) {
    | Some((tp, _)) => Poly_dimmed(Language.TPat.tyvars_of(tp), typ)
    | None => Whole(typ)
    };
  } else {
    switch (
      Option.bind(ctx, ~f=ctx =>
        Language.ImplicitQuantification.leave_out_poly(
          ~of_constructor,
          ctx,
          typ,
        )
      )
    ) {
    | Some((left_out, body)) => Poly_left_out(left_out, body)
    | None => Whole(typ)
    };
  };
};

/* All that shows of the type, as one type. */
let shown_typ =
  fun
  | Whole(typ)
  | Poly_left_out(_, typ)
  | Poly_dimmed(_, typ) => typ;

type own_typ = Haz3lcore.TypeReadings.own;

/* Whether the "Implicit quantifiers" setting is on. */
let shows_polys = (globals: Globals.t): bool =>
  globals.settings.core.show_implicit_quantifiers;

let names_beside = (~globals, ctx, typs: list(own_typ)): Language.Typ.names =>
  Language.Typ.names_beside(
    ctx,
    List.map(typs, ~f=({ typ, of_constructor }) =>
      shown_typ(
        what_shows(
          ~polys=shows_polys(globals),
          ~of_constructor,
          Some(ctx),
          typ,
        ),
      )
    ),
  );

/* The tile that names a definition, including the arguments of an
   application and the final member of a path. Only inspect the printed
   row, where show_vars_in has already given each use a distinct id. */
let names_in_row = (ctx, typ) => {
  open Language;
  let names = ref(Id.Map.empty);
  let remember = (ctx, id, t) =>
    if (!Id.Map.mem(names^, id) && Option.is_some(Naming.definition(ctx, t))) {
      names := Id.Map.set(names^, ~key=id, ~data=(ctx, t));
    };
  let rec visit = (ctx, t: Typ.t) => {
    let (head, _) = Typ.head_and_args(t);
    switch (head.term) {
    | Var(_) => remember(ctx, Typ.rep_id(head), t)
    | Path(Select(_, _, label))
    | ProdProjection(_, label) => remember(ctx, Label.rep_id(label), t)
    | Path(
        Call(_, _) | Literal(_) | Instantiate(_, _) | Narrow(_, _) |
        Hidden(_) |
        This,
      )
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | List(_)
    | Arrow(_, _)
    | TypAbs(_, _)
    | TypParamAp(_, _)
    | TypTuple(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_, _)
    | Rec(_, _)
    | Poly(_, _)
    | ProdExtension(_, _)
    | Sig(_)
    | TypeMember(_) => ()
    };
    switch (t.term) {
    | Sig(s) =>
      Naming.in_signature(ctx, Sig.items(s), ~f=(ctx, item) =>
        Option.iter(Sig.typ_of_item(item), ~f=visit(ctx))
      )
      |> ignore
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | List(_)
    | Arrow(_, _)
    | TypAbs(_, _)
    | TypParamAp(_, _)
    | TypTuple(_)
    | Deferral
    | Sum(_)
    | Prod(_)
    | Label(_)
    | Parens(_)
    | Projector(_, _)
    | Rec(_, _)
    | Poly(_, _)
    | ProdProjection(_, _)
    | ProdExtension(_, _)
    | TypeMember(_)
    | Path(_) => List.iter(TypWalk.parts(t), ~f=visit(ctx))
    };
  };
  visit(ctx, typ);
  names^;
};

/* A type as it is shown where [~ctx] is in scope, among [~together], as they are
   shown. [~left_out]: the variables of a `poly` that is left out of the type.
   [~part]: what to show of the type, whose names are read in the whole. */
let view_typ_shown =
    (
      ~marked,
      ~activate: option(TypeOutlineView.activate)=?,
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: Language.Ctx.t,
      ~against,
      ~together: list(Language.Typ.t),
      ~beside: option(Language.Typ.names),
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t),
      ~left_out: list(Language.TyVar.t),
      ~part: Language.Typ.t => Language.Typ.t,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let show = Language.Typ.show_vars_in(~ctx, ~beside?, together);
  let names = ref(Id.Map.empty);
  let (segment, vars, dynamic_ids) =
    TypToSegment.shown_with_diff_ids(
      ~against,
      ~settings,
      ~show=
        typ => {
          let (typ, vars) = show(typ);
          let body = part(typ);
          if (Option.is_some(activate)) {
            names := names_in_row(ctx, body);
          };
          (body, vars);
        },
      typ,
    );
  let after_tag = tag => [
    span_c("binder-tag", [Virtual_dom.Vdom.Node.text(tag)]),
  ];
  let binding = (tile: Id.t): option(Code.extras) =>
    switch (Id.Map.find(vars, tile)) {
    | Some({ site: None, tag: None, _ })
    | None => None
    | Some({ var, written, site, tag }) =>
      let explain =
        switch (tag) {
        | Some(tag) when List.mem(left_out, var, ~equal=Language.TyVar.equal) => [
            Virtual_dom.Vdom.Attr.title(
              "any type; nothing binds " ++ written ++ tag ++ " here",
            ),
          ]
        | Some(_)
        | None => []
        };
      Some({
        attrs: Option.value_map(site, ~default=[], ~f=link) @ explain,
        after: Option.value_map(tag, ~default=[], ~f=after_tag),
        beside: [],
      });
    };
  let extras = tile =>
    switch (
      Option.both(activate, Id.Map.find(names^, tile)),
      binding(tile),
    ) {
    | (Some((activate, (ctx, ty))), Some({ attrs, after, _ })) =>
      let jump =
        List.is_empty(attrs)
          ? []
          : [
            Virtual_dom.Vdom.Node.span(
              ~attrs=[
                Virtual_dom.Vdom.Attr.class_("definition-jump"),
                Virtual_dom.Vdom.Attr.create("aria-label", "Jump to binding"),
                ...attrs,
              ],
              [],
            ),
          ];
      Some({
        Code.attrs: activate(ctx, ty),
        after,
        beside: jump,
      });
    | (Some((activate, (ctx, ty))), None) =>
      Some({
        Code.attrs: activate(ctx, ty),
        after: [],
        beside: [],
      })
    | (_, existing) => existing
    };
  let classes = id =>
    (Id.Set.mem(dynamic_ids, id) ? ["dynamic"] : [])
    @ (Id.Set.mem(marked, id) ? ["mismatch-part"] : []);
  view_segment(~classes, ~extras, ~globals, segment);
};

let view_typ =
    (
      ~outline=?,
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Language.Ctx.t)=?,
      ~against=?,
      ~together: option(list(Language.Typ.t))=?,
      ~beside: option(Language.Typ.names)=?,
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t)=_ => [],
      ~of_constructor=false,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let settings = {
    ...settings,
    show_implicit_quantifiers: true,
  };
  let polys =
    shows_polys(globals)
    || Option.exists(Option.both(ctx, together), ~f=((ctx, together)) =>
         ErrorPrint.Print.reads_alike(ctx, together)
       );
  let shown = what_shows(~polys, ~of_constructor, ctx, typ);
  let plain = (~left_out=[], ~part=Fn.id, plain_typ) =>
    switch (ctx) {
    | Some(ctx) =>
      let shown_here = ty =>
        what_shows(~polys, ~of_constructor=false, Some(ctx), ty);
      let together =
        switch (together) {
        | None => [shown_typ(shown)]
        | Some(typs) => List.map(typs, ~f=ty => shown_typ(shown_here(ty)))
        };
      let against =
        Option.map(against, ~f=ty =>
          (
            ctx,
            switch (shown_here(ty)) {
            | Poly_dimmed(_, ty) =>
              Language.ImplicitQuantification.strip_typ(ty)
            | Whole(ty)
            | Poly_left_out(_, ty) => ty
            },
          )
        );
      let marked =
        switch (outline) {
        | Some(TypeOutlineView.Comparison(_, _, _, side, _)) => side.marks
        | None
        | Some(Bar | Context(_) | Probe(_) | Scope(_) | Panel(_)) => Id.Set.empty
        };
      let inline = (~ctx=ctx, ~activate=?, ~part, ~together, ~against, ty) =>
        view_typ_shown(
          ~marked,
          ~activate?,
          ~globals,
          ~settings,
          ~ctx,
          ~against,
          ~together,
          ~beside,
          ~link,
          ~left_out,
          ~part,
          ty,
        );
      switch (outline) {
      | None => inline(~part, ~against, ~together, plain_typ)
      | Some(place) =>
        let body = part(plain_typ);
        /* The compact bar follows a binding, as before. Definitions
           open where there is room for rows. */
        let view_inline = (~activate, (ctx, ty)) => {
          let activate =
            switch ((place: TypeOutlineView.place)) {
            | Bar => None
            | Context(_)
            | Probe(_)
            | Scope(_)
            | Panel(_)
            | Comparison(_) => Some(activate)
            };
          phys_equal(ty, body)
            ? inline(~activate?, ~part, ~against, ~together, plain_typ)
            : inline(
                ~ctx,
                ~activate?,
                ~part=Fn.id,
                ~against=None,
                ~together=[ty],
                ty,
              );
        };
        TypeOutlineView.mk(
          ~globals,
          ~settings,
          ~ctx,
          ~place,
          ~original=typ,
          ~view_inline,
          ~view_seg=
            seg => {
              let classes = id =>
                Id.Set.mem(marked, id) ? ["mismatch-part"] : [];
              view_segment(~classes, ~globals, seg);
            },
          body,
        );
      };
    | None =>
      part(plain_typ)
      |> TypToSegment.typ_to_segment_for_view(
           ~ctx=ExpToSegment.in_scope_everywhere,
           ~settings,
         )
      |> view_segment(~globals)
    };
  switch (shown) {
  | Whole(typ) => plain(typ)
  /* Its names are read as the reader does, who sees no binder of them: one
     that means another binding there is tagged (Typ.show_vars_in). */
  | Poly_left_out(left_out, body) => plain(~left_out, body)
  | Poly_dimmed(names, typ) =>
    let binders =
      List.map(names, ~f=Language.TyVar.written) |> String.concat(~sep=", ");
    div_c(
      "implicit-poly",
      [
        Virtual_dom.Vdom.Node.span(
          ~attrs=[
            Virtual_dom.Vdom.Attr.class_("implicit-quantifier"),
            Virtual_dom.Vdom.Attr.title(
              "Implicitly quantified: "
              ++ binders
              ++ " appears in an annotation and nothing binds it",
            ),
          ],
          [Virtual_dom.Vdom.Node.text("poly " ++ binders ++ " ->")],
        ),
        /* Its names are read under the `poly`, which the other types shown with
           it are not. */
        plain(~part=Language.ImplicitQuantification.strip_typ, typ),
      ],
    );
  };
};

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any
  |> ExpToSegment.any_to_segment(
       ~ctx=ExpToSegment.in_scope_everywhere,
       ~settings,
     )
  |> view_segment(~globals);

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
  show_implicit_quantifiers: true,
  cut_types: true,
  project_tables: false,
};

let view_linked_typ =
    (
      ~outline=?,
      ~globals: Globals.t,
      ~settings=code_view_settings,
      ~against=?,
      ~ctx,
      ~together=?,
      ~of_constructor=false,
      typ,
    ) => {
  open Virtual_dom.Vdom;
  /* A click follows the link without also focusing or toggling a projector
     or activating a Problems row. The editor needs right pointerdown to
     open its context menu, as on the rest of the projector. */
  let link = site => [
    Attr.class_("binding-link"),
    Attr.tabindex(0),
    Attr.create("role", "link"),
    Attr.on_keydown_js_of_ocaml(evt =>
      switch (Util.Key.mk(KeyDown, evt)) {
      | { key: D("Enter"), meta: Up, ctrl: Up, alt: Up, shift: Up, _ } =>
        Js_of_ocaml.Dom.preventDefault(evt);
        Effect.Many([
          Effect.Stop_propagation,
          globals.inject_global(JumpToTileInActiveEditor(site)),
        ]);
      | _ => Effect.Ignore
      }
    ),
    Attr.on_pointerdown_js_of_ocaml(evt =>
      switch (Pointer.Event.button(evt)) {
      | Right => Effect.Ignore
      | Left
      | MiddleWheel
      | Back
      | Forward
      | Unknown(_) => Effect.Stop_propagation
      }
    ),
    Attr.on_double_click_js_of_ocaml(_ => Effect.Stop_propagation),
    Attr.on_click(_ =>
      Effect.Many([
        Effect.Stop_propagation,
        globals.inject_global(JumpToTileInActiveEditor(site)),
      ])
    ),
  ];
  view_typ(
    ~outline?,
    ~globals,
    ~settings,
    ~against?,
    ~ctx,
    ~together?,
    ~link,
    ~of_constructor,
    typ,
  );
};
