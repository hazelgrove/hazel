open Util.WebUtil;
open Haz3lcore;

/* Read-only code viewer, no interaction and no statics. All four
   functions do the same thing but take differently-typed inputs. */

let view =
    (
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

let view_segment = (~extras=?, ~globals: Globals.t, segment: Segment.t) => {
  let shape_map = ProjectorCore.Shape.Map.empty; // assume no projectors
  let refractor_rows = Id.Map.empty; //assume no refractors
  let term_data = TermData.empty; //assume no indication/selection decoratinos
  view(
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

let shown_types = (~globals: Globals.t, ctx, tys: list(Language.Typ.t)) =>
  globals.settings.core.show_implicit_quantifiers
    ? tys : List.map(tys, ~f=Language.ImplicitQuantification.shown_type(ctx));

let names_beside = (~globals, ctx, tys: list(Language.Typ.t)) =>
  Language.Typ.names_beside(ctx, shown_types(~globals, ctx, tys));

let view_typ_shown =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: Language.Ctx.t,
      ~together: list(Language.Typ.t),
      ~beside: option(Language.Typ.names)=?,
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t)=_ => [],
      ~left_out: list(Language.TyVar.t),
      typ: Language.Typ.t,
    )
    : Node.t => {
  let (segment, vars) =
    TypToSegment.typ_to_segment_shown(
      ~settings,
      ~show=
        Language.Typ.show_vars_in(
          ~ctx,
          ~beside?,
          shown_types(~globals, ctx, together),
        ),
      typ,
    );
  let after_tag = tag => [
    span_c("binder-tag", [Virtual_dom.Vdom.Node.text(tag)]),
  ];
  let extras = (tile: Id.t): option(Code.extras) =>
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
      });
    };
  view_segment(~extras, ~globals, segment);
};

/* How an implicit `poly` (ImplicitQuantification) shows, for every view of
   a type (this overrides [settings.show_implicit_quantifiers]):
   - with the "Implicit quantifiers" setting off, an outermost one is
     left out (ImplicitQuantification.leave_out_poly), so that a definition's
     type reads as written;
   - with it on, an outermost one is shown dimmed, before the type as written;
   - nested ones are always shown, as ordinary `poly`s: hiding one would
     show a different type.
   The `poly` of a constructor's own type ([~of_constructor]) is over the
   parameters of its type. Nobody wrote that either, and it is hidden alike. */
let view_typ_with =
    (
      ~globals: Globals.t,
      ~of_constructor=false,
      ~ctx: Language.Ctx.t,
      ~plain:
         (
           ~ctx: Language.Ctx.t,
           ~left_out: list(Language.TyVar.t),
           Language.Typ.t
         ) =>
         Node.t,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let typ = Language.Typ.as_displayed(typ);
  let left_out =
    globals.settings.core.show_implicit_quantifiers
      ? None
      : Language.ImplicitQuantification.leave_out_poly(
          ~of_constructor,
          ctx,
          typ,
        );
  switch (left_out, Language.ImplicitQuantification.split_implicit_poly(typ)) {
  /* Its names are read as the reader does, who sees no binder of them: one
     that means another binding there is tagged (Typ.show_vars_in). */
  | (Some((left_out, body)), _) => plain(~ctx, ~left_out, body)
  | (None, None) => plain(~ctx, ~left_out=[], typ)
  | (None, Some((tp, body))) =>
    let names =
      Language.TPat.tyvars_of(tp) |> List.map(~f=Language.TyVar.written);
    let binders = String.concat(~sep=", ", names);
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
        /* Its variables are bound in ctx, so that none links to an outer
           binder of the same written name. */
        plain(
          ~ctx=Language.(Typ.bind_binders(ctx, TPat.binders_of(tp))),
          ~left_out=[],
          body,
        ),
      ],
    );
  };
};

let view_typ =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Language.Ctx.t)=?,
      ~beside=?,
      ~of_constructor=false,
      typ: Language.Typ.t,
    ) => {
  let settings = {
    ...settings,
    show_implicit_quantifiers: true,
  };
  view_typ_with(
    ~globals,
    ~of_constructor,
    ~ctx=Option.value(ctx, ~default=Language.Ctx.empty),
    ~plain=
      (~ctx as inner, ~left_out, plain_typ) =>
        switch (ctx) {
        | Some(_) =>
          view_typ_shown(
            ~globals,
            ~settings,
            ~ctx=inner,
            ~together=[typ],
            ~beside?,
            ~left_out,
            plain_typ,
          )
        | None =>
          plain_typ
          |> TypToSegment.typ_to_segment_for_view(~settings)
          |> view_segment(~globals)
        },
    typ,
  );
};

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);
