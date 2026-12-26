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

let view_typ_shown =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: Language.Ctx.t,
      ~together: list(Language.Typ.t),
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t)=_ => [],
      ~implicit_tp: option(Language.TPat.t),
      typ: Language.Typ.t,
    )
    : Node.t => {
  /* If an outermost implicit `poly` is shown before [typ], bind its variables
     in [ctx] so occurrences in [typ] don't link to an outer binder of the
     same written name. */
  let ctx =
    Option.value_map(implicit_tp, ~default=[], ~f=Language.TPat.binders_of)
    |> Language.Typ.bind_binders(ctx);
  let (segment, vars) =
    TypToSegment.typ_to_segment_shown(
      ~settings,
      ~show=Language.Typ.show_vars_in(~ctx, together),
      typ,
    );
  let after_tag = tag => [
    span_c("binder-tag", [Virtual_dom.Vdom.Node.text(tag)]),
  ];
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
  view_segment(~extras, ~globals, segment);
};

/* How an implicit `poly` (ImplicitQuantification) shows, for every view of
   a type (this overrides [settings.show_implicit_quantifiers]):
   - with the "Implicit quantifiers" setting off, an outermost one is
     hidden, so that a definition's type reads as written;
   - otherwise, and with [~show_implicit] (for a type in an error message:
     "a -> a inconsistent with expected type ? -> ?" for `id(1)`, with
     `id : a -> a`, would make no sense), an outermost one is shown dimmed,
     before the type as written;
   - nested ones are always shown, as ordinary `poly`s: hiding one would
     show a different type.
   The `poly` of a constructor's own type ([~of_constructor]) is over the
   parameters of its type. Nobody wrote that either, and it is hidden alike. */
let view_typ_with =
    (
      ~globals: Globals.t,
      ~of_constructor=false,
      ~ctx: Language.Ctx.t,
      ~show_implicit: bool,
      ~plain:
         (~implicit_tp: option(Language.TPat.t), Language.Typ.t) => Node.t,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let hide =
    !show_implicit && !globals.settings.core.show_implicit_quantifiers;
  let typ = Language.Typ.as_displayed(typ);
  let split =
    switch (Language.Typ.term_of(typ)) {
    | Poly(tp, body) when hide && of_constructor => Some((tp, body))
    /* All others have only an inserted one to split off. */
    | _ => Language.ImplicitQuantification.split_implicit_poly(typ)
    };
  switch (split) {
  | None => plain(~implicit_tp=None, typ)
  /* Its names are read as the reader does, who sees no binder of them: one
     that means another binding there is tagged (Typ.show_vars_in). */
  | Some((tp, body)) when hide =>
    let (_, _, body) = Language.Typ.under_binder(ctx, tp, body);
    plain(~implicit_tp=None, body);
  | Some((tp, body)) =>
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
        plain(~implicit_tp=Some(tp), body),
      ],
    );
  };
};

let view_typ =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Language.Ctx.t)=?,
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
    ~show_implicit=Option.is_none(ctx),
    ~plain=
      (~implicit_tp, plain_typ) =>
        switch (ctx) {
        | Some(ctx) =>
          view_typ_shown(
            ~globals,
            ~settings,
            ~ctx,
            ~together=[typ],
            ~implicit_tp,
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
