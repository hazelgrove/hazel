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
      ~font_metrics=globals.font_metrics,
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

/* Under their ids, which links go to, and their written names, which decide
   what is tagged: Typ.bind_apart keeps neither. */
let bind_shown = (ctx: Language.Ctx.t, tp: Language.TPat.t): Language.Ctx.t =>
  List.fold_left(Language.TPat.binders_of(tp), ~init=ctx, ~f=(ctx, b) =>
    switch (Language.TPat.tyvar_of_utpat(b)) {
    | Some(name) => Language.Typ.bind_named(ctx, ~name, b, Abstract)
    | None => ctx
    }
  );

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
  /* If an outermost implicit `poly` was split off, bind its variables in
     [ctx] so occurrences in [typ] don't link to an outer binder of the
     same written name. */
  let ctx = Option.fold(implicit_tp, ~init=ctx, ~f=bind_shown);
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
     hidden, so that a definition's type reads as written, unless the type
     would read as another one in [ctx] or [~beside] the types it is compared
     with (ImplicitQuantification.reads_the_same_without_poly);
   - otherwise, and with [~show_implicit] (for a type in an error message:
     "a -> a inconsistent with expected type ? -> ?" for `id(1)`, with
     `id : a -> a`, would make no sense), an outermost one is shown dimmed,
     before the type as written;
   - nested ones are always shown, as ordinary `poly`s: hiding one would
     show a different type. */
let view_typ_with =
    (
      ~globals: Globals.t,
      ~ctx: Language.Ctx.t,
      ~beside: list(Language.Typ.t)=[],
      ~show_implicit=false,
      ~plain:
         (~implicit_tp: option(Language.TPat.t), Language.Typ.t) => Node.t,
      typ: Language.Typ.t,
    )
    : Node.t => {
  /* What a type is displayed as decides what is outermost in it. */
  let typ = Language.Typ.as_displayed(typ);
  let hide =
    !show_implicit
    && !globals.settings.core.show_implicit_quantifiers
    && Language.ImplicitQuantification.reads_the_same_without_poly(
         ctx,
         ~beside=List.map(~f=Language.Typ.as_displayed, beside),
         typ,
       );
  if (hide) {
    switch (Language.ImplicitQuantification.split_implicit_poly(typ)) {
    | Some((tp, body)) => plain(~implicit_tp=Some(tp), body)
    | None => plain(~implicit_tp=None, typ)
    };
  } else {
    switch (Language.ImplicitQuantification.split_implicit_poly(typ)) {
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
    | None => plain(~implicit_tp=None, typ)
    };
  };
};

let view_typ =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Language.Ctx.t)=?,
      typ: Language.Typ.t,
    ) => {
  let settings = {
    ...settings,
    show_implicit_quantifiers: true,
  };
  view_typ_with(
    ~globals,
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
