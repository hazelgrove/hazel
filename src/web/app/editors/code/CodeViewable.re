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

let shape_views =
    (
      ~shapes: Id.t => list(list(string)),
      ~font_metrics: FontMetrics.t,
      ~measured: Measured.t,
      segment: Segment.t,
    )
    : list(Node.t) => {
  let draw = (id, tips, measurement) =>
    List.map(shapes(id), ~f=classes =>
      ShardDec.simple(
        {
          font_metrics,
          tips: ShardDec.tips_of_shapes(tips),
          measurement,
        },
        ["type-shape", ...classes],
      )
    );
  let rec go = (segment: Segment.t): list(Node.t) =>
    List.concat_map(
      segment,
      ~f=
        fun
        | Piece.Tile(t) =>
          List.concat_map(
            Measured.find_shards(
              ~msg="CodeViewable.shape_views",
              t,
              measured,
            ),
            ~f=((i, measurement)) =>
            draw(t.id, Tile.shapes(Tile.shard_of(t, i)), measurement)
          )
          @ List.concat_map(t.children, ~f=go)
        | Grout(g) =>
          draw(g.id, Grout.shapes(g), Measured.find_g(g, measured))
        | Projector(_)
        | Secondary(_) => [],
    );
  go(segment);
};

let slice_view =
    (
      ~slice: Id.Set.t,
      ~font_metrics: FontMetrics.t,
      ~measured: Measured.t,
      segment: Segment.t,
    )
    : list(Node.t) =>
  if (Id.Set.is_empty(slice)) {
    [];
  } else {
    let tiles =
      shape_views(
        ~shapes=id => Id.Set.mem(slice, id) ? [["joint-hl"]] : [],
        ~font_metrics,
        ~measured,
        segment,
      );
    let gaps =
      List.concat_map(
        Highlight.joint_gaps(slice, segment), ~f=((shape_init, run)) =>
        Highlight.of_segment(
          ~measured,
          ~shape_map=ProjectorCore.Shape.Map.empty,
          ~font_metrics,
          ~shape_init,
          ~clss=["joint-hl", "joint-gap"],
          run,
        )
      );
    [div_c("joint-highlights", tiles @ gaps)];
  };

let view_shaped =
    (
      ~extras=?,
      ~slice: Id.Set.t=Id.Set.empty,
      ~shapes,
      ~globals: Globals.t,
      segment: Segment.t,
    )
    : Node.t => {
  let shape_map = ProjectorCore.Shape.Map.empty;
  let refractor_rows = Id.Map.empty;
  let measured = Measured.of_segment(segment, shape_map, refractor_rows);
  let font_metrics = FontMetrics.plain(globals.live.font_metrics);
  let code =
    Code.view(
      ~extras?,
      ~measured,
      ~settings=globals.settings,
      ~shape_map,
      ~refractor_rows,
      ~font_metrics,
      ~term_data=TermData.empty,
      ~buffer_ids=[],
      segment,
    );
  div_c(
    "code",
    [
      span_c(
        "code-text shaped",
        slice_view(~slice, ~font_metrics, ~measured, segment)
        @ shape_views(~shapes, ~font_metrics, ~measured, segment)
        @ code,
      ),
    ],
  );
};

let view_segment =
    (~classes=?, ~extras=?, ~globals: Globals.t, segment: Segment.t) => {
  let globals = {
    ...globals,
    live: {
      ...globals.live,
      font_metrics: FontMetrics.plain(globals.live.font_metrics),
    },
  };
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

/* A segment laid out to a width, broken over lines and indented, so it
   reads down and not across. A layout that fails (the prettifier's Failure
   or Invalid_argument) leaves the segment as it was, on one line, rather
   than losing the view; other exceptions, such as running out of stack or
   memory, are not hidden. */
let lay_out = (~width: int, segment: Segment.t): Segment.t =>
  try(PrettySegment.prettify(~width, segment)) {
  | Failure(_)
  | Invalid_argument(_) => segment
  };

/* How many columns of code fit across the window: its width less a
   panel's padding and scrollbar (64px), and a few columns for the words a
   type follows (":", "lifted to"). Both inspectors lay types out to it. */
let window_columns = (globals: Globals.t): int => {
  let px = float_of_int(Js_of_ocaml.Dom_html.window##.innerWidth) -. 64.;
  /* a zero column width (before the font is measured) would divide to
     infinity */
  let col_width = Float.max(1., globals.live.font_metrics.col_width);
  int_of_float(px /. col_width) - 4;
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
  let typ = Language.Typ.as_displayed(typ);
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

type draw =
  (
    ~classes: Id.t => list(string)=?,
    ~extras: Id.t => option(Code.extras)=?,
    ~globals: Globals.t,
    Segment.t
  ) =>
  Node.t;

/* A type as it is shown where [~ctx] is in scope, among [~together], as they are
   shown. [~left_out]: the variables of a `poly` that is left out of the type.
   [~part]: what to show of the type, whose names are read in the whole. */
let view_typ_shown =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: Language.Ctx.t,
      ~against,
      ~together: list(Language.Typ.t),
      ~beside: option(Language.Typ.names),
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t),
      ~decorate:
         (Id.t, option(Id.t)) => option(list(Virtual_dom.Vdom.Attr.t)),
      ~left_out: list(Language.TyVar.t),
      ~part: Language.Typ.t => Language.Typ.t,
      ~draw: draw,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let show = Language.Typ.show_vars_in(~ctx, ~beside?, together);
  let (segment, vars, dynamic_ids) =
    TypToSegment.shown_with_diff_ids(
      ~against,
      ~settings,
      ~show=
        typ => {
          let (typ, vars) = show(typ);
          (part(typ), vars);
        },
      typ,
    );
  let after_tag = tag => [
    span_c("binder-tag", [Virtual_dom.Vdom.Node.text(tag)]),
  ];
  let extras = (tile: Id.t): option(Code.extras) =>
    switch (Id.Map.find(vars, tile)) {
    | Some({ site: None, tag: None, _ })
    | None =>
      decorate(tile, None)
      |> Option.map(~f=(attrs): Code.extras =>
           {
             attrs,
             after: [],
           }
         )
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
        attrs:
          Option.value_or_thunk(decorate(tile, site), ~default=() =>
            Option.value_map(site, ~default=[], ~f=link)
          )
          @ explain,
        after: Option.value_map(tag, ~default=[], ~f=after_tag),
      });
    };
  let classes = id => Id.Set.mem(dynamic_ids, id) ? ["dynamic"] : [];
  draw(~classes, ~extras, ~globals, segment);
};

let view_typ =
    (
      ~globals: Globals.t,
      ~settings: ExpToSegment.Settings.t,
      ~ctx: option(Language.Ctx.t)=?,
      ~against=?,
      ~together: option(list(Language.Typ.t))=?,
      ~beside: option(Language.Typ.names)=?,
      ~link: Id.t => list(Virtual_dom.Vdom.Attr.t)=_ => [],
      ~decorate:
         (Id.t, option(Id.t)) => option(list(Virtual_dom.Vdom.Attr.t))=(
                                                                    _,
                                                                    _,
                                                                    ) =>
                                                                    None,
      ~of_constructor=false,
      ~draw: draw=view_segment,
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
      view_typ_shown(
        ~globals,
        ~settings,
        ~ctx,
        ~against,
        ~together,
        ~beside,
        ~link,
        ~decorate,
        ~left_out,
        ~part,
        ~draw,
        plain_typ,
      );
    | None =>
      part(plain_typ)
      |> TypToSegment.typ_to_segment_for_view(~settings)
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
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);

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
      ~globals: Globals.t,
      ~settings=code_view_settings,
      ~against=?,
      ~ctx,
      ~together=?,
      ~beside=?,
      ~decorate=?,
      ~of_constructor=false,
      ~draw=?,
      typ,
    ) => {
  open Virtual_dom.Vdom;
  /* A click follows the link without also focusing or toggling a projector
     or activating a Problems row. The editor needs right pointerdown to
     open its context menu, as on the rest of the projector. */
  let link = site => [
    Attr.class_("binding-link"),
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
    ~globals,
    ~settings,
    ~against?,
    ~ctx,
    ~together?,
    ~beside?,
    ~link,
    ~decorate?,
    ~of_constructor,
    ~draw?,
    typ,
  );
};
