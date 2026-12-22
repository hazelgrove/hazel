open Virtual_dom.Vdom;
open Node;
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

let view_typ =
    (
      ~globals: Globals.t,
      ~settings,
      ~ctx: option(Language.Ctx.t)=?,
      ~keep_outer_rec=false,
      typ: Language.Typ.t,
    ) =>
  typ
  |> TypToSegment.typ_to_segment(~settings, ~ctx?, ~keep_outer_rec)
  |> view_segment(~globals);

/* A type as it reads where [ctx] is in scope (among [together], by default
   just itself; see TypToSegment.typ_to_segment_shown). Recursive types
   matching an alias in scope are abbreviated (unless [~keep_outer_rec]
   keeps an outermost `rec` whole for alias definitions), shadowed names
   carry their disambiguating tag, and each type variable the program binds
   links to where it is bound. */
let view_typ_shown =
    (
      ~globals: Globals.t,
      ~settings,
      ~ctx: Language.Ctx.t,
      ~keep_outer_rec=false,
      ~together: option(list(Language.Typ.t))=?,
      typ: Language.Typ.t,
    )
    : Node.t => {
  let (segment, vars) =
    TypToSegment.typ_to_segment_shown(
      ~settings,
      ~ctx,
      ~keep_outer_rec,
      ~together?,
      typ,
    );
  /* The click is the link's alone: a type is also shown inside things that
     are themselves clicked, such as a row of the problems sidebar or the
     context inspector. */
  let link = site => [
    Attr.class_("binding-link"),
    Attr.on_click_js_of_ocaml(_ =>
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
  view_segment(~extras, ~globals, segment);
};

let view_any = (~globals: Globals.t, ~settings, any: Language.Any.t) =>
  any |> ExpToSegment.any_to_segment(~settings) |> view_segment(~globals);
