open Virtual_dom.Vdom;
open Node;
open Haz3lcore;
open Util;
open Util.WebUtil;
open Poly;

/* Helpers for rendering code text with holes and syntax highlighting */

let is_ref = (token: string, sort: Sort.t) =>
  !Poly.equal(sort, Pat)
  && !Poly.equal(sort, TPat)
  && !Token.is_keyword(token)
  && !Token.is_base_typ(token)
  && Token.is_typ_var(token);

let of_delim' =
  Core.Memo.general(
    ~cache_size_bound=10000,
    (
      token: string,
      plurality: int,
      sort: Sort.t,
      is_consistent: bool,
      is_in_buffer: bool,
      is_complete: bool,
      is_infix_var: bool,
      font_metrics: FontMetrics.t,
    ): t => {
      let base_cls =
        switch (token) {
        | _ when !is_consistent => "sort-inconsistent"
        | _ when !is_complete => "incomplete"
        | _ when Token.is_llm_hole(token) => "llm-waiting"
        | _ when Token.is_explicit_hole(token) => "explicit-hole"
        | _ when Token.is_string(token) => "string-lit"
        /* operator-in-progress (`=` toward `=>`): an obligation
           mid-entry, not an inconsistency — same color as other
           incomplete delimiters (was error-red via "Any") */
        | _ when is_infix_var => "incomplete"
        | _ => Sort.class_of(sort)
        };
      let plurality = plurality == 1 ? "mono" : "poly";
      let in_buffer = is_in_buffer ? ["in-parsed-buffer"] : [];
      let var_class = is_ref(token, sort) ? ["ref"] : [];
      let keyword_class = Token.is_keyword(token) ? ["keyword"] : [];
      span(
        ~attrs=[
          Attr.classes(
            ["token", base_cls, plurality]
            @ in_buffer
            @ var_class
            @ keyword_class,
          ),
        ],
        /* Wide clusters (emoji, CJK) need an explicit cell so the glyph
           occupies the two columns Measured gave it. Pure ASCII -- nearly
           every token -- skips straight to a text node. */
        Unicode.is_simple_ascii(token)
          ? [text(token)] : GraphemeView.render(~font_metrics, token),
      );
    },
  );

let secondary_text =
  Core.Memo.general(~cache_size_bound=10000, (cls, str) =>
    span_c(cls, [text(str)])
  );

/* Comments are measured in columns like any other text, so a comment with a
   wide cluster needs the same explicit cells as a token. */
let comment_text = (~font_metrics: FontMetrics.t, cls, str) =>
  Unicode.is_simple_ascii(str)
    ? secondary_text(cls, str)
    : span_c(cls, GraphemeView.render(~font_metrics, str));

let whitespace_token =
  Core.Memo.general(~cache_size_bound=10000, (row, col) =>
    String.make(row, '\n') ++ String.make(col, ' ')
  );

/* The extra classes a tile carries, by id. */
let no_classes = (_: Id.t) => [];

let view =
    (
      ~inferred_types: InferredTypes.t=InferredTypes.empty,
      ~inference_interactive=false,
      ~classes=no_classes,
      ~measured: Measured.t,
      ~settings: Settings.Model.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~refractor_rows: Id.Map.t(_),
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      /* `refine_sort` lets the caller refine a tile's syntactic mold-out sort
         using information unavailable at this purely syntactic layer (e.g.
         statics refining `Drv(Exp)` to `Drv(Jdmt)`/`Drv(Ctx)`/`Drv(Prop)`).
         The default leaves the mold sort unchanged. */
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~buffer_ids: list(Id.t),
      segment: Segment.t,
    ) => {
  module DeferredLinebreaks = Measured.MkDeferredLinebreaks();

  let g_convex = EmptyHoleDec.view(font_metrics, Convex);
  let g_concave = EmptyHoleDec.view(font_metrics, Concave);

  let inferred_entry = id =>
    Id.Map.find_opt(id, inferred_types.entries)
    |> Option.filter(~f=InferredTypes.visible);
  let inferred_label = entry => {
    let label =
      InferredTypes.label(entry)
      ++ (List.length(entry.candidates) > 1 ? " ▾" : "");
    span(
      ~attrs=[Attr.classes(["inferred-type-text"])],
      [
        text(
          inference_interactive
            ? String.make(Token.bounding_box(label).col, ' ') : label,
        ),
      ],
    );
  };

  let of_grout = (g: Grout.t): t => {
    switch (inferred_entry(g.id)) {
    | Some(entry) when Option.is_none(entry.applied) =>
      inferred_label(entry)
    | _ =>
      switch (g.shape) {
      | Convex => g_convex
      | Concave => g_concave
      }
    };
  };

  let lb_icon = settings.secondary_icons ? "⏎" : "";
  let ws_icon = settings.secondary_icons ? "·" : " ";

  let sort = (t: Tile.t): Sort.t => refine_sort(t.id, Tile.mold(t).out);

  let is_consistent = (sort: Sort.t, t: Tile.t) =>
    switch (Id.Map.find_opt(t.id, term_data)) {
    | None => true
    | Some(data) =>
      switch (sort, data.sort) {
      | (Any, _)
      | (_, Any) => true
      | (Rul, Exp) => true
      | (Exp, Rul) => true
      /* All Drv(_) sub-sorts (Jdmt/Ctx/Prop/Exp) are treated as mutually
         consistent for highlighting purposes. term_data carries the sort
         the parser assigned (always the collapsed Drv(Exp) for these), so
         strict sort equality with the statics-refined sort would spuriously
         flag judgments/contexts/propositions as inconsistent. */
      | (Drv(_), _) => true
      | _ => sort == data.sort
      }
    };

  let of_delim = (t: Piece.tile, i: int): t => {
    let sort = sort(t);
    of_delim'(
      Tile.token(t, i),
      Tile.arity(t),
      sort,
      is_consistent(sort, t),
      List.mem(buffer_ids, t.id, ~equal=Id.equal),
      Tile.is_complete(t),
      Piece.is_infix_delimiter_op_prefix(Tile(t)),
      font_metrics,
    );
  };

  let display_delim = (t: Piece.tile, i) =>
    switch (inferred_entry(t.id)) {
    | Some(entry) when Option.is_none(entry.applied) =>
      inferred_label(entry)
    | Some(_) when List.last(t.shards) == Some(i) =>
      span([of_delim(t, i), text(inference_interactive ? "  " : " ▾")])
    | _ => of_delim(t, i)
    };

  let measure_of = p => Measured.find_p(~msg="Text", p, measured);

  let of_secondary = (secondary: Secondary.t) =>
    switch (secondary.content) {
    | Whitespace(str) when String.equal(str, Token.linebreak) =>
      let indent = measure_of(Secondary(secondary)).last.col;
      let token = whitespace_token(DeferredLinebreaks.of_secondary(), indent);
      Node.text(lb_icon ++ token);
    | Whitespace(str) when String.equal(str, Token.space) =>
      Node.text(ws_icon)
    | Whitespace(_) => failwith("Code: Unrecognized Secondary")
    | Comment(str) when List.mem(buffer_ids, secondary.id, ~equal=Id.equal) =>
      comment_text(~font_metrics, "in-unparsed-buffer", str)
    | Comment(str) => comment_text(~font_metrics, "comment", str)
    };

  let of_projector = (pr: Base.projector) => {
    /* Read-only viewers (e.g. agent context) pass an empty shape map; folds
       would render as invisible whitespace. Show the standard fold glyph. */
    switch (pr.kind) {
    | ProjectorCore.Kind.Fold when Id.Map.is_empty(shape_map) =>
      span(
        ~attrs=[Attr.classes(["token", "fold-projector", "mono"])],
        [text({|⋱|})],
      )
    | _ =>
      let indent = measure_of(Projector(pr)).last.col;
      let size = DeferredLinebreaks.of_projector(pr, shape_map);
      let token =
        whitespace_token(size.row, size.row == 0 ? size.col : indent);
      Node.text(token);
    };
  };

  let rec of_segment = (seg: Segment.t): list(Node.t) =>
    List.concat_map(
      ~f=
        fun
        | Piece.Tile(t) => {
            /* fold_left (not Aba.join, which folds right-to-left) so DeferredLinebreaks
             * side effects fire in document order, matching Measured.of_segment */
            let nodes =
              Aba.fold_left(
                i => [display_delim(t, i)],
                (acc, seg, i) =>
                  acc @ of_segment(seg) @ [display_delim(t, i)],
                Aba.mk(t.shards, t.children),
              );
            let _ =
              switch (Id.Map.find_opt(t.id, refractor_rows)) {
              | Some(n) =>
                DeferredLinebreaks.update(n) |> ignore;
                ();
              | None => ()
              };
            let inferred_classes =
              Option.is_some(inferred_entry(t.id))
                ? ["inferred-type-applied"] : [];
            switch (classes(t.id) @ inferred_classes) {
            | [] => nodes
            | clss => [span(~attrs=[Attr.classes(clss)], nodes)]
            };
          }
        | Grout(g) => [of_grout(g)]
        | Secondary(s) => [of_secondary(s)]
        | Projector(pr) => [of_projector(pr)],
      seg,
    );

  /* Trailing filler: a text layer ending in a linebreak gets no
     final line box from HTML, so an empty last line left the editor
     one row short (caret overhanging into the result area). The
     zero-width space forces the line box and is invisible (and
     harmless mid-line) otherwise. */
  of_segment(segment) @ [Node.text("\xe2\x80\x8b")];
};
