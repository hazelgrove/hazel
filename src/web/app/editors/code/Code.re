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

/* One tuple argument, so the memo is keyed on all of it: memoizing the
   curried version cached only its partial application on the token. */
let of_delim' =
  Core.Memo.general(
    ~hashable=Core.Hashtbl.Hashable.poly,
    ~cache_size_bound=10000,
    (
      (
        token: string,
        plurality: int,
        sort: Sort.t,
        is_consistent: bool,
        /* ghost witness shard: render the completed-remainder styling the
           retired suggestion buffer used (fed only by ghost marks now) */
        is_in_buffer: bool,
        is_complete: bool,
        is_infix_var: bool,
        /* WITNESS sub-token: how many leading chars of `token` the user
           actually typed. -1 = not a witness (whole token). 0..len-1 =
           render the [0, typed_len) prefix normal and the remainder
           ghost (an incomplete-delimiter span continuing the token). */
        typed_len: int,
        font_metrics: FontMetrics.t,
      ),
    ): t => {
      let raw_cls =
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
      /* A witness split: the whole tile is ghost-marked, but the typed
         prefix is the user's text. The outer span is not faded and keeps
         the unfinished construct's color; only the remainder span is
         ghost. */
      let is_split =
        typed_len >= 0
        && typed_len < String.length(token)
        && raw_cls != "string-lit";
      let plurality = plurality == 1 ? "mono" : "poly";
      let in_buffer = is_in_buffer && !is_split ? ["in-parsed-buffer"] : [];
      let var_class = is_ref(token, sort) ? ["ref"] : [];
      let keyword_class = Token.is_keyword(token) ? ["keyword"] : [];
      /* string-lit rendering (grapheme-aware) never coincides with a
         witness (delimiters aren't strings), so the split path is
         plain text — safe for the caret overlay, which measures by
         token column, not DOM span count */
      let contents =
        if (is_split) {
          let typed = String.sub(token, ~pos=0, ~len=typed_len);
          let ghost =
            String.sub(
              token,
              ~pos=typed_len,
              ~len=String.length(token) - typed_len,
            );
          /* the typed prefix inherits the parent token's color (bare
             text, no wrapper); the remainder gets the ghost styling
             the retired suggestion buffer used */
          [text(typed), span_c("in-parsed-buffer", [text(ghost)])];
        } else {
          /* Wide clusters (emoji, CJK) need an explicit cell so the glyph
             occupies the two columns Measured gave it. Pure ASCII -- nearly
             every token -- skips straight to a text node. */
          Unicode.is_simple_ascii(token)
            ? [text(token)] : GraphemeView.render(~font_metrics, token);
        };
      span(
        ~attrs=[
          Attr.classes(
            ["token", raw_cls, plurality]
            @ in_buffer
            @ var_class
            @ keyword_class,
          ),
        ],
        contents,
      );
    },
  );

let secondary_text = (cls, str) => span_c(cls, [text(str)]);

/* Comments are measured in columns like any other text, so a comment with a
   wide cluster needs the same explicit cells as a token. */
let comment_text = (~font_metrics: FontMetrics.t, cls, str) =>
  Unicode.is_simple_ascii(str)
    ? secondary_text(cls, str)
    : span_c(cls, GraphemeView.render(~font_metrics, str));

let whitespace_token = (row, col) =>
  String.make(row, '\n') ++ String.make(col, ' ');

/* The extra classes a tile carries, by id. */
let no_classes = (_: Id.t) => [];

/* What a viewer adds to a tile: attributes on a span around it, and nodes
   shown after it, in that span. */
type extras = {
  attrs: list(Attr.t),
  after: list(t),
};

let no_extras = (_: Id.t): option(extras) => None;

let view =
    (
      ~classes=no_classes,
      ~extras=no_extras,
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
      /* (id, shard) marks of display-only ghost pieces spliced into the
         segment (CachedSyntax.ghost_marks); shard-precise so a ghost
         closer doesn't gray its tile's real opener */
      ~ghost_marks: list((Id.t, option(int)))=[],
      /* WITNESS sub-token styling: (tile id, shard idx) -> typed_len */
      ~typed_lens: list(((Id.t, int), int))=[],
      segment: Segment.t,
    ) => {
  module DeferredLinebreaks = Measured.MkDeferredLinebreaks();

  let g_convex = EmptyHoleDec.view((font_metrics, Convex));
  let g_concave = EmptyHoleDec.view((font_metrics, Concave));

  /* Node.t's None/Some shadow option's, so match structurally */
  let ghost_mark = (id: Id.t, shard: option(int)): bool =>
    List.exists(ghost_marks, ~f=((mid, msh): (Id.t, option(int))) =>
      Id.equal(mid, id) && msh == shard
    );

  let of_grout = (g: Grout.t): t => {
    let hole =
      switch (g.shape) {
      | Convex => g_convex
      | Concave => g_concave
      };
    ghost_mark(g.id, Stdlib.Option.none)
      ? span_c("in-parsed-buffer", [hole]) : hole;
  };

  let lb_icon = settings.secondary_icons ? "⏎" : "";
  let ws_icon = settings.secondary_icons ? "·" : " ";

  let sort = (t: Tile.t): Sort.t => refine_sort(t.id, Tile.mold(t).out);

  let is_consistent = (sort: Sort.t, t: Tile.t) =>
    switch (Id.Map.find(term_data, t.id)) {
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

  /* a tile whose shards are only display-ghosts is still INCOMPLETE
     to the user — keep the incomplete-delimiter color it had before
     the ghost spliced in */
  let tile_ghosted = (t: Piece.tile): bool =>
    List.exists(ghost_marks, ~f=((mid, _): (Id.t, option(int))) =>
      Id.equal(mid, t.id)
    );

  let typed_len_of = (id: Id.t, i: int): int =>
    List.fold_left(
      typed_lens, ~init=-1, ~f=(acc, ((tid, sh), n): ((Id.t, int), int)) =>
      Id.equal(tid, id) && sh == i ? n : acc
    );
  let of_delim = (t: Piece.tile, i: int): t => {
    let sort = sort(t);
    of_delim'((
      Tile.token(t, i),
      Tile.arity(t),
      sort,
      is_consistent(sort, t),
      ghost_mark(t.id, Option.some(i)),
      Tile.is_complete(t) && !tile_ghosted(t),
      Piece.is_infix_delimiter_op_prefix(Tile(t)),
      typed_len_of(t.id, i),
      font_metrics,
    ));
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
    | Comment(str) =>
      /* a ghost-marked comment is a witness-remainder ghost (spliced
         by DisplayFork), styled like the retired suggestion buffer */
      let cls =
        ghost_mark(secondary.id, Stdlib.Option.none)
          ? "in-unparsed-buffer" : "comment";
      let lines = String.split(str, ~on='\n');
      let nodes =
        List.mapi(lines, ~f=(i, line) =>
          (
            i == 0
              ? []
              : [
                Node.text(
                  String.make(DeferredLinebreaks.of_secondary(), '\n'),
                ),
              ]
          )
          @ [comment_text(~font_metrics, cls, line)]
        )
        |> List.concat;
      span(nodes);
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
                i => [of_delim(t, i)],
                (acc, seg, i) => acc @ of_segment(seg) @ [of_delim(t, i)],
                Aba.mk(t.shards, t.children),
              );
            let _ =
              switch (Id.Map.find(refractor_rows, t.id)) {
              | Some(n) =>
                DeferredLinebreaks.update(n) |> ignore;
                ();
              | None => ()
              };
            switch (classes(t.id), extras(t.id)) {
            | ([], None) => nodes
            | (clss, None) => [span(~attrs=[Attr.classes(clss)], nodes)]
            | (clss, Some({ attrs, after })) => [
                span(~attrs=[Attr.classes(clss), ...attrs], nodes @ after),
              ]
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
