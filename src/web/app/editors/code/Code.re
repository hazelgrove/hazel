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
  && !Token.is_keyword_for_sort(sort, token)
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
        is_in_buffer: bool,
        is_complete: bool,
        is_infix_var: bool,
        font_metrics: FontMetrics.t,
      ),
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
      let keyword_class =
        Token.is_keyword_for_sort(sort, token) ? ["keyword"] : [];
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

/* the text of [tokens]: whole pieces, and shards of tiles split across
   chunks (Measured.token) */
let view_tokens =
    (
      ~classes=no_classes,
      ~extras=no_extras,
      ~measured: Measured.t,
      ~settings: Settings.Model.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~refractor_rows: Id.Map.t(_),
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      /* false for non-final chunks of a chunked render: their trailing
         linebreak is a real row boundary, not a hanging last row */
      ~reserve_trailing_row: bool=true,
      /* `refine_sort` lets the caller refine a tile's syntactic mold-out sort
         using information unavailable at this purely syntactic layer (e.g.
         statics refining `Drv(Exp)` to `Drv(Jdmt)`/`Drv(Ctx)`/`Drv(Prop)`).
         The default leaves the mold sort unchanged. */
      ~refine_sort: (Id.t, Sort.t) => Sort.t=(_, sort) => sort,
      ~buffer_ids: list(Id.t),
      tokens: list(Measured.token),
    ) => {
  module DeferredLinebreaks = Measured.MkDeferredLinebreaks();

  let g_convex = EmptyHoleDec.view((font_metrics, Convex));
  let g_concave = EmptyHoleDec.view((font_metrics, Concave));

  let of_grout = (g: Grout.t): t => {
    switch (g.shape) {
    | Convex => g_convex
    | Concave => g_concave
    };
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
      /* a module's name in its stack header: the header editor parses it
         as a pattern, statics knows the module binder */
      | (MPat, Pat)
      | (Pat, MPat) => true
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
    of_delim'((
      Tile.token(t, i),
      Tile.arity(t),
      sort,
      is_consistent(sort, t),
      List.mem(buffer_ids, t.id, ~equal=Id.equal),
      Tile.is_complete(t),
      Piece.is_infix_delimiter_op_prefix(Tile(t)),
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
      let cls =
        List.mem(buffer_ids, secondary.id, ~equal=Id.equal)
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

  /* a refractor's deferred rows wait for the linebreak after its tile's
     last shard, as in Measured */
  let defer_rows = (t: Tile.t) =>
    switch (Id.Map.find(refractor_rows, t.id)) {
    | Some(n) => DeferredLinebreaks.update(n)
    | None => ()
    };

  let rec of_segment = (seg: Segment.t): list(Node.t) =>
    List.concat_map(~f=of_piece, seg)
  and of_piece =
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
        defer_rows(t);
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
    | Projector(pr) => [of_projector(pr)];

  /* a split tile is never projector syntax, so it takes no classes or
     extras */
  let of_token = (tok: Measured.token): list(Node.t) =>
    switch (tok) {
    | Whole(p) => of_piece(p)
    | Shard(t, i) =>
      let node = of_delim(t, i);
      if (i == Tile.r_shard(t)) {
        defer_rows(t);
      };
      [node];
    };

  let nodes = List.concat_map(~f=of_token, tokens);
  /* a trailing linebreak gets no final line box in pre flow, leaving the
     editor a row short: a zero-width space reserves the last row */
  switch (List.rev(tokens)) {
  | [Whole(Secondary(s)), ..._]
      when reserve_trailing_row && Secondary.is_linebreak(s) =>
    nodes @ [Node.text("\xe2\x80\x8b")]
  | _ => nodes
  };
};

let view =
    (
      ~classes=?,
      ~extras=?,
      ~measured: Measured.t,
      ~settings: Settings.Model.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~refractor_rows: Id.Map.t(_),
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      ~reserve_trailing_row=?,
      ~refine_sort=?,
      ~buffer_ids: list(Id.t),
      segment: Segment.t,
    ) =>
  view_tokens(
    ~classes?,
    ~extras?,
    ~measured,
    ~settings,
    ~shape_map,
    ~refractor_rows,
    ~font_metrics,
    ~term_data,
    ~reserve_trailing_row?,
    ~refine_sort?,
    ~buffer_ids,
    List.map(~f=p => Measured.Whole(p), segment),
  );

/* one block per measured chunk (editor.css), memoized by anchor: an
   unchanged chunk returns the same vdom node, so the diff skips it by
   reference (a chunk is whole lines, so the blocks render like the text).
   term_data and info_map are rebuilt every pass, so tiles compare by the
   sorts of_delim reads; c_flat identity covers the chunk's tokens (a split
   tile's shards by its shell, all of_delim reads of it) and projector/
   refractor shapes */
module ChunkViews = {
  type entry = {
    /* the measuring editor (Measured.t.owner) */
    cv_owner: int,
    /* the last render that reached it */
    mutable cv_seen: int,
    cv_flat: Obj.t, /* Measured.flat identity */
    cv_final: bool,
    cv_tiles: list(Tile.t), /* chunk tiles, cached off cv_flat */
    cv_sorts: array((Sort.t, option(Sort.t))),
    /* info_map and term_data identities at the last sort probe; a match
       skips the probe. under the same info_map, only the sorts a level
       gives its own tiles can move, so a new term_data probes just the
       chunk's tiles at the program's top level (record_top_frame reads
       context). left out: a module body's `;`s, whose sort changes when a
       member beside them breaks. until statics come, one can keep the
       class of its old sort, which the theme colors alike; probing them
       adds 3 ms to a draw of 1,600 members */
    mutable cv_info: Obj.t,
    mutable cv_td: Obj.t,
    cv_top: list(Tile.t),
    mutable cv_top_sorts: array((Sort.t, option(Sort.t))),
    /* whether the chunk holds buffer pieces, and the buffer_ids that was
       read of: a chunk outside both buffers draws alike under either */
    cv_buffered: bool,
    mutable cv_buffer: Obj.t,
    cv_fm: Obj.t,
    cv_settings: Obj.t,
    cv_node: Node.t,
  };
  /* by anchor, an entry per editor drawing it: editors sharing ids (a
     stack cell and its program) keep their own views. Every 64 renders,
     entries no render reached in the last 16 go */
  let cache: Measured.IdTbl.t(list(entry)) = Measured.IdTbl.create(256);
  let renders = ref(0);
  let tick = () => {
    incr(renders);
    if (renders^ mod 64 == 0) {
      Measured.IdTbl.filter_map_inplace(
        (_, es) =>
          switch (List.filter(~f=e => e.cv_seen >= renders^ - 16, es)) {
          | [] => None
          | es => Some(es)
          },
        cache,
      );
    };
  };
  let find = (owner: int, anchor: Id.t): option(entry) =>
    switch (Measured.IdTbl.find_opt(cache, anchor)) {
    | Some(es) =>
      switch (List.find(~f=e => e.cv_owner == owner, es)) {
      | Some(e) as found =>
        e.cv_seen = renders^;
        found;
      | None => None
      }
    | None => None
    };
  let replace = (anchor: Id.t, e: entry) => {
    let others =
      switch (Measured.IdTbl.find_opt(cache, anchor)) {
      | Some(es) => List.filter(~f=o => o.cv_owner != e.cv_owner, es)
      | None => []
      };
    Measured.IdTbl.replace(cache, anchor, [e, ...others]);
  };
};

/* every tile in the chunk subtree (of_delim consults term_data and
   refine_sort per tile; grout/secondary render from pieces alone) */
let rec chunk_tiles = (seg: Segment.t, acc: list(Tile.t)): list(Tile.t) =>
  List.fold_left(
    ~f=
      (acc, p: Piece.t) =>
        switch (p) {
        | Tile(t) =>
          List.fold_left(
            ~f=(acc, s) => chunk_tiles(s, acc),
            ~init=[t, ...acc],
            t.children,
          )
        | _ => acc
        },
    ~init=acc,
    seg,
  );

/* a chunk's tiles: whole pieces' subtrees, and its split tiles (their
   children render in other chunks) */
let token_tiles = (tokens: list(Measured.token)): list(Tile.t) =>
  List.fold_left(
    ~f=
      (acc, tok: Measured.token) =>
        switch (tok) {
        | Whole(p) => chunk_tiles([p], acc)
        | Shard(t, _) => [t, ...acc]
        },
    ~init=[],
    tokens,
  );

/* the tiles at the chunk's own level: at the program's top level, unless
   the chunk is nested in a module body */
let top_tiles = (tokens: list(Measured.token)): list(Tile.t) =>
  List.filter_map(
    ~f=
      (tok: Measured.token) =>
        switch (tok) {
        | Whole(Tile(t))
        | Shard(t, _) => Some(t)
        | Whole(_) => None
        },
    tokens,
  );

let token_ids = (tokens: list(Measured.token)): list(Id.t) =>
  List.concat_map(
    ~f=
      (tok: Measured.token) =>
        switch (tok) {
        | Whole(p) => Segment.ids_of_piece(p)
        | Shard(t, _) => [t.id]
        },
    tokens,
  );

let view_chunked =
    (
      ~measured: Measured.t,
      ~settings: Settings.Model.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~refractor_rows: Id.Map.t(_),
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      ~refine_sort: (Id.t, Sort.t) => Sort.t,
      /* identity of the statics map behind refine_sort (see cv_info) */
      ~statics_ident: Obj.t,
      ~buffer_ids: list(Id.t),
    )
    : list(Node.t) => {
  ChunkViews.tick();
  let n = Array.length(measured.chunks);
  let sorts_of = (tiles: list(Tile.t)) =>
    tiles
    |> List.map(~f=(t: Tile.t) =>
         (
           refine_sort(t.id, Tile.mold(t).out),
           Option.map(
             ~f=(d: TermData.data) => d.sort,
             Id.Map.find(term_data, t.id),
           ),
         )
       )
    |> Array.of_list;
  let buffer = lazy(Id.Set.of_list(buffer_ids));
  let buffered = (ch: Measured.chunk) =>
    !List.is_empty(buffer_ids)
    && List.exists(
         ~f=id => Id.Set.mem(Lazy.force(buffer), id),
         token_ids(ch.c_tokens),
       );
  let render = (ch: Measured.chunk, final: bool): t =>
    span(
      ~attrs=[Attr.class_("code-chunk")],
      view_tokens(
        ~measured,
        ~settings,
        ~shape_map,
        ~refractor_rows,
        ~font_metrics,
        ~term_data,
        ~reserve_trailing_row=final,
        ~refine_sort,
        ~buffer_ids,
        ch.c_tokens,
      ),
    );
  List.init(n, ~f=i => i)
  |> List.map(~f=i => {
       let ch = measured.chunks[i];
       let final = i == n - 1;
       let stable = (e: ChunkViews.entry) =>
         phys_equal(e.cv_flat, Obj.repr(ch.c_flat))
         && e.cv_final == final
         && (
           phys_equal(e.cv_buffer, Obj.repr(buffer_ids))
           || !e.cv_buffered
           && !buffered(ch)
         )
         && phys_equal(e.cv_fm, Obj.repr(font_metrics))
         && phys_equal(e.cv_settings, Obj.repr(settings));
       switch (ChunkViews.find(measured.owner, ch.c_anchor)) {
       | Some(e)
           when
             stable(e)
             && phys_equal(e.cv_info, statics_ident)
             && (
               phys_equal(e.cv_td, Obj.repr(term_data))
               || e.cv_top_sorts == sorts_of(e.cv_top)
             ) =>
         e.cv_td = Obj.repr(term_data);
         e.cv_buffer = Obj.repr(buffer_ids);
         e.cv_node;
       | Some(e) when stable(e) && e.cv_sorts == sorts_of(e.cv_tiles) =>
         e.cv_info = statics_ident;
         e.cv_td = Obj.repr(term_data);
         e.cv_top_sorts = sorts_of(e.cv_top);
         e.cv_buffer = Obj.repr(buffer_ids);
         e.cv_node;
       | _ =>
         let tiles = token_tiles(ch.c_tokens);
         let top = ch.c_nested ? [] : top_tiles(ch.c_tokens);
         let node = render(ch, final);
         let e = {
           ChunkViews.cv_owner: measured.owner,
           cv_seen: ChunkViews.renders^,
           cv_flat: Obj.repr(ch.c_flat),
           cv_final: final,
           cv_tiles: tiles,
           cv_sorts: sorts_of(tiles),
           cv_info: statics_ident,
           cv_td: Obj.repr(term_data),
           cv_top: top,
           cv_top_sorts: sorts_of(top),
           cv_buffered: buffered(ch),
           cv_buffer: Obj.repr(buffer_ids),
           cv_fm: Obj.repr(font_metrics),
           cv_settings: Obj.repr(settings),
           cv_node: node,
         };
         ChunkViews.replace(ch.c_anchor, e);
         node;
       };
     });
};
