open Virtual_dom.Vdom;
open Node;
open Haz3lcore;
open Util;
open Util.WebUtil;

/* Helpers for rendering code text with holes and syntax highlighting */

let is_ref = (token: string, sort: Sort.t) =>
  sort != Pat
  && sort != TPat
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

/* the text of [tokens]: whole pieces, and shards of tiles split across
   chunks (Measured.token) */
let view_tokens =
    (
      ~classes=no_classes,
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

  let g_convex = EmptyHoleDec.view(font_metrics, Convex);
  let g_concave = EmptyHoleDec.view(font_metrics, Concave);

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
    switch (Id.Map.find_opt(t.id, term_data)) {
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
    of_delim'(
      Tile.token(t, i),
      Tile.arity(t),
      sort,
      is_consistent(sort, t),
      List.mem(t.id, buffer_ids),
      Tile.is_complete(t),
      Piece.is_infix_delimiter_op_prefix(Tile(t)),
      font_metrics,
    );
  };

  let measure_of = p => Measured.find_p(~msg="Text", p, measured);

  let of_secondary = (secondary: Secondary.t) =>
    switch (secondary.content) {
    | Whitespace(str) when str == Token.linebreak =>
      let indent = measure_of(Secondary(secondary)).last.col;
      let token = whitespace_token(DeferredLinebreaks.of_secondary(), indent);
      Node.text(lb_icon ++ token);
    | Whitespace(str) when str == Token.space => Node.text(ws_icon)
    | Whitespace(_) => failwith("Code: Unrecognized Secondary")
    | Comment(str) when List.mem(secondary.id, buffer_ids) =>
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

  /* a refractor's deferred rows wait for the linebreak after its tile's
     last shard, as in Measured */
  let defer_rows = (t: Tile.t) =>
    switch (Id.Map.find_opt(t.id, refractor_rows)) {
    | Some(n) => DeferredLinebreaks.update(n)
    | None => ()
    };

  let rec of_segment = (seg: Segment.t): list(Node.t) =>
    List.concat_map(of_piece, seg)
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
        switch (classes(t.id)) {
        | [] => nodes
        | clss => [span(~attrs=[Attr.classes(clss)], nodes)]
        };
      }
    | Grout(g) => [of_grout(g)]
    | Secondary(s) => [of_secondary(s)]
    | Projector(pr) => [of_projector(pr)]
    | Splice(s) => of_segment(s.content);

  /* a split tile is never projector syntax, so it takes no classes */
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

  let nodes = List.concat_map(of_token, tokens);
  /* A tab projector on the last line defers linebreaks that no
     following (real) linebreak ever consumes; materialize them so the
     text flow reserves the hang-below rows instead of letting the
     projector protrude past the editor bottom. Only the final chunk
     reserves them (reserve_trailing_row), as Measured adds them only
     there (add_top_level ~top_level=final). */
  let deferred =
    switch (reserve_trailing_row ? DeferredLinebreaks.consume() : 0) {
    | 0 => []
    | n => [text(String.make(n, '\n'))]
    };
  /* a trailing linebreak (or bare deferred \n's) gets no final line box
     in pre flow, leaving the editor a row short: a zero-width space
     reserves the last row */
  switch (deferred, List.rev(tokens)) {
  | ([_, ..._], _) => nodes @ deferred @ [Node.text("\xe2\x80\x8b")]
  | (_, [Whole(Secondary(s)), ..._])
      when reserve_trailing_row && Secondary.is_linebreak(s) =>
    nodes @ [Node.text("\xe2\x80\x8b")]
  | _ => nodes
  };
};

let view =
    (
      ~classes=?,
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
    ~measured,
    ~settings,
    ~shape_map,
    ~refractor_rows,
    ~font_metrics,
    ~term_data,
    ~reserve_trailing_row?,
    ~refine_sort?,
    ~buffer_ids,
    List.map(p => Measured.Whole(p), segment),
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
    mutable cv_flat: Obj.t, /* Measured.flat identity */
    mutable cv_final: bool,
    /* info_map and term_data identities at the last sort probe; a match
       skips that half of the probe. A tile's view reads two sorts. The
       parser's, from term_data, can move only for the program's top-level
       tiles (record_top_frame reads context; below, sorts follow the
       pieces), so a new term_data probes just cv_top: none in a module
       body, whose tiles take their sorts from their own member. The
       refined mold sort reads statics only for Drv molds (see
       view_chunked), so a new info_map probes just cv_drv. Every other
       tile's sorts are its own. */
    mutable cv_info: Obj.t,
    mutable cv_td: Obj.t,
    mutable cv_top: list(Tile.t),
    mutable cv_top_sorts: array(option(Sort.t)),
    mutable cv_drv: list((Id.t, Sort.t)), /* with its Drv mold sort */
    mutable cv_drv_sorts: array(Sort.t),
    /* whether the chunk held buffer pieces: only then can buffer_ids
       change it (new buffer text is new pieces, so a new c_flat) */
    mutable cv_buffered: bool,
    mutable cv_buffer: Obj.t, /* buffer_ids identity */
    mutable cv_fm: Obj.t,
    mutable cv_settings: Obj.t,
    mutable cv_node: Node.t,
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
          switch (List.filter(e => e.cv_seen >= renders^ - 16, es)) {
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
      switch (List.find_opt(e => e.cv_owner == owner, es)) {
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
      | Some(es) => List.filter(o => o.cv_owner != e.cv_owner, es)
      | None => []
      };
    Measured.IdTbl.replace(cache, anchor, [e, ...others]);
  };
};

/* the tiles a chunk's sort probe reads (see ChunkViews.entry): its
   top-level tiles, and its tiles with a Drv mold sort at any depth
   (of_delim consults term_data and refine_sort per tile; grout/secondary
   render from pieces alone) */
type probes = {
  top: ref(list(Tile.t)),
  drv: ref(list((Id.t, Sort.t))),
};

let probe_tile = (probes, ~top_level: bool, t: Tile.t) => {
  if (top_level) {
    probes.top := [t, ...probes.top^];
  };
  switch (Tile.mold(t).out) {
  | Drv(_) as s => probes.drv := [(t.id, s), ...probes.drv^]
  | _ => ()
  };
};

let rec probe_piece = (probes, ~top_level: bool, p: Piece.t) =>
  switch (p) {
  | Tile(t) =>
    probe_tile(probes, ~top_level, t);
    List.iter(List.iter(probe_piece(probes, ~top_level=false)), t.children);
  /* splice content renders through of_delim like any tile; it is its own
     frame, so its top level is probed as the chunk's is */
  | Splice(s) => List.iter(probe_piece(probes, ~top_level=true), s.content)
  | Grout(_)
  | Secondary(_)
  | Projector(_) => ()
  };

let probed = probes => (List.rev(probes.top^), List.rev(probes.drv^));

let chunk_probes = (seg: Segment.t): (list(Tile.t), list((Id.t, Sort.t))) => {
  let probes = {
    top: ref([]),
    drv: ref([]),
  };
  List.iter(probe_piece(probes, ~top_level=true), seg);
  probed(probes);
};

/* a chunk's probes from its tokens: whole pieces' subtrees, and its split
   tiles (their children render in other chunks). Its own level is the
   program's top level, unless the chunk is nested in a module body */
let token_probes =
    (~nested: bool, tokens: list(Measured.token))
    : (list(Tile.t), list((Id.t, Sort.t))) => {
  let probes = {
    top: ref([]),
    drv: ref([]),
  };
  List.iter(
    (tok: Measured.token) =>
      switch (tok) {
      | Whole(p) => probe_piece(probes, ~top_level=!nested, p)
      | Shard(t, _) => probe_tile(probes, ~top_level=!nested, t)
      },
    tokens,
  );
  probed(probes);
};

let token_ids = (tokens: list(Measured.token)): list(Id.t) =>
  List.concat_map(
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
  /* statics refine only Drv molds (Info.refine_sort_from_mold), and the
     probes below rely on it, so no caller can refine any other sort */
  let refine_sort = (id: Id.t, s: Sort.t): Sort.t =>
    switch (s) {
    | Drv(_) => refine_sort(id, s)
    | _ => s
    };
  let td_sorts = (tiles: list(Tile.t)) =>
    tiles
    |> List.map((t: Tile.t) =>
         Option.map(
           (d: TermData.data) => d.sort,
           Id.Map.find_opt(t.id, term_data),
         )
       )
    |> Array.of_list;
  let drv_sorts = (drv: list((Id.t, Sort.t))) =>
    drv |> List.map(((id, s)) => refine_sort(id, s)) |> Array.of_list;
  /* (^ticket(1018)) a chunk off screen is not laid out or painted until it
     comes near (content-visibility), standing in at its measured height: a
     big editor's first frame laid out every line of it */
  let skip_style = (ch: Measured.chunk) =>
    Attr.create(
      "style",
      Printf.sprintf(
        "content-visibility:auto;contain-intrinsic-block-size:auto %.2fpx",
        float_of_int(ch.c_height) *. font_metrics.row_height,
      ),
    );
  let render = (ch: Measured.chunk, final: bool): t =>
    span(
      ~attrs=[Attr.class_("code-chunk"), skip_style(ch)],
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
  List.init(n, i => i)
  |> List.map(i => {
       let ch = measured.chunks[i];
       let final = i == n - 1;
       let stable = (e: ChunkViews.entry) =>
         e.cv_flat === Obj.repr(ch.c_flat)
         && e.cv_final == final
         && (!e.cv_buffered || e.cv_buffer === Obj.repr(buffer_ids))
         && (
           e.cv_fm === Obj.repr(font_metrics)
           || (Obj.obj(e.cv_fm): FontMetrics.t) == font_metrics
         )
         && e.cv_settings === Obj.repr(settings);
       switch (ChunkViews.find(measured.owner, ch.c_anchor)) {
       | Some(e)
           when
             stable(e)
             && (
               e.cv_td === Obj.repr(term_data)
               || e.cv_top_sorts == td_sorts(e.cv_top)
             )
             && (
               e.cv_info === statics_ident
               || e.cv_drv_sorts == drv_sorts(e.cv_drv)
             ) =>
         e.cv_td = Obj.repr(term_data);
         e.cv_info = statics_ident;
         e.cv_node;
       | _ =>
         let (top, drv) = token_probes(~nested=ch.c_nested, ch.c_tokens);
         let node = render(ch, final);
         let e = {
           ChunkViews.cv_owner: measured.owner,
           cv_seen: ChunkViews.renders^,
           cv_flat: Obj.repr(ch.c_flat),
           cv_final: final,
           cv_info: statics_ident,
           cv_td: Obj.repr(term_data),
           cv_top: top,
           cv_top_sorts: td_sorts(top),
           cv_drv: drv,
           cv_drv_sorts: drv_sorts(drv),
           cv_buffered:
             buffer_ids != []
             && List.exists(
                  id => List.mem(id, buffer_ids),
                  token_ids(ch.c_tokens),
                ),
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
