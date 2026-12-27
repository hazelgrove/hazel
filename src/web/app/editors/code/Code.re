open Virtual_dom.Vdom;
open Node;
open Haz3lcore;
open Util;
open Util.WebUtil;
open Poly;

/* Helpers for rendering code text with holes and syntax highlighting */

/* Labels have no definition to go to; #3184 brings `ref` back for the members
   of a module, whose names it can find. */
let is_ref = (token: string, sort: Sort.t) =>
  !Poly.equal(sort, Pat)
  && !Poly.equal(sort, TPat)
  && !Poly.equal(sort, Label)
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
        | _ when Token.is_quoted_label(token) => Sort.class_of(Label)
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

let is_implicit_ctor_tile = (t: Tile.t): bool =>
  Id.is_implicit(t.id)
  && (
    switch (t.form) {
    | Form.Tok(tok) => Token.is_ctr(tok)
    | Form.Compound(_)
    | Form.TokInfix(_) => false
    }
  );

let is_implicit_quantifier_tile =
    (~show_implicit_poly: bool, ~after_implicit_ctor: bool, t: Tile.t): bool =>
  /* Its own id is the constructor's (ImplicitQuantification.is_implicit_typap) */
  t.form == Form.Compound(ApExpTyp)
  && after_implicit_ctor
  || Id.is_implicit(t.id)
  && (
    t.form == Form.Compound(TypFun)
    || show_implicit_poly
    && t.form == Form.Compound(Poly)
  );

let data_sort = (term_data, id) =>
  Option.map(~f=(d: TermData.data) => d.sort, Id.Map.find(term_data, id));

let view_tokens =
    (
      ~classes=no_classes,
      ~extras=no_extras,
      ~chunk=?,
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
      ~reserve_trailing_row=true,
      ~on_sort=(_, _, _, _) => (),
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

  let is_consistent = (sort: Sort.t, parsed: option(Sort.t)) =>
    switch (parsed) {
    | None => true
    | Some(actual) =>
      switch (sort, actual) {
      | (Any, _)
      | (_, Any) => true
      | (Rul, Exp) => true
      | (Exp, Rul) => true
      /* An expression is an item of a module. */
      | (Exp, Mod) => true
      /* All Drv(_) sub-sorts (Jdmt/Ctx/Prop/Exp) are treated as mutually
         consistent for highlighting purposes. term_data carries the sort
         the parser assigned (always the collapsed Drv(Exp) for these), so
         strict sort equality with the statics-refined sort would spuriously
         flag judgments/contexts/propositions as inconsistent. */
      | (Drv(_), _) => true
      /* Any other sort, a new one too, agrees with itself alone. */
      | _ => sort == actual
      }
    };

  let delimiters = (t: Piece.tile) => {
    let mold = Tile.mold(t).out;
    let sort = refine_sort(t.id, mold);
    let parsed = data_sort(term_data, t.id);
    on_sort(t.id, mold, sort, parsed);
    (i: int) => (
      {
        let token = Tile.token(t, i);
        /* A hole stands for code of any sort. */
        let is_hole =
          Token.is_explicit_hole(token) || Token.is_llm_hole(token);
        of_delim'((
          token,
          Tile.arity(t),
          sort,
          is_hole || is_consistent(sort, parsed),
          List.mem(buffer_ids, t.id, ~equal=Id.equal),
          Tile.is_complete(t),
          Piece.is_infix_delimiter_op_prefix(Tile(t)),
          font_metrics,
        ));
      }: t
    );
  };

  let of_secondary = (secondary: Secondary.t) =>
    switch (secondary.content) {
    | Whitespace(str) when String.equal(str, Token.linebreak) =>
      let indent =
        Measured.find_w(~chunk?, ~msg="Text", secondary, measured).last.col;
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
      let indent =
        Measured.find_pr(~chunk?, ~msg="Text", pr, measured).last.col;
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

  let rec of_tokens =
          (~in_implicit=false, tokens: list(Measured.token)): list(Node.t) => {
    /* fold_left processes pieces in document order so DeferredLinebreaks
       side effects match Measured.of_segment, while tracking whether the
       immediately preceding non-secondary piece was an implicit constructor
       tile (for dimming its inserted `@<...>` without mutating `Tile.id`). */
    let (_, rev_chunks) =
      List.fold_left(
        ~init=(false, []),
        ~f=
          ((after_implicit_ctor, acc), token: Measured.token) =>
            switch (token) {
            | Shard(t, i) =>
              let node = delimiters(t, i);
              if (i == Tile.r_shard(t)) {
                defer_rows(t);
              };
              (false, [[node], ...acc]);
            | Whole(Tile(t)) =>
              let of_delim = delimiters(t);
              let is_implicit =
                !in_implicit
                && is_implicit_quantifier_tile(
                     ~show_implicit_poly=
                       settings.core.show_implicit_quantifiers,
                     ~after_implicit_ctor,
                     t,
                   );
              /* fold_left (not Aba.join, which folds right-to-left) so DeferredLinebreaks
               * side effects fire in document order, matching Measured.of_segment */
              let nodes =
                Aba.fold_left(
                  i => [of_delim(i)],
                  (acc, seg, i) =>
                    acc
                    @ of_tokens(
                        ~in_implicit=in_implicit || is_implicit,
                        List.map(~f=p => Measured.Whole(p), seg),
                      )
                    @ [of_delim(i)],
                  Aba.mk(t.shards, t.children),
                );
              defer_rows(t);
              let clss =
                (is_implicit ? ["implicit-quantifier"] : []) @ classes(t.id);
              let piece_nodes =
                switch (clss, extras(t.id)) {
                | ([], None) => nodes
                | (clss, None) => [
                    span(~attrs=[Attr.classes(clss)], nodes),
                  ]
                | (clss, Some({ attrs, after })) => [
                    span(
                      ~attrs=[Attr.classes(clss), ...attrs],
                      nodes @ after,
                    ),
                  ]
                };
              (is_implicit_ctor_tile(t), [piece_nodes, ...acc]);
            | Whole(Grout(g)) => (false, [[of_grout(g)], ...acc])
            | Whole(Secondary(s)) => (
                after_implicit_ctor,
                [[of_secondary(s)], ...acc],
              )
            | Whole(Projector(pr)) => (
                false,
                [[of_projector(pr)], ...acc],
              )
            },
        tokens,
      );
    List.concat(List.rev(rev_chunks));
  };

  /* Trailing filler: a text layer ending in a linebreak gets no
     final line box from HTML, so an empty last line left the editor
     one row short (caret overhanging into the result area). The
     zero-width space forces the line box and is invisible (and
     harmless mid-line) otherwise. */
  let nodes = of_tokens(tokens);
  reserve_trailing_row ? nodes @ [Node.text("\xe2\x80\x8b")] : nodes;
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
    ~refine_sort?,
    ~buffer_ids,
    List.map(~f=p => Measured.Whole(p), segment),
  );

/* Chunks are whole lines. Keeping the same node lets the VDOM diff
   skip an unchanged block. Keep these nodes in the view, outside editor
   snapshots. The owner distinguishes independent views sharing ids. */
module ChunkViews = {
  type entry = {
    /* Measured.Incr reuses a flat only while the tokens, line ending,
       projector shapes and refractor rows are unchanged. */
    flat: Measured.flat,
    /* The two sorts read by delimiters, including separators inside
       modules. Their context can change even when their text does not. */
    sorts: list((Id.t, option(Sort.t))),
    refinements: list((Id.t, Sort.t, Sort.t)),
    mutable checked: ref(unit),
    mutable parsed: ref(unit),
    buffered: bool,
    mutable buffer: list(Id.t),
    font_metrics: FontMetrics.t,
    icons: bool,
    quantifiers: bool,
    bare_folds: bool,
    node: Node.t,
  };

  let cache: Swept.t((int, Id.t), entry) = Swept.mk();
  /* A reply can change sort refinements without changing the syntax.
     Remember the two inputs separately. Keep only one pair of maps,
     never a whole program per chunk. */
  let stamp = (~same, empty) => {
    let last = ref(empty);
    let token = ref(ref());
    data => {
      if (!same(last^, data)) {
        token := ref();
      };
      last := data;
      token^;
    };
  };
  let revision = stamp(~same=PageStatics.same, PageStatics.empty);
  /* Editing a token can change its term without changing any sort.
     Compare the persistent maps once, skipping shared subtrees, instead
     of searching the new map for every delimiter in every chunk. If a
     sort changed, the per-chunk reads still decide which nodes to draw. */
  let parsed =
    stamp(
      ~same=
        (a, b) =>
          phys_equal(a, b)
          || Id.Map.length(a) == Id.Map.length(b)
          && Sequence.is_empty(
               Id.Map.symmetric_diff(
                 a, b, ~data_equal=(x: TermData.data, y: TermData.data) =>
                 Sort.equal(x.sort, y.sort)
               ),
             ),
      TermData.empty,
    );
};

/* Resolve buffered ids through Measured instead of walking the program a
   second time. A split tile contributes delimiters at both ends. */
let buffer_chunks = (measured: Measured.t, ids) =>
  List.fold(ids, ~init=Id.Set.empty, ~f=(anchors, id) =>
    switch (Id.Map.find(measured.split, id)) {
    | Some((head, foot)) => Id.Set.add(Id.Set.add(anchors, head), foot)
    | None =>
      switch (Id.Map.find(Lazy.force(measured.chunk_of_id), id)) {
      | Some(anchor) => Id.Set.add(anchors, anchor)
      | None => anchors
      }
    }
  );

let view_chunked =
    (
      ~owner: option(int),
      ~measured: Measured.t,
      ~settings: Settings.Model.t,
      ~shape_map: ProjectorCore.Shape.Map.t,
      ~refractor_rows: Id.Map.t(_),
      ~font_metrics: FontMetrics.t,
      ~term_data: TermData.t,
      ~info_map: PageStatics.t,
      ~buffer_ids: list(Id.t),
    )
    : list(Node.t) => {
  let cache = ChunkViews.cache;
  let active =
    Option.map(
      owner,
      ~f=id => {
        Swept.next_view(cache);
        (id, ChunkViews.revision(info_map), ChunkViews.parsed(term_data));
      },
    );
  let refine_sort = (id, mold_out) =>
    PageStatics.refine_sort(~info_map, ~id, mold_out);
  let n = Array.length(measured.chunks);
  let buffer = lazy(buffer_chunks(measured, buffer_ids));
  let bare_folds = Id.Map.is_empty(shape_map);
  let icons = settings.secondary_icons;
  let quantifiers = settings.core.show_implicit_quantifiers;
  let buffered = (ch: Measured.chunk) =>
    !List.is_empty(buffer_ids)
    && Id.Set.mem(Lazy.force(buffer), ch.c_anchor);
  /* Record exactly the sort reads made in this chunk, including the
     separators of a nested module. */
  let render = (~on_sort=?, ch: Measured.chunk, final: bool) => {
    let children =
      view_tokens(
        ~chunk=ch,
        ~on_sort?,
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
      );
    span(~attrs=[Attr.class_("code-chunk")], children);
  };
  List.init(
    n,
    ~f=i => {
      let ch = measured.chunks[i];
      let final = i == n - 1;
      switch (active) {
      | None => render(ch, final)
      | Some((owner, revision, parsed)) =>
        let key = (owner, ch.c_anchor);
        let valid = (e: ChunkViews.entry) => {
          let same_data = phys_equal(e.parsed, parsed);
          phys_equal(e.flat, ch.c_flat)
          && phys_equal(e.font_metrics, font_metrics)
          && e.icons == icons
          && e.quantifiers == quantifiers
          && e.bare_folds == bare_folds
          && (
            phys_equal(e.buffer, buffer_ids) || !e.buffered && !buffered(ch)
          )
          && (
            phys_equal(e.checked, revision)
            || List.for_all(e.refinements, ~f=((id, mold, s)) =>
                 refine_sort(id, mold) == s
               )
          )
          && (
            same_data
            || List.for_all(e.sorts, ~f=((id, d)) =>
                 data_sort(term_data, id) == d
               )
          );
        };
        switch (Swept.find_opt(cache, key)) {
        | Some(e) when valid(e) =>
          e.checked = revision;
          e.parsed = parsed;
          e.buffer = buffer_ids;
          e.node;
        | None
        | Some(_) =>
          let sorts = ref([]);
          let refinements = ref([]);
          let on_sort = (id, mold, sort, parsed) => {
            sorts := [(id, parsed), ...sorts^];
            if (Language.Info.sort_needs_statics(mold)) {
              refinements := [(id, mold, sort), ...refinements^];
            };
          };
          let node = render(~on_sort, ch, final);
          Swept.replace(
            cache,
            key,
            {
              flat: ch.c_flat,
              sorts: sorts^,
              refinements: refinements^,
              checked: revision,
              parsed,
              buffered: buffered(ch),
              buffer: buffer_ids,
              font_metrics,
              icons,
              quantifiers,
              bare_folds,
              node,
            },
          );
          node;
        };
      };
    },
  );
};
