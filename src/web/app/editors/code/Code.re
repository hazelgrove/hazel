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

/* Keep one rendered span on a live measured line. A neighbouring edit
   can change its colours without changing any of its pieces. Record
   exactly the sort questions the token renderer asked. */
[@deriving eq]
type context = {
  font: FontMetrics.t,
  icons: bool,
  implicit: bool,
  bare_folds: bool,
  buffer: list(Id.t),
  inside: bool,
  follows: bool,
};
type rendered = {
  context,
  colours: list((Id.t, Sort.t, (Sort.t, bool))),
  after: bool,
  nodes: list(Node.t),
};
let drawn: PhysMemo.t(Measured.line, ref(option(rendered))) =
  PhysMemo.create();

let view =
    (
      ~on_line=?,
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
      ~buffer_ids: list(Id.t),
      segment: Segment.t,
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

  let reuse =
    phys_equal(classes, no_classes)
    && phys_equal(extras, no_extras)
    && Measured.for_display(measured, shape_map, refractor_rows);
  let colours = ref([]);
  let buffer_on = Measured.by_line(measured, buffer_ids);

  let is_consistent = (sort: Sort.t, id) =>
    switch (Id.Map.find(term_data, id)) {
    | None => true
    | Some(data) =>
      switch (sort, data.sort) {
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
      | _ => sort == data.sort
      }
    };

  let colour = (id, out) => {
    let sort = refine_sort(id, out);
    (sort, is_consistent(sort, id));
  };
  let of_delim = (t: Piece.tile, i: int): t => {
    let out = Tile.mold(t).out;
    let (sort, ok) as observed = colour(t.id, out);
    if (reuse && i == List.hd_exn(t.shards)) {
      colours := [(t.id, out, observed), ...colours^];
    };
    let token = Tile.token(t, i);
    /* A hole stands for code of any sort. */
    let is_hole = Token.is_explicit_hole(token) || Token.is_llm_hole(token);
    of_delim'((
      token,
      Tile.arity(t),
      sort,
      is_hole || ok,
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

  let rec of_segment = (~in_implicit=false, seg: Segment.t): list(Node.t) => {
    let step = ((after_implicit_ctor, acc), piece) =>
      switch (piece) {
      | Piece.Tile(t) =>
        let is_implicit =
          !in_implicit
          && is_implicit_quantifier_tile(
               ~show_implicit_poly=settings.core.show_implicit_quantifiers,
               ~after_implicit_ctor,
               t,
             );
        /* fold_left (not Aba.join, which folds right-to-left) so DeferredLinebreaks
         * side effects fire in document order, matching Measured.of_segment */
        let nodes =
          Aba.fold_left(
            i => [of_delim(t, i)],
            (acc, seg, i) =>
              acc
              @ of_segment(~in_implicit=in_implicit || is_implicit, seg)
              @ [of_delim(t, i)],
            Aba.mk(t.shards, t.children),
          );
        let _ =
          switch (Id.Map.find(refractor_rows, t.id)) {
          | Some(n) =>
            DeferredLinebreaks.update(n) |> ignore;
            ();
          | None => ()
          };
        let clss =
          (is_implicit ? ["implicit-quantifier"] : []) @ classes(t.id);
        let piece_nodes =
          switch (clss, extras(t.id)) {
          | ([], None) => nodes
          | (clss, None) => [span(~attrs=[Attr.classes(clss)], nodes)]
          | (clss, Some({ attrs, after })) => [
              span(~attrs=[Attr.classes(clss), ...attrs], nodes @ after),
            ]
          };
        (is_implicit_ctor_tile(t), [piece_nodes, ...acc]);
      | Grout(g) => (false, [[of_grout(g)], ...acc])
      | Secondary(s) => (after_implicit_ctor, [[of_secondary(s)], ...acc])
      | Projector(pr) => (false, [[of_projector(pr)], ...acc])
      };
    /* A line starts and ends with no deferred rows. Whitespace can
       carry the implicit constructor flag across its ends. */
    let describe_line = (line, context) => {
      let follows = context.follows;
      colours := [];
      let pieces = Measured.pieces(line);
      let (after, rev) =
        List.fold_left(pieces, ~init=(follows, []), ~f=step);
      let key = Piece.id(List.hd_exn(pieces)) |> Id.to_string;
      /* Each measured run ends in a real newline, the first group
         in rev. Keep that break outside the box so it still breaks
         the surrounding text. A multi-row run needs inline layout
         throughout, and a blank line needs no box. */
      let (attrs, body, ending) =
        switch (rev) {
        | [ending, ...[_, ..._] as body]
            when Measured.line_height(line) == 1 => (
            [Attr.classes(["code-chunk", "single-row"])],
            body,
            ending,
          )
        | []
        | [_, ..._] => ([Attr.class_("code-chunk")], rev, [])
        };
      let node = span(~key, ~attrs, List.concat(List.rev(body)));
      {
        context,
        colours: colours^,
        after,
        nodes: [node, ...ending],
      };
    };
    let render = (line, follows) => {
      let context = {
        font: font_metrics,
        icons: settings.secondary_icons,
        implicit: settings.core.show_implicit_quantifiers,
        bare_folds:
          Measured.has_projector(line) && Id.Map.is_empty(shape_map),
        buffer: buffer_on(line),
        inside: in_implicit,
        follows,
      };
      let slot =
        PhysMemo.find_or_add(drawn, line, ~compute=() =>
          ref(None: option(rendered))
        );
      let result =
        switch (slot^) {
        | Some(r)
            when
              equal_context(r.context, context)
              && List.for_all(r.colours, ~f=((id, out, old)) =>
                   colour(id, out) == old
                 ) => r
        | _ =>
          let r = describe_line(line, context);
          slot := Some(r);
          r;
        };
      Option.iter(on_line, ~f=f => f(line, List.hd_exn(result.nodes)));
      result;
    };
    let rec draw = (fresh, (after, acc) as state, rest) =>
      switch (rest) {
      | [] => acc
      | [p, ...tail] =>
        switch (fresh && reuse ? Measured.line_at(rest, measured) : None) {
        | Some((line, tail)) => lines(acc, [], render(line, after), tail)
        | None => draw(Piece.is_linebreak(p), step(state, p), tail)
        }
      }
    and lines = (acc, rev, r, rest) => {
      let rev = [r.nodes, ...rev];
      switch (Measured.line_at(rest, measured)) {
      | Some((line, tail)) => lines(acc, rev, render(line, r.after), tail)
      | None =>
        let nodes = SharedNodes.text(List.rev(rev));
        draw(false, (r.after, [nodes, ...acc]), rest);
      };
    };
    let rev_chunks = draw(false, (false, []), seg);
    List.concat(List.rev(rev_chunks));
  };

  /* Trailing filler: a text layer ending in a linebreak gets no
     final line box from HTML, so an empty last line left the editor
     one row short (caret overhanging into the result area). The
     zero-width space forces the line box and is invisible (and
     harmless mid-line) otherwise. */
  of_segment(segment) @ [Node.text("\xe2\x80\x8b")];
};
