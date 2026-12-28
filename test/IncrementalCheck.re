open Alcotest;
open Haz3lcore;
open Poly;
module Nodes = Virtual_dom_test_helpers.Node_helpers;

module M = Measured;
module Code = Web.Code;

/* The two un-memoized entry points are the reference, including the
   annotation ids. MakeTerm.go itself now goes through the program memo. */
let whole = (~root, ~masks=?, seg) =>
  Sort.equal(root, Sort.Mod)
    ? MakeTerm.go_mod_root_impl(~masks?, seg)
    : MakeTerm.go_impl(~masks?, seg);

/* each field structurally; [compare], unlike [==], skips what the records
   share (a level's segment, in every one of its terms' term_data) */
let same = (x, y) => compare(x, y) == 0;

/* Keep long successful runs out of Alcotest's assertion log. */
let require = (what, holds) =>
  if (!holds) {
    fail(what);
  };
let records_agree = (name: string, a: MakeTerm.t, b: MakeTerm.t): unit => {
  require(name ++ ": term", same(a.term, b.term));
  require(name ++ ": terms", Id.Map.equal(same, a.terms, b.terms));
  require(
    name ++ ": term_data",
    Id.Map.equal(same, a.term_data, b.term_data),
  );
  require(
    name ++ ": projectors",
    Id.Map.equal(same, a.projectors, b.projectors),
  );
  require(
    name ++ ": projector_list",
    same(a.projector_list, b.projector_list),
  );
};

/* Exercise the absolute lookups, not just the cached sizes. */
let layout_agrees = (name, expected: M.t, measured: M.t) => {
  require(
    name ++ " tiles",
    M.tile_count(expected) == M.tile_count(measured),
  );
  require(
    name ++ " rows",
    M.total_rows(expected) == M.total_rows(measured),
  );
  require(
    name ++ " pieces",
    same(M.piece_rows(expected), M.piece_rows(measured)),
  );
  require(
    name ++ " numbers",
    same(M.line_numbers(expected), M.line_numbers(measured)),
  );
  require(
    name ++ " measured ids",
    Id.Map.equal(
      (_, _) => true,
      Lazy.force(expected.chunk_of_id),
      Lazy.force(measured.chunk_of_id),
    ),
  );
  Id.Map.iteri(Lazy.force(expected.chunk_of_id), ~f=(~key as id, ~data as _) =>
    if (M.find_opt_by_id(id, expected) != M.find_opt_by_id(id, measured)
        || M.find_shards_by_id(id, expected)
        != M.find_shards_by_id(id, measured)) {
      fail(name ++ " position of " ++ Id.to_string(id));
    }
  );
  for (row in 0 to M.total_rows(expected) - 1) {
    if (M.row_shape(row, expected) != M.row_shape(row, measured)) {
      fail(name ++ " row " ++ string_of_int(row));
    };
  };
};

let settings = Web.Settings.Model.init;
let font_metrics = Web.FontMetrics.init;
let chunked_view =
    (
      ~owner=Some(0),
      ~settings=settings,
      ~info_map=Id.Map.empty,
      ~font_metrics=font_metrics,
      ~buffer_ids=[],
      ~shapes,
      ~rows,
      ~term_data,
      measured: M.t,
    )
    : list(Virtual_dom.Vdom.Node.t) =>
  Code.view_chunked(
    ~owner,
    ~measured,
    ~settings,
    ~shape_map=shapes,
    ~refractor_rows=rows,
    ~font_metrics,
    ~term_data,
    ~info_map=PageStatics.local(info_map),
    ~buffer_ids,
  );

let whole_view =
    (
      ~settings=settings,
      ~info_map=Id.Map.empty,
      ~font_metrics=font_metrics,
      ~buffer_ids=[],
      ~shapes,
      ~rows,
      ~term_data,
      seg: Segment.t,
    )
    : list(Virtual_dom.Vdom.Node.t) =>
  Code.view(
    ~measured=M.of_segment(seg, shapes, rows),
    ~refine_sort=
      (id, mold) =>
        Language.Info.refine_sort_from_mold(~info_map, ~id, mold),
    ~settings,
    ~shape_map=shapes,
    ~refractor_rows=rows,
    ~font_metrics,
    ~term_data,
    ~buffer_ids,
    seg,
  );

/* the chunked nodes: one span.code-chunk per chunk, whose contents in
   order serialize to the whole view */
let check_html =
    (
      name: string,
      measured: M.t,
      whole: list(Virtual_dom.Vdom.Node.t),
      chunks: list(Virtual_dom.Vdom.Node.t),
    ) => {
  require(
    name ++ ": a node per chunk",
    Array.length(measured.chunks) == List.length(chunks),
  );
  /* Compare text, tags, classes, properties and styles. Strip exactly
     the chunk wrappers, keeping whitespace and line breaks verbatim. */
  let actual =
    List.concat_map(chunks, ~f=node =>
      switch (Nodes.unsafe_convert_exn(node)) {
      | Element(e) as wrapper
          when
            Nodes.is_tag(~tag="span", wrapper)
            && Nodes.has_class(~cls="code-chunk", wrapper) =>
        e.children
      | _ => fail(name ++ ": a chunk is not one span.code-chunk")
      }
    );
  let expected = List.map(whole, ~f=Nodes.unsafe_convert_exn);
  let node =
    testable((fmt, n) => Fmt.string(fmt, Nodes.to_string_html(n)), same);
  if (!same(expected, actual)) {
    check(list(node), name ++ ": html", expected, actual);
  };
};

let check_drawn =
    (
      ~settings=settings,
      ~info_map=Id.Map.empty,
      ~font_metrics=font_metrics,
      ~shapes,
      ~rows,
      ~buffer_ids,
      ~term_data,
      name,
      seg,
      measured,
    ) => {
  let cold = !Lazy.is_val(measured.M.chunk_of_id);
  let nodes =
    chunked_view(
      ~settings,
      ~info_map,
      ~font_metrics,
      ~buffer_ids,
      ~shapes,
      ~rows,
      ~term_data,
      measured,
    );
  if (cold && List.is_empty(buffer_ids)) {
    require(
      name ++ " draws by row without an id index",
      !Lazy.is_val(measured.chunk_of_id),
    );
  };
  layout_agrees(name, M.of_segment(seg, shapes, rows), measured);
  check_html(
    name,
    measured,
    whole_view(
      ~settings,
      ~info_map,
      ~font_metrics,
      ~buffer_ids,
      ~shapes,
      ~rows,
      ~term_data,
      seg,
    ),
    nodes,
  );
  nodes;
};

/* Warm the actual program memos, then check against a whole read and
   draw on the very same pieces. A previous version supplies only a hint. */
let check_program =
    (
      ~root,
      ~previous=?,
      ~shapes=Id.Map.empty,
      ~rows=Id.Map.empty,
      ~buffer_ids=[],
      name,
      seg,
    ) => {
  let parsed =
    MakeTerm.program(
      ~root,
      ~previous=?Option.map(previous, ~f=((p, _, _)) => p),
      seg,
    );
  let expected = whole(~root, seg);
  records_agree(name, expected, parsed);
  let measured = M.program(~root, ~previous?, seg, shapes, rows);
  check_drawn(
    ~shapes,
    ~rows,
    ~buffer_ids,
    ~term_data=parsed.term_data,
    name,
    seg,
    measured,
  );
};
