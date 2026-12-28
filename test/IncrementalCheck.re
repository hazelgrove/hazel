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

/* The owner of an id must cover its row in a whole reading. A tile
   split between two chunks belongs to its last delimiter. */
let owner_agrees = (name, expected, measured: M.t, id, anchor) => {
  let covers = (anchor, row) => {
    let ch =
      switch (M.IdTbl.find_opt(measured.anchor_index, anchor)) {
      | Some(n) => measured.chunks[n]
      | None => fail(name ++ " missing chunk of " ++ Id.to_string(id))
      };
    if (!Id.equal(anchor, ch.c_anchor)
        || row < ch.c_start
        || row >= ch.c_start
        + ch.c_height) {
      failf(
        "%s: owner of %s covers %d rows from %d, expected row %d",
        name,
        Id.to_string(id),
        ch.c_height,
        ch.c_start,
        row,
      );
    };
  };
  switch (Id.Map.find(measured.split, id)) {
  | None =>
    let pos =
      Option.value_exn(M.find_opt_by_id(id, expected), ~message=name);
    covers(anchor, pos.origin.row);
  | Some((head, foot)) =>
    let parts =
      Option.value_exn(M.find_shards_by_id(id, expected), ~message=name);
    covers(head, snd(List.hd_exn(parts)).origin.row);
    covers(foot, snd(List.last_exn(parts)).origin.row);
    require(
      name ++ " split tile belongs to its foot",
      Id.equal(anchor, foot),
    );
  };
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
    List.equal(
      Id.equal,
      Id.Map.keys(Lazy.force(expected.chunk_of_id)),
      Id.Map.keys(Lazy.force(measured.chunk_of_id)),
    ),
  );
  Id.Map.iteri(
    Lazy.force(measured.chunk_of_id),
    ~f=(~key as id, ~data as anchor) => {
      owner_agrees(name, expected, measured, id, anchor);
      if (M.find_opt_by_id(id, expected) != M.find_opt_by_id(id, measured)
          || M.find_shards_by_id(id, expected)
          != M.find_shards_by_id(id, measured)) {
        fail(name ++ " position of " ++ Id.to_string(id));
      };
    },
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
  let bare =
    Virtual_dom.Vdom.(Node.span(~attrs=[Attr.class_("code-chunk")], []))
    |> Nodes.unsafe_convert_exn;
  let actual =
    List.concat_map(chunks, ~f=node =>
      switch (Nodes.unsafe_convert_exn(node)) {
      | Element(e) =>
        require(
          name ++ ": only the chunk class on the wrapper",
          same(
            Nodes.Element({
              ...e,
              children: [],
            }),
            bare,
          ),
        );
        e.children;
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
