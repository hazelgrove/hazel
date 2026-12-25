open Alcotest;
open Haz3lcore;
open Poly;
open Js_of_ocaml;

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

let records_agree = (name: string, a: MakeTerm.t, b: MakeTerm.t): unit => {
  check(bool, name ++ ":term", true, same(a.term, b.term));
  check(bool, name ++ ":terms", true, Id.Map.equal(same, a.terms, b.terms));
  check(
    bool,
    name ++ ":term_data",
    true,
    Id.Map.equal(same, a.term_data, b.term_data),
  );
  check(
    bool,
    name ++ ":projectors",
    true,
    Id.Map.equal(same, a.projectors, b.projectors),
  );
  check(
    bool,
    name ++ ":projector_list",
    true,
    same(a.projector_list, b.projector_list),
  );
};

/* Exercise the absolute lookups, not just the cached sizes. */
let layout_agrees = (name, expected: M.t, measured: M.t) => {
  check(
    int,
    name ++ " tiles",
    M.tile_count(expected),
    M.tile_count(measured),
  );
  check(
    int,
    name ++ " rows",
    M.total_rows(expected),
    M.total_rows(measured),
  );
  check(
    bool,
    name ++ " pieces",
    true,
    same(M.piece_rows(expected), M.piece_rows(measured)),
  );
  check(
    bool,
    name ++ " numbers",
    true,
    same(M.line_numbers(expected), M.line_numbers(measured)),
  );
  check(
    bool,
    name ++ " measured ids",
    true,
    Id.Map.equal((_, _) => true, expected.chunk_of_id, measured.chunk_of_id),
  );
  Id.Map.iteri(expected.chunk_of_id, ~f=(~key as id, ~data as _) =>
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

/* a vdom node as text: tags, then attributes and properties sorted, text
   quoted; [inner]: just its children */
let serializer: Js.Unsafe.any =
  Js.Unsafe.pure_js_expr(
    {js|(function (node, inner) {
  function ser(node) {
    switch (node.type) {
      case 'Thunk':
        return ser(node.fn(node.args));
      case 'VirtualText':
        return JSON.stringify(node.text);
      case 'VirtualNode':
        var props = node.properties || {};
        var attrs = props.attributes || {};
        var fields = Object.keys(attrs).sort().map(function (k) {
          return k + '=' + JSON.stringify(String(attrs[k]));
        });
        Object.keys(props).sort().forEach(function (k) {
          var v = props[k];
          if (typeof v === 'string' || typeof v === 'number' || typeof v === 'boolean')
            fields.push(k + ':' + JSON.stringify(String(v)));
        });
        Object.keys(props.style || {}).sort().forEach(function (k) {
          fields.push('style.' + k + '=' + props.style[k]);
        });
        return '<' + node.tagName + (fields.length ? ' ' + fields.join(' ') : '') + '>'
          + kids(node) + '</' + node.tagName + '>';
      default:
        return '<?' + node.type + '>';
    }
  }
  function kids(node) {
    return node.children.map(ser).join('');
  }
  return inner ? kids(node) : ser(node);
})|js},
  );

let serialize = (~inner, node: Virtual_dom.Vdom.Node.t): string =>
  Js.to_string(
    Js.Unsafe.fun_call(
      serializer,
      [|
        Js.Unsafe.inject(Virtual_dom.Vdom.Node.to_raw(node)),
        Js.Unsafe.inject(Js.bool(inner)),
      |],
    ),
  );

let settings = Web.Settings.Model.init;
let font_metrics = Web.FontMetrics.init;
let chunked_view =
    (~buffer_ids=[], ~shapes, ~rows, ~term_data, measured: M.t)
    : list(Virtual_dom.Vdom.Node.t) =>
  Code.view_chunked(
    ~measured,
    ~settings,
    ~shape_map=shapes,
    ~refractor_rows=rows,
    ~font_metrics,
    ~term_data,
    ~info_map=Id.Map.empty,
    ~buffer_ids,
  );

let whole_view =
    (~buffer_ids=[], ~shapes, ~rows, ~term_data, seg: Segment.t)
    : list(Virtual_dom.Vdom.Node.t) =>
  Code.view(
    ~measured=M.of_segment(seg, shapes, rows),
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
  check(
    int,
    name ++ ": a node per chunk",
    Array.length(measured.chunks),
    List.length(chunks),
  );
  List.iter(
    ~f=
      node =>
        if (!
              Stdlib.String.starts_with(
                ~prefix="<span class=\"code-chunk\">",
                serialize(~inner=false, node),
              )) {
          fail(name ++ ": a chunk is not one span.code-chunk");
        },
    chunks,
  );
  check(
    string,
    name ++ ": html",
    String.concat(~sep="", List.map(~f=serialize(~inner=false), whole)),
    String.concat(~sep="", List.map(~f=serialize(~inner=true), chunks)),
  );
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
  layout_agrees(name, M.of_segment(seg, shapes, rows), measured);
  let nodes =
    chunked_view(
      ~buffer_ids,
      ~shapes,
      ~rows,
      ~term_data=parsed.term_data,
      measured,
    );
  check_html(
    name,
    measured,
    whole_view(
      ~buffer_ids,
      ~shapes,
      ~rows,
      ~term_data=expected.term_data,
      seg,
    ),
    nodes,
  );
  nodes;
};
