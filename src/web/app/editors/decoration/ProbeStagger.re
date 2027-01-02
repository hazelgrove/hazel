open Js_of_ocaml;
open Haz3lcore;
open Util;
open Virtual_dom.Vdom;

/* Offside staggering, top-down greedy: an offside display spanning K rows
   (a card fan, a tall rich view) must clear (a) the end of every code line
   it spans — not just its own — and (b) any overlapping display owned by
   rows above. Rows above have priority; displays below re-solve against
   the result. A single pass terminates because displays only ever move
   right.

   It runs once after layout. Widths and heights
   come from the rendered DOM, read once a display first shows and again
   when AfterLayout's observer reports its size changed, and positions are
   patched before paint. The pass is solved PER code container, each
   against its own line ends — CodeWithStatics writes them onto the
   container as `data-row-ends` (via `row_ends_attr`) from that editor's
   Measured, so multi-cell views (exercises, derivations, instructor
   tutorials) never read another cell's rows or collide across cells. The
   base render position (ProjectorView.offside_base) is reproduced as the
   single-row floor, so nothing moves unless staggering demands it. */

let stack_gap = 2;

let row_ends_attr_name = "data-row-ends";

/* Dense per-row line ends ("max_col,max_col,..." indexed by row; absent
   rows read as 0), attached to a code container for `update`. */
let row_ends_attr = (measured: Measured.t): Attr.t => {
  let rows = measured.rows;
  let n =
    switch (IntMap.max_binding_opt(rows)) {
    | Some((r, _)) => r + 1
    | None => 0
    };
  List.init(n, ~f=r =>
    switch (IntMap.find_opt(r, rows)) {
    | Some(row) => string_of_int(Measured.Rows.(row.max_col))
    | None => "0"
    }
  )
  |> String.concat(~sep=",")
  |> Attr.create(row_ends_attr_name);
};

let parse_row_ends = (s: Js.t(Js.js_string)): array(int) =>
  Js.to_string(s)
  |> String.split(~on=',')
  |> List.map(~f=s => Option.value(int_of_string_opt(s), ~default=0))
  |> Array.of_list;

/* The row ends belong to this editor. Reuse the parse while the attribute
   is unchanged and let PhysMemo release it with the container. */
let parsed = Util.PhysMemo.create();
let row_ends_of_container = (el: Js.t(Dom_html.element)): array(int) =>
  Js.Opt.case(
    el##getAttribute(Js.string(row_ends_attr_name)),
    () => [||],
    s => {
      let previous =
        Util.PhysMemo.find_or_add(parsed, el, ~compute=() => ref(None));
      switch (previous^) {
      | Some((attr, ends)) when Js.equals(attr, s) => ends
      | Some(_)
      | None =>
        let ends = parse_row_ends(s);
        previous := Some((s, ends));
        ends;
      };
    },
  );

type item = {
  row: int,
  origin_col: int,
  el: Js.t(Dom_html.element),
  w_px: float,
  h_px: float,
};

/* Watching begins before the first size report. A display may disappear
   between the two, or have a zero border box and get no initial report. */
type size =
  | Unwatched
  | Waiting
  | Measured(float, float);

type display = {
  mutable size,
  mutable next_left: option(string),
};
let displays = Util.PhysMemo.create();
let display = (el: Js.t(Dom_html.element)): display =>
  Util.PhysMemo.find_or_add(displays, el, ~compute=() =>
    {
      size: Unwatched,
      next_left: None,
    }
  );

/* ScrollWidth reads before we write. The wrapper is absolutely positioned
   with an inline pixel offset (ProjectorView.offside_wrapper), so this
   difference translates its measured edge to the position we just solved. */
let pending_shift = (el: Js.t(Dom_html.element)): float =>
  switch (display(el).next_left) {
  | Some(left) =>
    Js.to_float(Js.parseFloat(Js.string(left)))
    -. Js.to_float(Js.parseFloat(el##.style##.left))
  | None => 0.
  };

/* A first report can be absent for a 0 by 0 box. Measure it here as
   well as the boxes whose size the observer has invalidated. */
let size = el => {
  let d = display(el);
  switch (d.size) {
  /* An element mounted after registration has no observer yet. Do not
     mark it measured, or the next render would skip its subscription. */
  | Unwatched => None
  | Measured(w, h) => Some((w, h))
  | Waiting =>
    let rect = Util.AfterLayout.bounds(el);
    let w = Js.to_float(rect##.width);
    let h = Js.to_float(rect##.height);
    d.size = Measured(w, h);
    Some((w, h));
  };
};

let items_of_container = container => {
  let nodes = Util.JsUtil.by_class(container, "offside-wrapper");
  List.init(nodes##.length, ~f=i => Js.Opt.to_option(nodes##item(i)))
  |> List.filter_opt
  |> List.filter_map(~f=el => {
       let attr = a =>
         Js.Opt.to_option(el##getAttribute(Js.string(a)))
         |> Option.bind(~f=s => int_of_string_opt(Js.to_string(s)));
       open Util.OptUtil.Syntax;
       let* row = attr("data-row");
       let* origin_col = attr("data-ocol");
       let+ (w_px, h_px) = size(el);
       {
         row,
         origin_col,
         el,
         w_px,
         h_px,
       };
     })
  |> List.sort(~compare=(a: item, b: item) =>
       a.row == b.row
         ? compare(a.origin_col, b.origin_col) : compare(a.row, b.row)
     );
};

/* each display's place, as a left in px */
let solve = (~font_metrics: FontMetrics.t, container) => {
  let items = items_of_container(container);
  if (!List.is_empty(items)) {
    let row_ends = row_ends_of_container(container);
    let row_end = (r: int): int =>
      r >= 0 && r < Array.length(row_ends) ? row_ends[r] : 0;
    /* (last row, left col, right col) of displays that still reach this row */
    let occupied: ref(list((int, int, int))) = ref([]);
    List.iter(
      ~f=
        (it: item) => {
          let rows_spanned =
            max(
              1,
              int_of_float(
                Float.round_up(it.h_px /. font_metrics.row_height -. 0.2),
              ),
            );
          let last_row = it.row + rows_spanned - 1;
          let floor_col = ref(0);
          for (r in it.row to last_row) {
            floor_col :=
              max(floor_col^, row_end(r) + ProjectorView.offside_offset);
          };
          let w_cols =
            int_of_float(Float.round_up(it.w_px /. font_metrics.col_width));
          /* first-fit: slide into the leftmost gap at or after the floor —
             a display can sit BEFORE one from a row above when the overhang
             above leaves room (no unnecessary staggering) */
          /* We visit the rows in order. Once a display ends above this
             row it cannot constrain any of the rows to come. */
          occupied :=
            List.filter(occupied^, ~f=((last, _, _)) => last >= it.row);
          let blockers =
            occupied^
            |> List.map(~f=((_, l, r)) => (l, r))
            |> List.sort(~compare=((l1, _), (l2, _)) => compare(l1, l2));
          let x = ref(floor_col^);
          List.iter(
            ~f=
              ((l, r)) =>
                if (x^ + w_cols + stack_gap <= l) {
                  (); /* fits entirely before this blocker */
                } else if (x^ < r + stack_gap) {
                  x := r + stack_gap;
                },
            blockers,
          );
          let left_px =
            font_metrics.col_width *. float_of_int(x^ - it.origin_col);
          display(it.el).next_left = Some(sprintf("%.1fpx", left_px));
          occupied := [(last_row, x^, x^ + w_cols), ...occupied^];
        },
      items,
    );
  };
};

let metrics = ref(FontMetrics.init);
let watched: ref(list(Js.t(Dom_html.element))) = ref([]);

/* The last container to place a nested display is its own. ScrollWidth
   can use that position before either client writes. */
let arrange = () => {
  let containers =
    Dom_html.document##getElementsByClassName(Js.string("code-container"));
  for (i in 0 to containers##.length - 1) {
    Js.Opt.iter(containers##item(i), solve(~font_metrics=metrics^));
  };
  let reserve = ScrollWidth.fit_code_boxes(~shift=pending_shift);
  () => {
    List.iter(
      watched^,
      ~f=el => {
        let d = display(el);
        Option.iter(
          d.next_left,
          ~f=left => {
            d.next_left = None;
            let left = Js.string(left);
            if (!Js.equals(el##.style##.left, left)) {
              el##.style##.left := left;
            };
          },
        );
      },
    );
    reserve();
  };
};

/* Size notifications precede the render request in the same batch.
   On a resize alone the observer supplies the request too. */
let requested = ref(false);
let watcher =
  Util.AfterLayout.watcher(
    Place,
    els => {
      List.iter(els, ~f=el => display(el).size = Waiting);
      requested^ ? () => () : arrange();
    },
  );

let release_detached = () =>
  if (!List.for_all(watched^, ~f=Util.JsUtil.connected)) {
    watched :=
      List.filter(watched^, ~f=el =>
        if (Util.JsUtil.connected(el)) {
          true;
        } else {
          Util.AfterLayout.unwatch(watcher, el);
          let d = display(el);
          d.size = Unwatched;
          d.next_left = None;
          false;
        }
      );
  };

let request =
  Util.AfterLayout.prepare(
    Place,
    () => {
      requested := false;
      release_detached();
      arrange();
    },
  );

/* Release the reservation once after the last display leaves, then
   skip placement on idle pages. Even that release can get superseded by
   a new render before paint, so it uses the same placement request. */
let had_displays = ref(false);
let update = (~font_metrics: FontMetrics.t): unit => {
  metrics := font_metrics;
  release_detached();
  let nodes =
    Dom_html.document##getElementsByClassName(Js.string("offside-wrapper"));
  let visible =
    nodes##.length > 0
    ||
    Dom_html.document##getElementsByClassName(Js.string("below-wrapper"))##.length
    > 0;
  if (visible || had_displays^) {
    for (i in 0 to nodes##.length - 1) {
      Js.Opt.iter(nodes##item(i), el =>
        switch (display(el).size) {
        | Measured(_)
        | Waiting => ()
        | Unwatched =>
          display(el).size = Waiting;
          watched := [el, ...watched^];
          Util.AfterLayout.watch(watcher, el);
        }
      );
    };
    requested := true;
    request();
  };
  had_displays := visible;
};
