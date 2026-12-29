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

   It runs from after_display without reading layout: widths and heights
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

let read_size = (el: Js.t(Dom_html.element)): (float, float) => {
  let rect = Util.AfterLayout.bounds(el);
  (Js.to_float(rect##.width), Js.to_float(rect##.height));
};

/* the container's displays, and those whose size isn't known yet */
let items_of_container =
    (container: Js.t(Dom_html.element))
    : (list(item), list(Js.t(Dom_html.element))) => {
  let nodes = Util.JsUtil.by_class(container, "offside-wrapper");
  let items = ref([]);
  let unknown = ref([]);
  for (i in 0 to nodes##.length - 1) {
    switch (Js.Opt.to_option(nodes##item(i))) {
    | Some(el) =>
      let attr = (a: string): option(int) =>
        Js.Opt.case(
          el##getAttribute(Js.string(a)),
          () => None,
          s => int_of_string_opt(Js.to_string(s)),
        );
      switch (attr("data-row"), attr("data-ocol"), display(el).size) {
      | (Some(row), Some(origin_col), Measured(w_px, h_px)) =>
        items :=
          [
            {
              row,
              origin_col,
              el,
              w_px,
              h_px,
            },
            ...items^,
          ]
      | (Some(_), Some(_), Unwatched | Waiting) =>
        unknown := [el, ...unknown^]
      | (None, _, _)
      | (_, None, _) => ()
      };
    | None => ()
    };
  };
  (
    List.sort(
      ~compare=
        (a: item, b: item) =>
          a.row == b.row
            ? compare(a.origin_col, b.origin_col) : compare(a.row, b.row),
      items^,
    ),
    unknown^,
  );
};

/* each display's place, as a left in px */
let solve =
    (~font_metrics: FontMetrics.t, container, items: list(item))
    : list((Js.t(Dom_html.element), string)) => {
  let placed = ref([]);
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
          placed := [(it.el, sprintf("%.1fpx", left_px)), ...placed^];
          occupied := [(last_row, x^, x^ + w_cols), ...occupied^];
        },
      items,
    );
  };
  placed^;
};

let place = ((el: Js.t(Dom_html.element), left: string)): unit => {
  let left = Js.string(left);
  /* JS strings: `phys_equal` is JS's strict equality, which compares
     primitive strings by value */
  if (!phys_equal(el##.style##.left, left)) {
    el##.style##.left := left;
  };
};

let metrics = ref(FontMetrics.init);

/* Visits every container's displays in document order (an editor nested
   in a drawer comes after, and has the last word on its own); returns the
   displays whose size isn't known yet, whose containers it skips */
let place_all = (place): list(Js.t(Dom_html.element)) => {
  let containers =
    Dom_html.document##getElementsByClassName(Js.string("code-container"));
  let unknown = ref([]);
  for (i in 0 to containers##.length - 1) {
    Js.Opt.iter(containers##item(i), c =>
      switch (items_of_container(c)) {
      | (items, []) =>
        List.iter(~f=place, solve(~font_metrics=metrics^, c, items))
      | (_, [_, ..._] as els) => unknown := els @ unknown^
      }
    );
  };
  unknown^;
};

/* One list for releasing subscriptions, including the displays still
   waiting for their first measurement. Lookups during placement use the
   per-element cells above. */
let watched: ref(list(Js.t(Dom_html.element))) = ref([]);

let measure = els =>
  switch (els) {
  | [] => (() => ())
  | [_, ..._] =>
    List.iter(els, ~f=el =>
      if (Util.JsUtil.connected(el)) {
        let (w, h) = read_size(el);
        display(el).size = Measured(w, h);
      }
    );
    ignore(place_all(((el, left)) => display(el).next_left = Some(left)));
    (
      () =>
        List.iter(
          watched^,
          ~f=el => {
            let d = display(el);
            Option.iter(
              d.next_left,
              ~f=left => {
                d.next_left = None;
                place((el, left));
              },
            );
          },
        )
    );
  };
let watcher = Util.AfterLayout.watcher(Place, measure);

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

/* Watchers read first. Only the displays that received no report
   (including 0×0 ones) still need measuring in the scheduled read. */
let measure_new =
  Util.AfterLayout.prepare(
    Place,
    () => {
      release_detached();
      List.filter(watched^, ~f=el =>
        switch (display(el).size) {
        | Waiting => true
        | Unwatched
        | Measured(_) => false
        }
      )
      |> measure;
    },
  );

let update = (~font_metrics: FontMetrics.t): unit => {
  metrics := font_metrics;
  release_detached();
  if (Dom_html.document##getElementsByClassName(Js.string("offside-wrapper"))##.length
      > 0) {
    List.iter(place_all(place), ~f=el =>
      switch (display(el).size) {
      | Waiting
      | Measured(_) => ()
      | Unwatched =>
        display(el).size = Waiting;
        watched := [el, ...watched^];
        Util.AfterLayout.watch(watcher, el);
        measure_new();
      }
    );
  };
};
