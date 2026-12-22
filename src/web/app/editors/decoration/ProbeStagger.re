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

   Runs in after_display (precedent: RefractorShift/ScrollWidth): widths
   and heights come from the rendered DOM and positions are patched
   imperatively before paint. The pass is solved PER code container, each
   against its own line ends — CodeWithStatics writes them onto the
   container as `data-row-ends` (via `row_ends_attr`) from that editor's
   Measured, so multi-cell views (exercises, derivations, instructor
   tutorials) never read another cell's rows or collide across cells. The
   base render position (ProjectorView.offside_base) is reproduced as the
   single-row floor, so nothing moves unless staggering demands it. */

/* keep in sync with ProjectorView.offside_offset / stack_gap */
let offside_offset = 4;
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

let row_ends_of_container = (el: Js.t(Dom_html.element)): array(int) =>
  Js.Opt.case(
    el##getAttribute(Js.string(row_ends_attr_name)),
    () => [||],
    s =>
      Js.to_string(s)
      |> String.split(~on=',')
      |> List.map(~f=s => Option.value(int_of_string_opt(s), ~default=0))
      |> Array.of_list,
  );

type item = {
  row: int,
  origin_col: int,
  el: Js.t(Dom_html.element),
  w_px: float,
  h_px: float,
};

let items_of_container = (container: Js.t(Dom_html.element)): list(item) => {
  let nodes = container##querySelectorAll(Js.string(".offside-wrapper"));
  let items = ref([]);
  for (i in 0 to nodes##.length - 1) {
    switch (Js.Opt.to_option(nodes##item(i))) {
    | Some(el) =>
      let attr = (a: string): option(int) =>
        Js.Opt.case(
          el##getAttribute(Js.string(a)),
          () => None,
          s => int_of_string_opt(Js.to_string(s)),
        );
      switch (attr("data-row"), attr("data-ocol")) {
      | (Some(row), Some(origin_col)) =>
        let rect = Js.Unsafe.meth_call(el, "getBoundingClientRect", [||]);
        let w_px: float = Js.Unsafe.coerce(rect)##.width;
        let h_px: float = Js.Unsafe.coerce(rect)##.height;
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
          ];
      | _ => ()
      };
    | None => ()
    };
  };
  List.sort(
    ~compare=
      (a: item, b: item) =>
        a.row == b.row
          ? compare(a.origin_col, b.origin_col) : compare(a.row, b.row),
    items^,
  );
};

let solve_container =
    (
      ~font_metrics: FontMetrics.t,
      (container: Js.t(Dom_html.element), items: list(item)),
    )
    : unit =>
  if (!List.is_empty(items)) {
    let row_ends = row_ends_of_container(container);
    let row_end = (r: int): int =>
      r >= 0 && r < Array.length(row_ends) ? row_ends[r] : 0;
    /* (first row, last row, left col, right col) of placed displays */
    let occupied: ref(list((int, int, int, int))) = ref([]);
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
            floor_col := max(floor_col^, row_end(r) + offside_offset);
          };
          let w_cols =
            int_of_float(Float.round_up(it.w_px /. font_metrics.col_width));
          /* first-fit: slide into the leftmost gap at or after the floor —
             a display can sit BEFORE one from a row above when the overhang
             above leaves room (no unnecessary staggering) */
          let blockers =
            occupied^
            |> List.filter(~f=((a, b, _, _)) =>
                 !(last_row < a || b < it.row)
               )
            |> List.map(~f=((_, _, l, r)) => (l, r))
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
          /* written only when it moves: an unchanged write still dirties
             layout, and the next read (another container, ScrollWidth)
             would pay for it */
          let left = Js.string(Printf.sprintf("%.1fpx", left_px));
          let style = Js.Unsafe.coerce(it.el)##.style;
          if (!String.equal(Js.to_string(style##.left), Js.to_string(left))) {
            style##.left := left;
          };
          occupied := [(it.row, last_row, x^, x^ + w_cols), ...occupied^];
        },
      items,
    );
  };

/* Every container's displays are measured first, then placed: measuring
   one container after placing another forced a layout per container. */
let update = (~font_metrics: FontMetrics.t): unit => {
  let containers =
    Dom_html.document##querySelectorAll(Js.string(".code-container"));
  let measured = ref([]);
  for (i in 0 to containers##.length - 1) {
    Js.Opt.iter(containers##item(i), c =>
      measured := [(c, items_of_container(c)), ...measured^]
    );
  };
  List.iter(List.rev(measured^), ~f=solve_container(~font_metrics));
};
