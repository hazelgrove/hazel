/* Which part of a probe's drawer to draw, in Many mode.
 *
 * Side by side, up to 30 samples may each have a table of any length, of which
 * the page shows a few tables and 15 rows (ProbeProj.DrawerHeight). Drawing
 * all of it made every render as slow as the samples are many and long. So the
 * drawer draws a window of it, and leaves room for the rest, in its exact size:
 * nothing moves when the window does.
 *
 * The window follows what the page shows, measured after each frame: scrolling
 * sideways moves the code box, scrolling down the drawer. It moves only when
 * something shows that isn't drawn, and then reaches a bit further than what
 * shows, so that most scrolling, and most arrows from sample to sample, draw
 * nothing new.
 *
 * The focused sample is drawn whole, for Cmd+F to find all of it, but not
 * before the focus has rested on it: with arrows, one goes through samples
 * faster than their tables can be drawn. */

open Js_of_ocaml;
open OptUtil.Syntax;

[@deriving (show({ with_path: false }), eq)]
type range = {
  first: int,
  past: int,
};

let nothing: range = {
  first: 0,
  past: 0,
};

let all: range = {
  first: 0,
  past: Int.max_value,
};

let mem = (i: int, { first, past }: range): bool => first <= i && i < past;

let covers = (outer: range, inner: range): bool =>
  inner.first >= inner.past
  || outer.first <= inner.first
  && inner.past <= outer.past;

let widen = (by: int, { first, past }: range): range => {
  first: max(0, first - by),
  past: past + by,
};

let union = (a: range, b: range): range =>
  if (a.first >= a.past) {
    b;
  } else if (b.first >= b.past) {
    a;
  } else {
    {
      first: min(a.first, b.first),
      past: max(a.past, b.past),
    };
  };

[@deriving (show({ with_path: false }), eq)]
type window = {
  samples: range,
  rows: range,
};

[@deriving (show({ with_path: false }), eq)]
type t = {
  window,
  whole: option(int),
};

/* Of a drawer that has just opened, and so isn't measured yet. A drawer opens
 * at its top, and mostly with the code scrolled to its start. */
let initial: t = {
  window: {
    samples: {
      first: 0,
      past: 7,
    },
    rows: {
      first: 0,
      past: 20,
    },
  },
  whole: None,
};

/* The probes whose drawers are on the page in Many mode. */
let drawers: ref(Id.Map.t(t)) = ref(Id.Map.empty);

let get = (probe: Id.t): t =>
  Id.Map.find(drawers^, probe) |> Option.value(~default=initial);

let rows_drawn =
    ({ window, whole }: t, ~index: int, ~sample: int, ~focused: bool): range =>
  if (Option.equal(Int.equal, whole, Some(sample))) {
    all;
  } else if (focused || mem(index, window.samples)) {
    window.rows;
  } else {
    nothing;
  };

let name = "data-drawer-window";

let attr = (probe: Id.t): Virtual_dom.Vdom.Attr.t =>
  Virtual_dom.Vdom.Attr.create(name, Id.to_string(probe));

let follow = (~shows: window, drawn: window): window =>
  covers(drawn.samples, shows.samples) && covers(drawn.rows, shows.rows)
    ? drawn
    : {
      samples: widen(2, shows.samples),
      rows: widen(6, shows.rows),
    };

/* The focused sample of each drawer, and since when it is, in ms */
let focus: ref(Id.Map.t((int, float))) = ref(Id.Map.empty);
let rest_ms = 300.;

/* The first index below `n` from which on `p` holds, or `n`. */
let first_index = (n: int, ~f as p: int => bool): int => {
  let rec go = (from, until) =>
    if (from >= until) {
      from;
    } else {
      let middle = (from + until) / 2;
      p(middle) ? go(from, middle) : go(middle + 1, until);
    };
  go(0, n);
};

let children = (el: Js.t(Dom_html.element)): list(Js.t(Dom_html.element)) => {
  let nodes = el##.childNodes;
  List.init(nodes##.length, ~f=i => Js.Opt.to_option(nodes##item(i)))
  |> List.filter_opt
  |> List.map(~f=Js.Unsafe.coerce);
};

/* What shows of the drawer with these samples. None: not laid out. */
let measure =
    (~row_height: float, el: Js.t(Dom_html.element)): option(window) => {
  let+ scroller = JsUtil.CodeScroll.containing(el)
  and+ drawer = JsUtil.find_ancestor_with_class(el, "below-wrapper");
  let box = drawer##getBoundingClientRect;
  let page_height =
    Js.to_float(Js.Unsafe.get(Dom_html.window, "innerHeight"));
  let on_page =
    Float.(
      Js.to_float(box##.bottom) >= 0.
      && Js.to_float(box##.top) <= page_height
    );
  let samples =
    if (on_page) {
      let (left, right) = JsUtil.CodeScroll.visible_x(scroller);
      let places = Array.of_list(children(el));
      let rect = i => places[i]##getBoundingClientRect;
      let first_index = first_index(Array.length(places));
      {
        first:
          first_index(~f=i => Float.(Js.to_float(rect(i)##.right) > left)),
        past:
          first_index(~f=i => Float.(Js.to_float(rect(i)##.left) >= right)),
      };
    } else {
      nothing;
    };
  let scrolled: float = Js.Unsafe.get(drawer, "scrollTop");
  let rows = {
    first: Float.to_int(scrolled /. row_height),
    past:
      Float.to_int(
        (scrolled +. Float.of_int(drawer##.clientHeight)) /. row_height,
      ),
  };
  {
    samples,
    rows,
  };
};

/* The sample whose place is marked as the focused one (ProbeProj). */
let focused_sample = (el: Js.t(Dom_html.element)): option(int) =>
  el##querySelector(Js.string(":scope > .live"))
  |> Js.Opt.to_option
  |> Option.bind(~f=place =>
       Js.Opt.to_option(place##getAttribute(Js.string("data-sample-id")))
     )
  |> Option.bind(~f=id => Int.of_string_opt(Js.to_string(id)));

let update = (~row_height: float): bool => {
  let els =
    Dom_html.document##querySelectorAll(Js.string("[" ++ name ++ "]"));
  let on_page =
    List.init(els##.length, ~f=i => Js.Opt.to_option(els##item(i)))
    |> List.filter_opt
    |> List.fold(~init=Id.Map.empty, ~f=(on_page, el) =>
         switch (
           Js.Opt.to_option(el##getAttribute(Js.string(name)))
           |> Option.bind(~f=s => Id.of_string(Js.to_string(s))),
           measure(~row_height, el),
         ) {
         | (Some(probe), Some(shows)) =>
           /* Exercises may draw one probe in two cells */
           Id.Map.update(
             on_page,
             probe,
             ~f=
               fun
               | None => (shows, focused_sample(el))
               | Some((other, focused)) => (
                   {
                     samples: union(other.samples, shows.samples),
                     rows: union(other.rows, shows.rows),
                   },
                   focused,
                 ),
           )
         | (None, _)
         | (_, None) => on_page
         }
       );
  let now = Js.to_float(Js.date##now);
  focus :=
    Id.Map.filter_mapi(on_page, ~f=(~key as probe, ~data as (_, focused)) =>
      switch (focused, Id.Map.find(focus^, probe)) {
      | (Some(sample), Some((before, since))) when sample == before =>
        Some((sample, since))
      | (Some(sample), _) => Some((sample, now))
      | (None, _) => None
      }
    );
  let after =
    Id.Map.mapi(
      on_page,
      ~f=(~key as probe, ~data as (shows, _)) => {
        let { window, whole } = get(probe);
        {
          window: follow(~shows, window),
          whole:
            switch (Id.Map.find(focus^, probe)) {
            | Some((sample, since)) when Float.(now -. since >= rest_ms) =>
              Some(sample)
            | Some(_)
            | None => whole
            },
        };
      },
    );
  let changed =
    Id.Map.existsi(after, ~f=(~key as probe, ~data as drawn) =>
      !equal(drawn, get(probe))
    );
  drawers := after;
  changed;
};
