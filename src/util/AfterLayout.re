open Js_of_ocaml;

/* Reading layout without forcing it. A ResizeObserver reports after the
   browser lays a frame out and before it paints, so reads there cost no
   layout of their own. One observer serves every hook, in passes: watched
   elements whose size changed go to their watchers and the reads scheduled
   for the frame run, then the writes these return run, so no read follows
   a write. A scroll counts as a read: it needs layout and doesn't change
   it. Schedule and watch from outside a pass (after_display, an event):
   the observer would deliver from inside it a frame late. Only a frame
   that schedules a read re-arms the observer, so an idle frame costs
   nothing here. */

type write = unit => unit;
type read = unit => write;

/* gets the elements it watches whose box (border box unless watched with
   ~box=`Content) changed size (each first once watched, unless 0×0); it
   reads, as part of a pass */
type watcher = list(Js.t(Dom_html.element)) => write;

let pending: ref(list(read)) = ref([]);
let watchers: ref(array(watcher)) = ref([||]);

/* one failing hook mustn't stop the pass: log it as an error, go on */
let guard = (name: string, f: unit => 'a, default: 'a): 'a =>
  try(f()) {
  | exn =>
    Firebug.console##error(
      Js.string("AfterLayout " ++ name ++ ": " ++ Printexc.to_string(exn)),
    );
    default;
  };

/* the box an element is observed with: one observer, so one box per
   element, fixed by its first watch */
type box = [
  | `Border
  | `Content
];

/* a watched element's watchers, as their indices, and its box, in a
   WeakMap so a removed element can go. Each watcher registers and removes
   only its own interest: several may watch one element */
type entry = {
  box,
  ws: list(int),
};
let ids = lazy(Js.Unsafe.new_obj(Js.Unsafe.global##._WeakMap, [||]));
let entry_of = (el: Js.t(Dom_html.element)): option(entry) =>
  Js.Optdef.to_option(
    Js.Unsafe.meth_call(Lazy.force(ids), "get", [|Js.Unsafe.inject(el)|]),
  );
let watchers_of = (el: Js.t(Dom_html.element)): list(int) =>
  switch (entry_of(el)) {
  | Some({ws, _}) => ws
  | None => []
  };
let set_entry = (el: Js.t(Dom_html.element), e: entry): unit =>
  switch (e.ws) {
  | [] =>
    ignore(
      Js.Unsafe.meth_call(
        Lazy.force(ids),
        "delete",
        [|Js.Unsafe.inject(el)|],
      ),
    )
  | _ =>
    ignore(
      Js.Unsafe.meth_call(
        Lazy.force(ids),
        "set",
        [|Js.Unsafe.inject(el), Js.Unsafe.inject(e)|],
      ),
    )
  };

let pass =
    (
      entries: Js.t(Js.js_array(Js.t(ResizeObserver.resizeObserverEntry))),
      _,
    )
    : unit => {
  let changed = Array.make(Array.length(watchers^), []);
  for (i in entries##.length - 1 downto 0) {
    Js.Optdef.iter(
      Js.array_get(entries, i),
      e => {
        let el: Js.t(Dom_html.element) = Js.Unsafe.coerce(e##.target);
        List.iter(
          w =>
            if (w < Array.length(changed)) {
              changed[w] = [el, ...changed[w]];
            },
          watchers_of(el),
        );
      },
    );
  };
  let reads = List.rev(pending^);
  pending := [];
  let watched =
    List.filter_map(
      w =>
        switch (changed[w]) {
        | [] => None
        | els => Some(guard("watcher", () => (watchers^[w])(els), () => ()))
        },
      List.init(Array.length(changed), Fun.id),
    );
  let writes =
    watched @ List.map(read => guard("read", read, () => ()), reads);
  List.iter(write => guard("write", write, ()), writes);
};

/* made on first use: there is no ResizeObserver outside a browser */
let observer: ref(option(Js.t(ResizeObserver.resizeObserver))) = ref(None);
let root = () => Dom_html.document##.documentElement;
let get = (): Js.t(ResizeObserver.resizeObserver) =>
  switch (observer^) {
  | Some(o) => o
  | None =>
    let o = ResizeObserver.observe(~node=root(), ~f=pass, ());
    observer := Some(o);
    o;
  };

/* [read] runs after the next layout, before that frame's paint; the write
   it returns runs once every read of the pass has. The root always has a
   size, so observing it afresh always reports. */
let schedule = (read: read): unit => {
  switch (pending^) {
  | [] =>
    let o = get();
    o##unobserve(root());
    o##observe(root());
  | _ => ()
  };
  pending := [read, ...pending^];
};

/* registers a watcher, for [watch] */
let watcher = (f: watcher): int => {
  watchers := Array.append(watchers^, [|f|]);
  Array.length(watchers^) - 1;
};

/* adds [w] to [el]'s watchers. Observing afresh reports the element, so
   the new watcher gets its first report; any others already watching it
   get one too, and just read it again. An element already watched keeps
   its box: asking for another is an error, logged */
let watch = (~box: box=`Border, w: int, el: Js.t(Dom_html.element)): unit => {
  let (box, ws) =
    switch (entry_of(el)) {
    | None => (box, [])
    | Some(e) =>
      if (e.box != box) {
        Firebug.console##error(
          Js.string("AfterLayout watch: an element keeps its first box"),
        );
      };
      (e.box, e.ws);
    };
  if (!List.mem(w, ws)) {
    set_entry(
      el,
      {
        box,
        ws: [w, ...ws],
      },
    );
    let o = get();
    if (ws != []) {
      o##unobserve(el);
    };
    let options = ResizeObserver.empty_resize_observer_options();
    options##.box :=
      Js.string(
        switch (box) {
        | `Border => "border-box"
        | `Content => "content-box"
        },
      );
    o##observe_withOptions(el, options);
  };
};

/* removes [w] from [el]'s watchers; the last one out stops observing it */
let unwatch = (w: int, el: Js.t(Dom_html.element)): unit => {
  switch (entry_of(el)) {
  | Some(e) when List.mem(w, e.ws) =>
    let rest = List.filter(w' => w' != w, e.ws);
    set_entry(
      el,
      {
        ...e,
        ws: rest,
      },
    );
    if (rest == []) {
      get()##unobserve(el);
    };
  | _ => ()
  };
};
