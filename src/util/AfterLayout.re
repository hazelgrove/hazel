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

/* gets the elements it watches whose border box changed size (each first
   once watched, unless 0×0); it reads, as part of a pass */
type watcher = list(Js.t(Dom_html.element)) => write;

let pending: ref(list(read)) = ref([]);
let watchers: ref(array(watcher)) = ref([||]);

let guard = (name: string, f: unit => 'a, default: 'a): 'a =>
  try(f()) {
  | exn =>
    Console.console##error(
      Js.string("AfterLayout " ++ name ++ ": " ++ Exn.to_string(exn)),
    );
    default;
  };

/* Each element has a set of watcher indices. PhysMemo holds the set only
   while the element itself lives. An observer need not keep a field on
   every node or keep a second map of removed nodes. */
let ids = PhysMemo.create();
let ids_of = (el: Js.t(Dom_html.element)): ref(list(int)) =>
  PhysMemo.find_or_add(ids, el, ~compute=() => ref([]));

let pass =
    (
      entries: Js.t(Js.js_array(Js.t(ResizeObserver.resizeObserverEntry))),
      _,
    )
    : unit => {
  let changed = Array.create(~len=Array.length(watchers^), []);
  for (i in entries##.length - 1 downto 0) {
    Js.Optdef.iter(
      Js.array_get(entries, i),
      e => {
        let el: Js.t(Dom_html.element) = Js.Unsafe.coerce(e##.target);
        List.iter(
          ~f=
            w =>
              if (w < Array.length(changed)) {
                changed[w] = [el, ...changed[w]];
              },
          (ids_of(el))^,
        );
      },
    );
  };
  let reads = List.rev(pending^);
  pending := [];
  let watched =
    List.filter_map(
      ~f=
        w =>
          switch (changed[w]) {
          | [] => None
          | [_, ..._] as els =>
            Some(guard("watcher", () => (watchers^[w])(els), () => ()))
          },
      List.init(Array.length(changed), ~f=Fun.id),
    );
  let writes =
    watched @ List.map(~f=read => guard("read", read, () => ()), reads);
  List.iter(~f=write => guard("write", write, ()), writes);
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
  | [_, ..._] => ()
  };
  pending := [read, ...pending^];
};

/* A hidden tab can update several times before a frame is laid out.
   Queue this read at most once and look up what to measure when it runs. */
let once = (read: read) => {
  let queued = ref(false);
  () =>
    if (! queued^) {
      queued := true;
      schedule(() => {
        queued := false;
        read();
      });
    };
};

/* registers a watcher, for [watch] */
let watcher = (f: watcher): int => {
  watchers := Array.append(watchers^, [|f|]);
  Array.length(watchers^) - 1;
};

/* An element can have several watchers. Observing afresh reports the
   element again, so a watcher added later gets its first report too (the
   others see it once more) */
let watch = (w: int, el: Js.t(Dom_html.element)): unit => {
  let ws = ids_of(el);
  if (!List.mem(ws^, w, ~equal=Int.equal)) {
    ws := [w, ...ws^];
    let o = get();
    o##unobserve(el);
    let options = ResizeObserver.empty_resize_observer_options();
    options##.box := Js.string("border-box");
    o##observe_withOptions(el, options);
  };
};

let unwatch = (w: int, el: Js.t(Dom_html.element)): unit => {
  let ws = ids_of(el);
  if (List.mem(ws^, w, ~equal=Int.equal)) {
    let rest = List.filter(~f=w' => w' != w, ws^);
    ws := rest;
    switch (rest) {
    | [] => get()##unobserve(el)
    | [_, ..._] => ()
    };
  };
};
