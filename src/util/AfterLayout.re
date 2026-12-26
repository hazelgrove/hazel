open Js_of_ocaml;

/* Reading layout without forcing it. A ResizeObserver reports after the
   browser lays a frame out and before it paints, so reads there cost no
   layout of their own. One observer serves every hook. Scrolling needs
   layout but does not invalidate it, and changes where anchors appear.
   Scroll first, then measure changed elements and run requested reads.
   Only then may the writes change the layout. Schedule and watch from
   outside a pass (after_display or an event). Doing so inside a pass
   would deliver a frame late. An idle frame leaves the observer alone. */

type write = unit => unit;
type read = unit => write;

/* gets the elements it watches whose border box changed size (each first
   once watched, unless 0×0); it reads, as part of a pass */
type watcher = list(Js.t(Dom_html.element)) => write;

type request =
  | Scroll(unit => unit)
  | Read(read);
let pending: ref(list(request)) = ref([]);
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
  let (scrolls, reads) =
    List.partition_map(
      List.rev(pending^),
      ~f=
        fun
        | Scroll(f) => Either.First(f)
        | Read(f) => Either.Second(f),
    );
  pending := [];
  List.iter(scrolls, ~f=f => guard("scroll", f, ()));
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

/* Arm a pass for the first request since the last layout. The root
   always has a size, so observing it afresh always reports. */
let enqueue = (request: request): unit => {
  switch (pending^) {
  | [] =>
    let o = get();
    o##unobserve(root());
    o##observe(root());
  | [_, ..._] => ()
  };
  pending := [request, ...pending^];
};
let schedule = read => enqueue(Read(read));

/* A hidden tab can update several times before a frame is laid out.
   Queue this read at most once and look up what to measure when it runs. */
let coalesce = (queue, f) => {
  let queued = ref(false);
  () =>
    if (! queued^) {
      queued := true;
      queue(() => {
        queued := false;
        f();
      });
    };
};

let once = (read: read) => coalesce(schedule, read);
let scroll = f => coalesce(f => enqueue(Scroll(f)), f);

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
