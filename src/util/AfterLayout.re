open Js_of_ocaml;

/* One ResizeObserver for all clients. Its callback runs after layout
   and before paint. See AfterLayout.rei for the order within the pass.
   An idle frame leaves the observer alone. */

type write = unit => unit;
type read = unit => write;
type change =
  | Place
  | Compensate;

/* gets the elements it watches whose border box changed size (each first
   once watched, unless 0×0); it reads, as part of a pass */
type watcher = list(Js.t(Dom_html.element)) => write;

type request =
  | Prepare(change, read)
  | Scroll(unit => unit)
  | Read(read);
let pending: ref(list(request)) = ref([]);
let has_pending = () => !List.is_empty(pending^);
let watchers: ref(array((change, watcher))) = ref([||]);

/* Clients can raise any exception, including one from the browser.
   Report it here so one client cannot abort the remaining requests
   and leave their owners marked as queued. */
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

/* Positioning a display, sizing its code box and measuring the drawer
   can all need the same rectangle. Share it until the first write. */
let rectangles = ref(None);
let bounds = (el: Js.t(Dom_html.element)) =>
  switch (rectangles^) {
  | None => el##getBoundingClientRect
  | Some(memo) =>
    PhysMemo.find_or_add(memo, el, ~compute=() => el##getBoundingClientRect)
  };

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
  let (placements, scrolls, reads) =
    List.fold(pending^, ~init=([], [], []), ~f=((p, s, r), request) =>
      switch (request) {
      | Prepare(kind, f) => ([(kind, f), ...p], s, r)
      | Scroll(f) => (p, [f, ...s], r)
      | Read(f) => (p, s, [f, ...r])
      }
    );
  pending := [];
  let watched =
    List.filter_map(
      ~f=
        w =>
          switch (changed[w]) {
          | [] => None
          | [_, ..._] as els =>
            let (kind, f) = watchers^[w];
            Some((kind, (() => f(els))));
          },
      List.init(Array.length(changed), ~f=Fun.id),
    );
  let batch = reads =>
    if (!List.is_empty(reads)) {
      rectangles := Some(PhysMemo.create());
      let writes =
        Exn.protect(
          ~f=() => List.map(reads, ~f=f => guard("read", f, () => ())),
          ~finally=() => rectangles := None,
        );
      List.iter(writes, ~f=f => guard("write", f, ()));
    };
  let (moves, corrections) =
    List.partition_map(
      watched @ placements,
      ~f=
        fun
        | (Place, f) => Either.First(f)
        | (Compensate, f) => Either.Second(f),
    );
  batch(moves);
  /* Both corrections see the new box sizes and neither sees the
     other's scroll. A change of size can itself clamp a scroll. */
  batch(corrections);
  List.iter(scrolls, ~f=f => guard("scroll", f, ()));
  batch(reads);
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

let prepare = (kind, read) =>
  coalesce(f => enqueue(Prepare(kind, f)), read);
let once = (read: read) => coalesce(schedule, read);
let scroll = f => coalesce(f => enqueue(Scroll(f)), f);

/* registers a watcher, for [watch] */
let watcher = (kind, f: watcher): int => {
  watchers := Array.append(watchers^, [|(kind, f)|]);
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
