/* Independent AfterLayout core tests prepared for #3560 on
   origin/finish/modules-solid. Client tests (drawer, box_size, sample_step,
   overlapping, probes, display_law, Test_CaretReveal) wait for #3560 wiring. */
open Alcotest;
open Util;
open FakePage;

/* Drive the real observer and clients against the same page as the menu
   tests. A pass can have both a resize report and requests from render. */
let ordering = () => {
  let events = ref([]);
  let record = event => events := [event, ...events^];
  let read = name => {
    record("read " ++ name);
    () => record("write " ++ name);
  };
  let first = AfterLayout.watcher(Compensate, _ => read("first"));
  let second = AfterLayout.watcher(Place, _ => read("second"));
  let el = Js.Unsafe.obj([||]);
  let resized = [Js.Unsafe.inject(el)];
  AfterLayout.watch(first, el);
  AfterLayout.watch(first, el);
  AfterLayout.watch(second, el);
  AfterLayout.schedule(() => read("paint"));
  AfterLayout.scroll(() => record("scroll"), ());
  AfterLayout.prepare(Place, () => read("place"), ());
  let request = AfterLayout.once(() => read("last"));
  request();
  request();
  check(list(string), "nothing runs at schedule", [], events^);
  layout(~resized, ());
  check(
    list(string),
    "one pass",
    [
      "read second",
      "read place",
      "write second",
      "write place",
      "read first",
      "write first",
      "scroll",
      "read paint",
      "read last",
      "write paint",
      "write last",
    ],
    List.rev(events^),
  );
  events := [];
  AfterLayout.unwatch(first, el);
  request();
  layout(~resized, ());
  check(
    list(string),
    "one watcher survives and read can be queued again",
    ["read second", "write second", "read last", "write last"],
    List.rev(events^),
  );
  events := [];
  AfterLayout.unwatch(second, el);
  layout(~resized, ());
  check(list(string), "no deliveries left", [], events^);
};

/* Two clients see one box. Each later batch sees the position that
   the previous batch left, through the scroll and into the next pass. */
let fresh_bounds = () => {
  let el =
    Js.Unsafe.eval_string(
      {|({x:1,reads:0,getBoundingClientRect(){
        ++this.reads;return {left:this.x}
      }})|},
    );
  let observed = ref([]);
  let see = () => {
    let r = AfterLayout.bounds(el);
    observed := [Js.Unsafe.get(r, "left"), ...observed^];
  };
  let read = () => {
    see();
    () => ();
  };
  let move = x => Js.Unsafe.set(el, "x", x);
  let phase = (kind, x) => {
    AfterLayout.prepare(
      kind,
      () => {
        see();
        () => move(x);
      },
      (),
    );
    AfterLayout.prepare(kind, read, ());
  };
  phase(Place, 2);
  phase(Compensate, 3);
  AfterLayout.scroll(
    () => {
      see();
      move(4);
    },
    (),
  );
  AfterLayout.schedule(read);
  layout();
  move(5);
  AfterLayout.schedule(read);
  layout();
  check(
    list(float(0.)),
    "fresh after writes",
    [5., 4., 3., 2., 2., 1., 1.],
    observed^,
  );
  check(
    int,
    "once in each batch and once in the scroll",
    5,
    Js.Unsafe.get(el, "reads"),
  );
};

/* Constant-size elements report once per observation, independently of the root. */
let initial_reports = () => {
  let el = Js.Unsafe.eval_string("({constantSize:true})");
  let resized = [Js.Unsafe.inject(el)];
  let calls = ref(0);
  let watcher =
    AfterLayout.watcher(
      Place,
      els => {
        calls := calls^ + List.length(els);
        () => ();
      },
    );
  let frame = () => {
    AfterLayout.schedule(((), ()) => ());
    layout(~resized, ());
  };
  AfterLayout.watch(watcher, el);
  frame();
  check(int, "first report", 1, calls^);
  AfterLayout.watch(watcher, el);
  frame();
  check(int, "same observation", 1, calls^);
  AfterLayout.unwatch(watcher, el);
  AfterLayout.watch(watcher, el);
  frame();
  AfterLayout.unwatch(watcher, el);
  check(int, "fresh observation", 2, calls^);
};

/* One client's exception must not cost the others their turn, in this
   frame or in the next. */
let failures = () => {
  let events = ref([]);
  let record = event => events := [event, ...events^];
  let round = name => {
    AfterLayout.prepare(Place, () => failwith("placement read"), ());
    AfterLayout.prepare(Place, ((), ()) => failwith("placement write"), ());
    AfterLayout.schedule(() => failwith("final read"));
    AfterLayout.schedule(((), ()) => failwith("final write"));
    AfterLayout.scroll(() => failwith("bad scroll"), ());
    AfterLayout.scroll(() => record("scroll"), ());
    AfterLayout.schedule(() => {
      record("read");
      () => record("write");
    });
    layout(
      ~errors=[
        "placement read",
        "placement write",
        "bad scroll",
        "final read",
        "final write",
      ],
      (),
    );
    check(
      list(string),
      name,
      ["scroll", "read", "write"],
      List.rev(events^),
    );
    events := [];
  };
  round("the others still run");
  round("and so does the next frame");
};

let tests = (
  "AfterLayout",
  [
    test_case(
      "place, scroll, then read and write the final positions",
      `Quick,
      ordering,
    ),
    test_case("first reports are per element", `Quick, initial_reports),
    test_case("an exception stays with its client", `Quick, failures),
    test_case("bounds shared until the next write", `Quick, fresh_bounds),
  ],
);
