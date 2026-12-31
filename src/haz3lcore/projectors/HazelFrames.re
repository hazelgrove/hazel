/* A surface can subscribe one viewport to the browser clock. Invalidation
   coalesces changes (including events fired by the draw itself). Only an
   explicit request during a frame schedules another one. */
open Js_of_ocaml;

let watch = (node: Js.t(Dom_html.element), draw: Js.Unsafe.any) => {
  let live = ref(true);
  let visible = ref(false);
  /* Layout reads follow resize notifications, never orbit ticks. */
  let width = ref(0);
  let height = ref(0);
  let pending = ref(None);
  let drawing = ref(false);
  let previous = ref(None);
  let cancel = () => {
    Option.iter(pending^, ~f=id => Dom_html.window##cancelAnimationFrame(id));
    pending := None;
  };
  let frame =
    Js.wrap_callback((timestamp: Js.number_t) => {
      pending := None;
      if (live^ && visible^) {
        if (width^ > 0 && height^ > 0) {
          let now = Js.to_float(timestamp);
          let elapsed = now -. Option.value(previous^, ~default=now);
          previous := Some(now);
          let clock =
            Js.Unsafe.obj([|
              ("now", Js.Unsafe.inject(timestamp)),
              ("elapsed_ms", Js.Unsafe.inject(Js.number_of_float(elapsed))),
              ("width", Js.Unsafe.inject(width^)),
              ("height", Js.Unsafe.inject(height^)),
            |]);
          drawing := true;
          try(ignore(Js.Unsafe.fun_call(draw, [|clock|]): Js.Unsafe.any)) {
          | exn =>
            drawing := false;
            cancel();
            raise(exn);
          };
          drawing := false;
        } else {
          previous := None;
        };
      };
    });
  let request = () =>
    if (live^ && visible^ && Option.is_none(pending^)) {
      pending := Some(Dom_html.window##requestAnimationFrame(frame));
    };
  let invalidate = () =>
    if (! drawing^) {
      request();
    };
  let restart = () => {
    previous := None;
    request();
  };
  let visibility =
    Js.wrap_callback(
      (
        entries:
          Js.t(
            Js.js_array(
              Js.t(IntersectionObserver.intersectionObserverEntry),
            ),
          ),
        _,
      ) => {
      let last = Js.array_get(entries, entries##.length - 1);
      Js.Optdef.iter(
        last,
        entry => {
          visible := Js.to_bool(entry##.isIntersecting);
          if (visible^) {
            restart();
          } else {
            cancel();
          };
        },
      );
    });
  let observer: Js.t(IntersectionObserver.intersectionObserver) =
    Js.Unsafe.new_obj(
      IntersectionObserver.intersectionObserver,
      [|
        Js.Unsafe.inject(visibility),
        Js.Unsafe.inject(
          IntersectionObserver.empty_intersection_observer_options(),
        ),
      |],
    );
  let size =
    ResizeObserver.observe(
      ~node,
      ~f=
        (_, _) => {
          width :=  node##.clientWidth;
          height :=  node##.clientHeight;
          invalidate();
        },
      (),
    );
  observer##observe(node);
  let stop = () => {
    live := false;
    cancel();
    observer##disconnect;
    size##disconnect;
  };
  let callback = f => Js.Unsafe.inject(Js.wrap_callback(f));
  let device =
    Js.Unsafe.obj([|
      ("request", callback(request)),
      ("invalidate", callback(invalidate)),
      ("restart", callback(restart)),
    |]);
  (device, stop);
};
