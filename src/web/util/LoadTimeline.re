/* The load's phases and their times.

   The list itself lives in index.html (an inline script and the
   #load-timeline element, inside #container's loading screen), so that it
   starts at navigation, before this code is even downloaded. It is shown under
   the hazelnut only when the load is slow; Bonsai's first frame replaces the
   loading screen and the list with it.
   Main.re calls [phase] at each step of the boot: the call ends the running
   phase and starts the next one. [finished] reads the script's data back, for
   the developer sidebar (LoadingSection). Outside the page (tests, the worker)
   there is neither hazelLoadPhase nor data. */
open Js_of_ocaml;

let phase = (name: string): unit => {
  let f = Js.Unsafe.get(Js.Unsafe.global, "hazelLoadPhase");
  if (Js.Optdef.test(f)) {
    ignore(Js.Unsafe.fun_call(f, [|Js.Unsafe.inject(Js.string(name))|]));
  };
};

type step = {
  name: string,
  time: Core.Time_ns.Span.t,
  size: option(string),
};

type finished = {
  steps: list(step),
  total: Core.Time_ns.Span.t,
};

let finished = (): option(finished) => {
  let data = Js.Unsafe.get(Js.Unsafe.global, "hazelLoadTimeline");
  if (Js.Optdef.test(data) && Js.to_bool(Js.Unsafe.get(data, "done"))) {
    let span = ms => Core.Time_ns.Span.of_ms(Js.float_of_number(ms));
    let step = p => {
      name: Js.to_string(Js.Unsafe.get(p, "name")),
      time: span(Js.Unsafe.get(p, "ms")),
      size:
        Js.Optdef.to_option(Js.Unsafe.get(p, "size"))
        |> Option.map(~f=Js.to_string),
    };
    Some({
      steps:
        Js.Unsafe.get(data, "phases")
        |> Js.to_array
        |> Array.to_list
        |> List.map(~f=step),
      total: span(Js.Unsafe.get(data, "total")),
    });
  } else {
    None;
  };
};
