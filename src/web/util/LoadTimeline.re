/* The load's phases, shown under the loading screen's hazelnut.

   The list itself lives in index.html (an inline script and the
   #load-timeline element, inside #container's loading screen), so that it
   starts at navigation, before this code is even downloaded. Bonsai's first
   frame replaces the loading screen; with the performance HUD on (?hud), the
   script then moves the list to document.body, so that it outlives it.
   Main.re calls [phase] at each step of the boot: the call ends the running
   phase and starts the next one. Outside the page (tests, the worker) there
   is no hazelLoadPhase, and nothing happens. */
open Js_of_ocaml;

let phase = (name: string): unit => {
  let f = Js.Unsafe.get(Js.Unsafe.global, "hazelLoadPhase");
  if (Js.Optdef.test(f)) {
    ignore(Js.Unsafe.fun_call(f, [|Js.Unsafe.inject(Js.string(name))|]));
  };
};
