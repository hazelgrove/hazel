/* hazel-jit's boundary (^ticket(694)): Hazel values into the JS compiled code works on and back, and a livelit's view
   and update run that way */
open Js_of_ocaml;

/* The setting: on, a livelit's view and update run as JS compiled from its Hazel */
let enabled: ref(bool);
/* What ran how, counted in the page (globalThis.hazelJit) */
let count: (~why: string=?, string) => unit;

/* A livelit's definition, compiled: its view member, its other members, the types the way back reads by */
type view;
let revision: view => int;
/* Each definition compiled once, by its term; give_up marks one never to try again */
let view_of_def: (~env: Environment.t(Exp.t), Exp.t) => result(view, string);
let give_up: (Exp.t, string) => unit;

type call_failure =
  | Model(string)
  | Call(string);
let call_view_why: (view, Exp.t) => result(Js.Unsafe.any, call_failure);
let answer_of: (view, Js.Unsafe.any) => result(Exp.t, string);
/* Bind the compiled surface member to a mount's delivery function.
   Snapshots carry ordinary Hazel data only, in the compiled representation. */
let surface: (view, Js.Unsafe.any) => result(Js.Unsafe.any, string);
let surface_snapshot: Exp.t => result(Js.Unsafe.any, string);
/* A compiled update through Pure, Bind, GetForeign and SetForeign.
   Only a successful answer commits the pending foreign writes. */
let prepare_update:
  (view, Exp.t, Exp.t) => result((Exp.t, unit => unit), string);
let call_update: (view, Exp.t, Exp.t) => result(Exp.t, string);

/* f () under the main thread's budget on the compiled code's runtime */
let with_budget: (unit => 'a) => 'a;
