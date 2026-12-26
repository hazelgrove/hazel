/* hazel-jit's boundary (^ticket(694)): Hazel values into the JS compiled code works on and back, and a livelit's view
   and update run that way */
open Js_of_ocaml;

/* The setting: on, a livelit's view and update run as JS compiled from its Hazel */
let enabled: ref(bool);
/* What ran how, counted in the page (globalThis.hazelJit) */
let count: (~why: string=?, string) => unit;

/* A benchmark the page can run (globalThis.hazelJit.bench): each run says how it ran */
let register_bench:
  (
    string,
    ~compiled: unit => string,
    ~view_only: unit => string,
    ~interpreted: unit => string
  ) =>
  unit;

let unsupported: string => 'a;
let message: exn => string;
let jstr: string => Js.Unsafe.any;
let number: float => Js.Unsafe.any;
let typeof: Js.Unsafe.any => string;
let is_null: Js.Unsafe.any => bool;
let is_array: Js.Unsafe.any => bool;
let has: (Js.Unsafe.any, string) => bool;
let get: (Js.Unsafe.any, string) => Js.Unsafe.any;

let to_js: Exp.t => Js.Unsafe.any;
/* ForeignStore's value under an id, as JS (None: nothing stored) */
let foreign_read: string => option(Js.Unsafe.any);
/* a compiled update's foreign writes, newest first, waiting for the update to finish compiled (call_update then
   commits them to ForeignStore); and a lookup of the newest one to an id */
let foreign_pending: ref(list((string, Js.Unsafe.any)));
let foreign_pending_read: string => option(Js.Unsafe.any);

type types = {
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
};
let of_js:
  (~seen: list(Js.Unsafe.any)=?, types, option(Typ.t), Js.Unsafe.any) =>
  Exp.t;

/* A livelit's definition, compiled: its view member, its other members, the types the way back reads by */
type view = {
  fn: Js.Unsafe.any,
  members: Js.Unsafe.any,
  types,
  compile_ms: float,
};
/* Each definition compiled once, by its term; give_up marks one never to try again */
let view_of_def: (~env: Environment.t(Exp.t), Exp.t) => result(view, string);
let give_up: (Exp.t, string) => unit;

type call_failure =
  | Model(string)
  | Call(string);
let call_view_why: (view, Exp.t) => result(Js.Unsafe.any, call_failure);
let call_view: (view, Exp.t) => result(Js.Unsafe.any, string);
let answer_of: (view, Js.Unsafe.any) => result(Exp.t, string);
/* The compiled update on a model and an action, when it answers Pure(new model) */
let call_update:
  (
    ~run_cmd: Js_of_ocaml.Js.Unsafe.any => Js_of_ocaml.Js.Unsafe.any=?,
    view,
    Exp.t,
    Exp.t
  ) =>
  result(Exp.t, string);
let run_view: (view, Exp.t) => result(Exp.t, string);

/* f () under the main thread's budget on the compiled code's runtime */
let with_budget: (unit => 'a) => 'a;
