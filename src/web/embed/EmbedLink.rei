/* The frame's side of its conversation with the page around it (embed
   mode), free of the DOM. See EmbedLink.re. */
open Js_of_ocaml;

type t = {
  parent: Js.Unsafe.any,
  own_origin: string,
  post: (Js.Unsafe.any, string) => unit,
  mutable page_origin: option(string),
  mutable sent: EmbedModel.Outbox.sent,
  mutable crashes: list(string),
};

let make:
  (
    ~parent: Js.Unsafe.any,
    ~own_origin: string,
    ~post: (Js.Unsafe.any, string) => unit
  ) =>
  t;

let ready: t => unit;
let crash: (t, string) => unit;

/* A message event: the program it sets, when it is a set from the parent
   window and an allowed origin */
let receive: (t, Js.Unsafe.any) => option(EmbedModel.Program.t);

/* After a display: the size and the status, each posted when it changed */
let report: (t, ~height: int, EmbedModel.Model.t) => unit;
