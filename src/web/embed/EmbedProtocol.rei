/* Embed mode's messages, between the frame and the page around it. See
   EmbedProtocol.re and docs/hazel-as-a-js-library.md. */
open Js_of_ocaml;

let protocol: int;

/* own: the frame's own origin */
let origin_allowed: (~own: string, string) => bool;

type incoming =
  | Set(EmbedModel.Program.t)
  | Ping;

/* A message the frame acts on, or None for anything else */
let decode: Js.Unsafe.any => option(incoming);

let encode: EmbedModel.Outbox.message => Js.Unsafe.any;
