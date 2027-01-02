open Util;

/* Bump this once for an incompatible change to any downloadable data. */
let version = 5;

let message = "This file was exported by a different version of Hazel and can't be imported.";
let export_message = "Hazel can't read the saved action log. No submission was downloaded.";
exception Refused;
let alert = message =>
  Js_of_ocaml.Dom_html.window##alert(Js_of_ocaml.Js.string(message));

[@deriving yojson]
type envelope('a) = {
  format: int,
  data: 'a,
};

let write = data =>
  yojson_of_envelope(
    Fn.id,
    {
      format: version,
      data,
    },
  );

/* Decode the payload only after accepting the complete envelope. */
let read = (decode, file) =>
  try({
    let envelope =
      file |> Yojson.Safe.from_string |> envelope_of_yojson(Fn.id);
    if (envelope.format != version) {
      raise(Refused);
    };
    decode(envelope.data);
  }) {
  /* `exn` is open; any JSON parse, envelope, or caller decoder failure
     means the input is unreadable and must be refused as a whole. */
  | _ => raise(Refused)
  };
