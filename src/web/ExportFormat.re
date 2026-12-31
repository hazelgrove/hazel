open Util;

/* Bump this for an incompatible change to a JSON export. */
let version = 1;

let message = "This file was exported by a different version of Hazel and can't be imported.";
exception Refused;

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
  | _ => raise(Refused)
  };

let download_source = (~filename, ~contents) =>
  JsUtil.download_string_file(
    ~filename,
    ~content_type="text/plain",
    ~contents,
  );
