open Util;

/* Bump this once for an incompatible change to any downloadable data. */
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

/* Instructor downloads must compile as source. Put the same number in
   a comment, outside the program the source loader reads. */
let download_source = (~filename, ~contents) => {
  let stamp = sprintf("Hazel export format %d", version);
  let header =
    String.is_suffix(filename, ~suffix=".hz")
      ? "# " ++ stamp ++ " #\n" : "(* " ++ stamp ++ " *)\n";
  JsUtil.download_string_file(
    ~filename,
    ~content_type="text/plain",
    ~contents=header ++ contents,
  );
};
