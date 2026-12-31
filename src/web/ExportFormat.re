open Util;

/* Bump this once for an incompatible change to any downloadable data. */
let version = 2;

let message = "This file was exported by a different version of Hazel and can't be imported.";
exception Refused;

[@deriving (sexp, yojson)]
type envelope('a) = {
  format: int,
  data: 'a,
};

let wrap = data => {
  format: version,
  data,
};

let unwrap = envelope => {
  if (envelope.format != version) {
    raise(Refused);
  };
  envelope.data;
};

let write = data => yojson_of_envelope(Fn.id, wrap(data));

let read = (decode, file) =>
  try(
    file
    |> Yojson.Safe.from_string
    |> envelope_of_yojson(Fn.id)
    |> unwrap
    |> decode
  ) {
  /* JSON parsing and the payload decoders can raise different exceptions. */
  | _ => raise(Refused)
  };

/* Browser entries use S-expressions. Check
   the version before decoding any field, just as for the outer file. */
let write_sexp = (encode, data) => sexp_of_envelope(encode, wrap(data));
let read_sexp = (decode, sexp) => {
  let data =
    try(envelope_of_sexp(Fn.id, sexp) |> unwrap) {
    /* Every failure to read the envelope rejects the entry. */
    | _ => raise(Refused)
    };
  decode(data);
};
