let version = Haz3lcore.PersistentZipper.current_format;

let message = "This file was exported by a different version of Hazel and can't be imported.";
exception Refused;

[@deriving sexp]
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

/* Scratchpad S-expressions and JSON imports must both unwind before
   the page or the undo stack is changed. */
let decode_import = (decode, file) =>
  try(decode(file)) {
  /* Exceptions are an open type, and the whole decode must succeed before writes. */
  | _ => raise(Refused)
  };
let read = (decode, file) =>
  decode_import(file => file |> Yojson.Safe.from_string |> decode, file);

/* Browser entries and the Exercises payload use S-expressions. Check
   the version before decoding any field, just as for the outer file. */
let write_sexp = (encode, data) => sexp_of_envelope(encode, wrap(data));
let read_sexp = (decode, sexp) => {
  let data =
    try(envelope_of_sexp(Fn.id, sexp) |> unwrap) {
    /* Exceptions are an open type, and only the version envelope is checked here. */
    | _ => raise(Refused)
    };
  decode(data);
};
