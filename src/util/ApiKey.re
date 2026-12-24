type t = string;

[@deriving (show({ with_path: false }), sexp, yojson)]
type refusal =
  | HasSpace
  | HasUnusableCharacter;

type input =
  | Blank
  | Key(t)
  | Refused(refusal);

let read_input = (text: string): input => {
  let key = String.strip(text);
  if (String.is_empty(key)) {
    Blank;
  } else if (String.exists(key, ~f=Char.is_whitespace)) {
    Refused(HasSpace);
  } else if (!String.for_all(key, ~f=Char.is_print)) {
    Refused(HasUnusableCharacter);
  } else {
    Key(key);
  };
};

let of_input = (text: string): option(t) =>
  switch (read_input(text)) {
  | Key(key) => Some(key)
  | Blank
  | Refused(_) => None
  };

let reveal = (key: t): string => key;

type slot = option(t);

let sexp_of_slot = (_: slot): Sexplib.Sexp.t => List([]);
let slot_of_sexp = (_: Sexplib.Sexp.t): slot => None;
let yojson_of_slot = (_: slot): Yojson.Safe.t => `Null;
let slot_of_yojson = (_: Yojson.Safe.t): slot => None;
let show_slot = (slot: slot): string =>
  Option.is_some(slot) ? "<set>" : "<not set>";
let pp_slot = (fmt, slot: slot): unit =>
  Format.pp_print_string(fmt, show_slot(slot));

type hint = string;

let hint_of_text = (text: string): hint =>
  if (String.is_empty(text) || String.is_prefix(text, ~prefix="…")) {
    text;
  } else {
    /* Of something too short to be a key, four characters give away most */
    String.length(text) > 8
      ? "…" ++ String.suffix(text, 4) : "…";
  };
let hint_of_slot = (slot: slot): hint =>
  hint_of_text(Option.value(slot, ~default=""));
let hint_to_string = (hint: hint): string => hint;

let sexp_of_hint = (hint: hint): Sexplib.Sexp.t => Atom(hint);
let hint_of_sexp = (sexp: Sexplib.Sexp.t): hint =>
  hint_of_text(Sexplib.Std.string_of_sexp(sexp));
let yojson_of_hint = (hint: hint): Yojson.Safe.t => `String(hint);
let hint_of_yojson = (json: Yojson.Safe.t): hint =>
  hint_of_text(Ppx_yojson_conv_lib.Yojson_conv.string_of_yojson(json));
let show_hint = hint_to_string;
let pp_hint = (fmt, hint: hint): unit => Format.pp_print_string(fmt, hint);
