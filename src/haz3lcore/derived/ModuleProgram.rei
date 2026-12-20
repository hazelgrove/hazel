/* A program of named modules, each in its own editor, between a preamble
   and a tail. See ModuleProgram.re. */
open Language;

let zipper_of_text: (~root: Sort.t, string) => option(Zipper.t);
let term_of_zipper: (~root: Sort.t, Zipper.t) => Exp.t;
let body_of_zipper: Zipper.t => Exp.t;
let body_of_text: string => option(Exp.t);
let exp_of_text: string => option(Exp.t);
let preamble_of_text: string => option(Exp.t);

/* An error, and the module it is in: None for the preamble, the tail and
   the joins between them */
type error = {
  module_: option(string),
  id: Util.Id.t,
  message: string,
};

type t = {
  term: Exp.t,
  names: list(string),
  owners: Util.Id.Map.t(string),
  problems: list(error),
};

let stitch:
  (~preamble: Exp.t, ~modules: list((string, Exp.t)), ~tail: Exp.t) => t;

/* What of_texts_cached last read, part by part, each with the text it was
   read from */
type part =
  | Preamble
  | Body(int, string)
  | Tail;

type cache = Hashtbl.t(part, (string, option(Exp.t)));
let cache: unit => cache;

let of_texts:
  (~preamble: string, ~modules: list((string, string)), ~tail: string) => t;
let of_texts_cached:
  (
    cache,
    ~preamble: string,
    ~modules: list((string, string)),
    ~tail: string
  ) =>
  t;

let nothing_written: string => bool;

let text_of_parts:
  (~preamble: string, ~modules: list((string, string)), ~tail: string) =>
  string;

let zipper_of_parts:
  (
    ~read_body: (int, string, string) => option(Zipper.t)=?,
    ~preamble: string,
    ~modules: list((string, string)),
    ~tail: string,
    unit
  ) =>
  option(Zipper.t);

let name_of_module_pat: MPat.t => option(string);
let of_term: (~names: list(string)=?, Exp.t) => t;
let module_of: (t, Util.Id.t) => option(string);
let errors: (t, Statics.Map.t) => list(error);
let holes: t => (list((string, int)), int);
let incomplete: t => (list((string, int)), int);
