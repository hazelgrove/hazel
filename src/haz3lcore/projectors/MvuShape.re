open Util;
open Language;

/* Reading values apart: the shape helpers HazelDOM uses to take an HTML
   value to pieces. From livelits-mvp-core2's MvuShape.re. */

/* A labeled tuple field, name=value: KeyEvent and MouseEvent payloads
   are labeled products (BuiltinsADT.Event). */
let field = (name: string, v: DHExp.t): DHExp.t =>
  IdTagged.FreshGrammar.Exp.(tup_label(label(name), v));

/* Strip the evaluator's wrappers (Asc, Closure, Parens) from the top. */
let rec strip_wrappers = (d: DHExp.t): DHExp.t =>
  switch (d.term) {
  | Asc(inner, _)
  | Closure(_, inner)
  | Parens(inner) => strip_wrappers(inner)
  | _ => d
  };

/* A constructor's name and argument, wrappers stripped from both. A
   nullary constructor gets the empty tuple as its argument. */
let of_constructor = (d: DHExp.t): option((string, DHExp.t)) => {
  let d = strip_wrappers(d);
  switch (d.term) {
  | Ap(Forward, fn, body) =>
    switch (strip_wrappers(fn).term) {
    | Constructor(name, _) => Some((name, strip_wrappers(body)))
    | _ => None
    }
  | Constructor(name, _) =>
    Some((
      name,
      {
        ...d,
        term: Tuple([]),
      },
    ))
  | _ => None
  };
};

let of_string = (d: DHExp.t): option(string) =>
  switch (strip_wrappers(d).term) {
  | Atom(String(s)) => Some(s)
  | _ => None
  };

let of_bool = (d: DHExp.t): option(bool) =>
  switch (strip_wrappers(d).term) {
  | Atom(Bool(b)) => Some(b)
  | _ => None
  };

let of_int = (d: DHExp.t): option(int) =>
  switch (strip_wrappers(d).term) {
  | Atom(Int(n)) => Bigint.to_int(n)
  | _ => None
  };

let of_list = (d: DHExp.t): option(list(DHExp.t)) =>
  switch (strip_wrappers(d).term) {
  | ListLit(items) => Some(items)
  | _ => None
  };

let of_tuple = (d: DHExp.t): option(list(DHExp.t)) =>
  switch (strip_wrappers(d).term) {
  | Tuple(items) => Some(items)
  | _ => None
  };

let of_string_list = (d: DHExp.t): option(list(string)) =>
  switch (of_list(d)) {
  | Some(items) =>
    let strings = List.filter_map(items, ~f=of_string);
    List.length(strings) == List.length(items) ? Some(strings) : None;
  | None => None
  };

let of_pair = (d: DHExp.t): option((string, string)) =>
  switch (of_tuple(d)) {
  | Some([k, v]) =>
    switch (of_string(k), of_string(v)) {
    | (Some(k), Some(v)) => Some((k, v))
    | _ => None
    }
  | _ => None
  };

let of_string_bool_pair = (d: DHExp.t): option((string, bool)) =>
  switch (of_tuple(d)) {
  | Some([k, v]) =>
    switch (of_string(k), of_bool(v)) {
    | (Some(k), Some(v)) => Some((k, v))
    | _ => None
    }
  | _ => None
  };

/* Evaluate a term built from values directly, skipping statics: a
   handler applied to its payload. Exceptions become errors, so a broken
   handler never takes the page down. */
let safe_evaluate = (exp: DHExp.t): result(DHExp.t, string) =>
  try(Ok(fst(Evaluator.evaluate(~env=Builtins.env_init, exp)))) {
  | exn => Error(Exn.to_string(exn))
  };
