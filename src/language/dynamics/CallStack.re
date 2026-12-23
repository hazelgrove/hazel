open Util;

// This module defines the call stack representation used to record probe samples.

/* A single frame in the call stack: app_id + optional function_name.
 * function_name is extracted at evaluation time from the closure/function.
 * fn_def_id is the definition-site ID of the function, extracted from the
 * Closure at evaluation time. Enables jump-to-definition even when app_id
 * comes from built-in internal code (not in user's info_map).
 * Equality compares only id: the name and fn_def_id say which function the
 * call is of, in the run that the frame comes from. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type frame = {
  id: Id.t,
  name: option(string),
  fn_def_id: option(Id.t),
};

let equal_frame = (a: frame, b: frame): bool => Id.equal(a.id, b.id);

/* Call context represented as a list of stack frames.
 * The head is the most recent (innermost) call. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type t = list(frame);

let equal = (a: t, b: t): bool => List.equal(equal_frame, a, b);

/* Also of the same functions, which an edit can change where the calls stay. */
let equal_with_functions = (a: t, b: t): bool =>
  List.equal(
    (f, g) =>
      equal_frame(f, g)
      && Option.equal(Id.equal, f.fn_def_id, g.fn_def_id)
      && Option.equal(String.equal, f.name, g.name),
    a,
    b,
  );

/* Project a call stack to ids. Prefer `equal` for equality checks; this is
 * for suffix/prefix comparisons that need a bare id list. */
let ids_of_stack = (cs: t): list(Id.t) =>
  List.map(~f=(f: frame) => f.id, cs);

/* Prepend an application's frame — used for perspective extension /
 * pinning when looking at a call without having entered it. `callee` is the
 * call's own frame when known (a call site's sample carries it), so the
 * frame names its function; otherwise the frame is nameless. */
let extend = (~callee: option(frame), app_id: Id.t, stack: t): t => [
  switch (callee) {
  | Some(f) when Id.equal(f.id, app_id) => f
  | Some(_)
  | None => {
      id: app_id,
      name: None,
      fn_def_id: None,
    }
  },
  ...stack,
];

/* Conceptually belongs to Sample.re, but lives here because Sample
 * depends on CallStack and observation events need it here. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type elided_value =
  | Opaque
  | Val(DHExp.t);

let add_entry = (stack: t, frame: frame): t => [frame, ...stack];

let empty: t = [];
