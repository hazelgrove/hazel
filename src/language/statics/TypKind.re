open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t =
  | Unknown /* unconstrained — used for unbound type variables and
              wherever we'd otherwise have to assume a kind without
              evidence; consistent with every other kind. */
  | Type
  | Arrow(list(t), t);

/* Two kinds are *consistent* if they could have the same shape under
   some refinement of `Unknown`s. `Unknown` is consistent with anything;
   everything else is consistent only with itself (modulo recursing
   into `Arrow`'s slots). */
let rec consistent = (k1: t, k2: t): bool =>
  switch (k1, k2) {
  | (Unknown, Unknown | Type | Arrow(_, _))
  | (Type | Arrow(_, _), Unknown) => true
  | (Type, Type) => true
  | (Type, Arrow(_, _))
  | (Arrow(_, _), Type) => false
  | (Arrow(args1, r1), Arrow(args2, r2)) =>
    List.length(args1) == List.length(args2)
    && List.for_all2_exn(args1, args2, ~f=consistent)
    && consistent(r1, r2)
  };

let arrows = (args: list(t), result: t): t =>
  switch (args) {
  | [] => result
  | [_, ..._] => Arrow(args, result)
  };

/* The kind of one application of a callee of kind [fn_kind] to argument
   slots [slots], consuming the entire argument list of a tuple-arrow kind
   in one step. A slot is Some for a supplied argument, or None for a
   deferred one (`_` in `T(String, _)`): the application then has the
   arrow kind of its deferred slots, `Type -> r` for one and
   `(Type, Type) -> r` for two, taking them in order. The callee and the
   arity alone determine it, whatever kinds the supplied arguments have:
   an ill-kinded argument is marked where it is written, and the
   application around it (`Result(Option, _) :: Type -> Type`) is no less
   a type function for it. Where the callee is no type function or takes
   another number of arguments, the application is marked itself and its
   kind is unknown, so that nothing it is part of (`Int(_)(Bool)`, an
   alias of it) is marked again for it. `Unknown` callee absorbs any
   number of arguments. */
let apply_slots_kind = (fn_kind: t, slots: list(option('a))): t =>
  switch (fn_kind) {
  | Unknown
  | Type => Unknown
  | Arrow(expected, result) =>
    List.length(expected) == List.length(slots)
      ? arrows(
          List.filter_map(slots, ~f=slot =>
            Option.is_none(slot) ? Some(Type) : None
          ),
          result,
        )
      : Unknown
  };

/* [apply_slots_kind] of a well-kinded application, None for an
   ill-kinded one: an arity mismatch (supplied and deferred slots
   together), a supplied argument of the wrong kind, or a callee of kind
   `Type`, which is not callable. */
let apply_slots = (fn_kind: t, slots: list(option(t))): option(t) =>
  switch (fn_kind) {
  | Unknown => Some(Unknown)
  | Type => None
  | Arrow(expected, _) =>
    List.length(expected) == List.length(slots)
    && List.for_all2_exn(expected, slots, ~f=(expected, slot) =>
         Option.for_all(slot, ~f=consistent(expected))
       )
      ? Some(apply_slots_kind(fn_kind, slots)) : None
  };

let of_param_count = (count: int): t =>
  arrows(List.init(count, ~f=_ => Type), Type);

let rec to_string = (kind: t): string =>
  switch (kind) {
  | Unknown => "?"
  | Type => "Type"
  | Arrow([], result) => to_string(result)
  | Arrow([arg], result) =>
    let arg_str = to_string(arg);
    let arg_str =
      switch (arg) {
      | Arrow(_, _) => "(" ++ arg_str ++ ")"
      /* `->` is the only infix form of a kind, so no other argument can
         reassociate without parentheses. */
      | _ => arg_str
      };
    arg_str ++ " -> " ++ to_string(result);
  | Arrow(args, result) =>
    "("
    ++ String.concat(~sep=", ", List.map(~f=to_string, args))
    ++ ") -> "
    ++ to_string(result)
  };

let rec example_application = (~name: string, kind: t): string =>
  switch (kind) {
  | Unknown
  | Type => name
  | Arrow(args, result) =>
    let args = String.concat(~sep=", ", List.map(args, ~f=_ => "Int"));
    example_application(~name=name ++ "(" ++ args ++ ")", result);
  };

/* A type name may be applied several times before its result must
   have the kind required by its surroundings. */
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type use =
  | Expect(t)
  | Apply(list(option(t)), use);

let rec fits = (use, kind) =>
  switch (use) {
  | Expect(expected) => consistent(expected, kind)
  | Apply(slots, outer) =>
    Option.exists(apply_slots(kind, slots), ~f=fits(outer))
  };
