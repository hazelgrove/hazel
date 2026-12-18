open Util;

/* How steps' relations (`Relation`) combine, each way by a builtin law of
 * Int's order (`Axioms.order_laws`), stated for `<=` and `<` and read
 * backwards for `>=` and `>`:
 *   - `trans`: two steps in sequence;
 *   - `sub`: a relation that fits where another is expected;
 *   - `mono`: a step on an operand, as a step on the operation.
 * `==` needs no law for any of these, as a term can stand in anywhere for
 * one equal to it. Nor does `<==` in sequence with itself. */

type trans = {
  name: string,
  first: Relation.t,
  second: Relation.t,
  result: Relation.t,
};

let trans: list(trans) = [
  {
    name: "le_trans",
    first: Le,
    second: Le,
    result: Le,
  },
  {
    name: "le_lt_trans",
    first: Le,
    second: Lt,
    result: Lt,
  },
  {
    name: "lt_le_trans",
    first: Lt,
    second: Le,
    result: Lt,
  },
  {
    name: "lt_trans",
    first: Lt,
    second: Lt,
    result: Lt,
  },
];

type sub = {
  name: string,
  from: Relation.t,
  into: Relation.t,
};

let sub: list(sub) = [
  {
    name: "le_of_eq",
    from: Equal,
    into: Le,
  },
  {
    name: "le_of_lt",
    from: Lt,
    into: Le,
  },
];

/* Where in an operation the operand is. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type position =
  | Left(Operators.op_bin)
  | Right(Operators.op_bin)
  | Operand(Operators.op_un);

type mono = {
  name: string,
  position,
  /* The operation's step goes the other way to the operand's. */
  antitone: bool,
};

let mono: list(mono) = [
  {
    name: "add_mono_l",
    position: Left(Int(Plus)),
    antitone: false,
  },
  {
    name: "add_mono_r",
    position: Right(Int(Plus)),
    antitone: false,
  },
  {
    name: "sub_mono_l",
    position: Left(Int(Minus)),
    antitone: false,
  },
  {
    name: "sub_anti_r",
    position: Right(Int(Minus)),
    antitone: true,
  },
  {
    name: "neg_anti",
    position: Operand(Int(Minus)),
    antitone: true,
  },
];

/* `r1 then r2` by a law stated as written, or read backwards. */
let by_law = (r1: Relation.t, r2: Relation.t): option(Relation.t) => {
  open OptUtil.Syntax;
  let stated = (r1, r2) =>
    List.find_map(trans, ~f=law =>
      Relation.equal(law.first, r1) && Relation.equal(law.second, r2)
        ? Some(law.result) : None
    );
  switch (stated(r1, r2)) {
  | Some(_) as r => r
  | None =>
    let* back1 = Relation.flip(r1);
    let* back2 = Relation.flip(r2);
    let* r = stated(back2, back1);
    Relation.flip(r);
  };
};

/* The relation of two steps in sequence, if they have one. */
let compose = (r1: Relation.t, r2: Relation.t): option(Relation.t) =>
  switch (r1, r2) {
  | (Equal, r)
  | (r, Equal) => Some(r)
  | (ImpliedBy, ImpliedBy) => Some(ImpliedBy)
  | (ImpliedBy | Le | Lt | Ge | Gt, ImpliedBy | Le | Lt | Ge | Gt) =>
    by_law(r1, r2)
  };

/* Whether a step by `actual` serves where `expected` is asked for. */
let fits = (actual: Relation.t, expected: Relation.t): bool => {
  let backwards = (law: sub) =>
    switch (Relation.flip(law.from), Relation.flip(law.into)) {
    | (Some(from), Some(into)) =>
      Relation.equal(from, actual) && Relation.equal(into, expected)
    | (None, _)
    | (_, None) => false
    };
  Relation.equal(actual, expected)
  || Relation.equal(actual, Equal)
  && Relation.equal(expected, ImpliedBy)
  || List.exists(sub, ~f=law =>
       Relation.equal(law.from, actual)
       && Relation.equal(law.into, expected)
       || backwards(law)
     );
};

/* The relation an operation steps by when its operand at `position`
 * steps by `r`. A strict step lifts as the non-strict one (`le_of_lt`):
 * `a < b` needn't give `a + c < b + c` when `c` doesn't evaluate. */
let through = (position: position, r: Relation.t): option(Relation.t) => {
  open OptUtil.Syntax;
  let* law =
    List.find(mono, ~f=law => equal_position(law.position, position));
  let* weak =
    switch (r) {
    | Le
    | Lt => Some(Relation.Le)
    | Ge
    | Gt => Some(Ge)
    | Equal
    | ImpliedBy => None
    };
  law.antitone ? Relation.flip(weak) : Some(weak);
};

let comparison: Operators.op_bin => option(Relation.t) =
  fun
  | Int(op) => Relation.of_comparison(op)
  | SInt(_)
  | Nat(_)
  | Float(_)
  | Bool(_)
  | String(_)
  | Poly(_) => None;

/* A step on part of a goal as a step on the whole. `path` is the nodes
 * the part is in, innermost first, each with its child that holds the
 * part. An order step lifts through `+`, `-` and negation, then through a
 * comparison to `<==`: in `a < c`, `c >= b` makes `a < b` enough. Fails
 * with the node no law lifts the step out of. */
let rec lift =
        (r: Relation.t, path: list((Exp.t, Exp.t)))
        : Result.t(Relation.t, Exp.t) =>
  switch (r, path) {
  | (_, [])
  | (Equal, _) => Ok(r)
  | (ImpliedBy | Le | Lt | Ge | Gt, [(parent, child), ...outer]) =>
    let fails = Error(parent);
    let is_child = (e: Exp.t) =>
      Id.equal(Exp.rep_id(e), Exp.rep_id(child));
    let lifted = r =>
      r |> Option.value_map(~default=fails, ~f=r => lift(r, outer));
    switch (Exp.term_of(parent)) {
    | Parens(_) => lift(r, outer)
    | BinOp(op, left, _) =>
      switch (comparison(op)) {
      /* `left stated right`, with the part stepping by `r`. */
      | Some(stated) =>
        let composed =
          is_child(left)
            ? compose(r, stated)
            : Option.bind(Relation.flip(r), ~f=back => compose(stated, back));
        switch (composed) {
        | Some(c) when fits(c, stated) => lift(ImpliedBy, outer)
        | Some(_)
        | None => fails
        };
      | None => lifted(through(is_child(left) ? Left(op) : Right(op), r))
      }
    | UnOp(op, _) => lifted(through(Operand(op), r))
    | _ => fails
    };
  };

/* The order relation a step on the part needs for the whole to step by
 * a relation that fits `expected`, if one does. */
let needed =
    (path: list((Exp.t, Exp.t)), expected: Relation.t): option(Relation.t) =>
  List.find([Relation.Le, Ge], ~f=r =>
    switch (lift(r, path)) {
    | Ok(lifted) => fits(lifted, expected)
    | Error(_) => false
    }
  );
