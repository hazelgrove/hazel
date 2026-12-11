open Util;

/* How steps' relations (`Relation`) combine, each way by a builtin law
 * (`Axioms.order_laws`, `Axioms.connective_laws`), stated for `<=`, `<`
 * and `==>` and read backwards for `>=`, `>` and `<==`:
 *   - `trans`: two steps in sequence;
 *   - `sub`: a relation that fits where another is expected;
 *   - `mono`: a step on an operand, as a step on the operation.
 * `==` needs no law for any of these, as a term can stand in anywhere for
 * one equal to it. Nor do `<==` and `==>` in sequence with themselves. */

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
  /* `Le` for a law of Int's order, `Implies` for one of a connective. */
  stated: Relation.t,
  /* The operation's step goes the other way to the operand's. */
  antitone: bool,
};

let mono: list(mono) = [
  {
    name: "add_mono_l",
    position: Left(Int(Plus)),
    stated: Le,
    antitone: false,
  },
  {
    name: "add_mono_r",
    position: Right(Int(Plus)),
    stated: Le,
    antitone: false,
  },
  {
    name: "sub_mono_l",
    position: Left(Int(Minus)),
    stated: Le,
    antitone: false,
  },
  {
    name: "sub_anti_r",
    position: Right(Int(Minus)),
    stated: Le,
    antitone: true,
  },
  {
    name: "neg_anti",
    position: Operand(Int(Minus)),
    stated: Le,
    antitone: true,
  },
  {
    name: "and_mono_l",
    position: Left(Bool(And)),
    stated: Implies,
    antitone: false,
  },
  {
    name: "and_mono_r",
    position: Right(Bool(And)),
    stated: Implies,
    antitone: false,
  },
  {
    name: "or_mono_l",
    position: Left(Bool(Or)),
    stated: Implies,
    antitone: false,
  },
  {
    name: "or_mono_r",
    position: Right(Bool(Or)),
    stated: Implies,
    antitone: false,
  },
  {
    name: "impl_anti_l",
    position: Left(Bool(Implies)),
    stated: Implies,
    antitone: true,
  },
  {
    name: "impl_mono_r",
    position: Right(Bool(Implies)),
    stated: Implies,
    antitone: false,
  },
  {
    name: "not_anti",
    position: Operand(Bool(Not)),
    stated: Implies,
    antitone: true,
  },
];

/* `r1 then r2` by a law stated as written, or read backwards. */
let by_law = (r1: Relation.t, r2: Relation.t): option(Relation.t) => {
  let stated = (r1, r2) =>
    List.find_map(trans, ~f=law =>
      Relation.equal(law.first, r1) && Relation.equal(law.second, r2)
        ? Some(law.result) : None
    );
  switch (stated(r1, r2)) {
  | Some(_) as r => r
  | None =>
    stated(Relation.flip(r2), Relation.flip(r1))
    |> Option.map(~f=Relation.flip)
  };
};

/* The relation of two steps in sequence, if they have one. */
let compose = (r1: Relation.t, r2: Relation.t): option(Relation.t) =>
  switch (r1, r2) {
  | (Equal, r)
  | (r, Equal) => Some(r)
  | (ImpliedBy, ImpliedBy) => Some(ImpliedBy)
  | (Implies, Implies) => Some(Implies)
  | (
      ImpliedBy | Implies | Le | Lt | Ge | Gt,
      ImpliedBy | Implies | Le | Lt | Ge | Gt,
    ) =>
    by_law(r1, r2)
  };

/* Whether a step by `actual` serves where `expected` is asked for. */
let fits = (actual: Relation.t, expected: Relation.t): bool => {
  let relates = (from, into) =>
    Relation.equal(from, actual) && Relation.equal(into, expected);
  let implication =
    Relation.equal(expected, ImpliedBy) || Relation.equal(expected, Implies);
  Relation.equal(actual, expected)
  || Relation.equal(actual, Equal)
  && implication
  || List.exists(sub, ~f=law =>
       relates(law.from, law.into)
       || relates(Relation.flip(law.from), Relation.flip(law.into))
     );
};

/* The relation an operation steps by when its operand at `position`
 * steps by `r`. A strict step lifts as the non-strict one (`le_of_lt`):
 * `a < b` needn't give `a + c < b + c` when `c` doesn't evaluate. */
let through = (position: position, r: Relation.t): option(Relation.t) => {
  open OptUtil.Syntax;
  let* law =
    List.find(mono, ~f=law => equal_position(law.position, position));
  let weak = Relation.non_strict(r);
  Relation.equal(weak, law.stated)
  || Relation.equal(Relation.flip(weak), law.stated)
    ? Some(law.antitone ? Relation.flip(weak) : weak) : None;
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

/* How a comparison `left stated right` steps when one side steps by `r`:
 * by `<==` where the new comparison gives the old, so in `a < c`,
 * `c >= b` makes `a < b` enough; by `==>` where the old gives the new. */
let at_comparison =
    (stated: Relation.t, ~on_left: bool, r: Relation.t): option(Relation.t) => {
  let gives = (first, second) =>
    Option.exists(compose(first, second), ~f=c => fits(c, stated));
  let (implied_by, implies) =
    on_left
      ? (gives(r, stated), gives(Relation.flip(r), stated))
      : (gives(stated, Relation.flip(r)), gives(stated, r));
  switch (implied_by, implies) {
  | (true, _) => Some(ImpliedBy)
  | (false, true) => Some(Implies)
  | (false, false) => None
  };
};

/* A step on part of a goal as a step on the whole. `path` is the nodes
 * the part is in, innermost first, each with its child that holds the
 * part. A step lifts through the operations `mono` has laws for, through
 * a comparison (`at_comparison`), and through `forall`, as it holds for
 * every value of the binder. Fails with the node no law lifts the step
 * out of. */
let rec lift =
        (r: Relation.t, path: list((Exp.t, Exp.t)))
        : Result.t(Relation.t, Exp.t) =>
  switch (r, path) {
  | (_, [])
  | (Equal, _) => Ok(r)
  | (ImpliedBy | Implies | Le | Lt | Ge | Gt, [(parent, child), ...outer]) =>
    let is_child = (e: Exp.t) =>
      Id.equal(Exp.rep_id(e), Exp.rep_id(child));
    let lifted = r =>
      r |> Option.value_map(~default=Error(parent), ~f=r => lift(r, outer));
    switch (Exp.term_of(parent)) {
    | Parens(_)
    | Forall(_) => lift(r, outer)
    | BinOp(op, left, _) =>
      switch (comparison(op)) {
      | Some(stated) =>
        lifted(at_comparison(stated, ~on_left=is_child(left), r))
      | None => lifted(through(is_child(left) ? Left(op) : Right(op), r))
      }
    | UnOp(op, _) => lifted(through(Operand(op), r))
    | _ => Error(parent)
    };
  };

/* The relation a step on the part needs for the whole to step by a
 * relation that fits `expected`, if one does. */
let needed =
    (path: list((Exp.t, Exp.t)), expected: Relation.t): option(Relation.t) =>
  List.find([Relation.Le, Ge, ImpliedBy, Implies], ~f=r =>
    switch (lift(r, path)) {
    | Ok(lifted) => fits(lifted, expected)
    | Error(_) => false
    }
  );

/* The laws a proof can use in a scope (`Law`): the facts declared a law
 * and reachable by their name, then the builtin ones. */

[@deriving (show({with_path: false}), sexp, yojson)]
type law = {
  name: string,
  head: Law.head,
};

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {assoc: list(law)};

/* The builtin operators' assoc laws. Float arithmetic has none, as it
 * rounds, and neither has Nat's `-`, which stops at 0. */
let builtin_assoc: list(law) =
  List.map(
    ~f=
      ((name, head)) =>
        {
          name,
          head,
        },
    [
      ("and_assoc", Law.Op(Bool(And))),
      ("or_assoc", Op(Bool(Or))),
      ("int_add_assoc", Op(Int(Plus))),
      ("int_mul_assoc", Op(Int(Times))),
      ("sint_add_assoc", Op(SInt(Plus))),
      ("sint_mul_assoc", Op(SInt(Times))),
      ("nat_add_assoc", Op(Nat(Plus))),
      ("nat_mul_assoc", Op(Nat(Times))),
      ("string_concat_assoc", Op(String(Concat))),
      ("list_concat_assoc", ListConcat),
    ],
  );

/* The laws every scope has, for an editor that doesn't know its scope's. */
let builtin: t = {assoc: builtin_assoc};

let of_proof_ctx = (ctx: ProofCtx.t): t => {
  assoc:
    List.filter_map(ctx, ~f=(entry: ProofCtx.entry) =>
      switch (entry.kind) {
      | Some(Assoc) when !entry.is_captured && !entry.is_shadowed =>
        Law.recognize(Assoc, entry.exp)
        |> Result.ok
        |> Option.map(~f=head =>
             {
               name: entry.name,
               head,
             }
           )
      | Some(Assoc)
      | None => None
      }
    )
    @ builtin_assoc,
};

let of_ctx = (ctx: SemanticCtx.t): t =>
  of_proof_ctx(
    ProofCtx.of_theorem_ctx(
      ~builtins=[],
      ~captured=ctx.captured,
      SemanticCtx.get_ctx(ctx),
    ),
  );

/* The nearest law saying `head` is associative. */
let assoc = (laws: t, head: Law.head): option(law) =>
  List.find(laws.assoc, ~f=law => Law.equal_head(law.head, head));
