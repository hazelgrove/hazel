/* Small readers and conversions of the syntax proofs are written in,
 * shared by the checker and the UI stepper. */

// Reading through wrappers

/* Looks through the wrappers that change neither what an expression
 * denotes nor what it names: the editor's parens and projectors,
 * ascriptions and closures. */
let unwrap = Exp.strip_wrappers(~ascriptions=true, ~closures=true);

// Views of a proposition, through parens, projectors and ascriptions

let shape = (e: Exp.t): Exp.term =>
  Exp.term_of(Exp.strip_wrappers(~ascriptions=true, e));

/* `forall p -> body` as `(p, body)`. */
let forall = (e: Exp.t): option((Pat.t, Exp.t)) =>
  switch (shape(e)) {
  | Forall(p, body) => Some((p, body))
  | _ => None
  };

/* `typfun a -> body` as `(a, body)`. */
let typfun = (e: Exp.t): option((TPat.t, Exp.t)) =>
  switch (shape(e)) {
  | TypFun(a, body, _) => Some((a, body))
  | _ => None
  };

/* `a ==> b` as `(a, b)`. */
let implication = (e: Exp.t): option((Exp.t, Exp.t)) =>
  switch (shape(e)) {
  | BinOp(Bool(Implies), a, b) => Some((a, b))
  | _ => None
  };

/* `a == b` as `(a, b)`. */
let equation = (e: Exp.t): option((Exp.t, Exp.t)) =>
  switch (shape(e)) {
  | BinOp(Poly(Equals), a, b) => Some((a, b))
  | _ => None
  };

/* `C(arg)` as `(C, arg)`. */
let constructor_ap = (e: Exp.t): option((string, Exp.t)) =>
  switch (shape(e)) {
  | Ap(Forward, c, arg) =>
    switch (shape(c)) {
    | Constructor(name, _) => Some((name, arg))
    | _ => None
    }
  | _ => None
  };

/* The name a bare variable spells: a cited rule or fact, a `with <var>`
 * binder, a variable to generalize. */
let exp_to_name = (e: Exp.t): option(Var.t) =>
  switch (unwrap(e) |> Exp.term_of) {
  | Var(name) => Some(name)
  | _ => None
  };

/* The variable a simple binder pattern binds. A destructuring pattern
 * binds no single name. */
let rec pat_to_name = (p: Pat.t): option(Var.t) =>
  switch (p |> Pat.term_of) {
  | Var(x) => Some(x)
  | Parens(p1)
  | Projector(_, p1)
  | Asc(p1, _) => pat_to_name(p1)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Wild
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Tuple(_)
  | Label(_)
  | TupLabel(_)
  | Add(_)
  | Standard(_)
  | Ap(_) => None
  };

/* What each variable of the irrefutable pattern `p` takes when `p`
 * matches `e`, where `e` spells out the pattern's tuples. */
let rec pattern_bindings =
        (p: Pat.t, e: Exp.t): option(list((Var.t, Exp.t))) =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _)
  | Standard(p, _) => pattern_bindings(p, e)
  | Var(x) => Some([(x, e)])
  | Wild => Some([])
  | Tuple(ps) =>
    switch (shape(e)) {
    | Tuple(es) when List.length(ps) == List.length(es) =>
      List.map2_exn(~f=pattern_bindings, ps, es)
      |> Util.OptUtil.sequence
      |> Option.map(~f=List.concat)
    | _ => None
    }
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | ExplicitNonlabel
  | Atom(_)
  | ListLit(_)
  | Constructor(_)
  | Cons(_)
  | Label(_)
  | TupLabel(_)
  | Add(_)
  | Ap(_) => None
  };

// Erasing theorems

let strip_theorems = (exp: Exp.t): Exp.t => {
  Exp.map_term(
    ~f_exp=
      (cont, exp) => {
        switch (exp |> Exp.term_of) {
        | Theorem(_, _, _, e2) => cont(e2)
        | _ => cont(exp)
        }
      },
    exp,
  );
};
