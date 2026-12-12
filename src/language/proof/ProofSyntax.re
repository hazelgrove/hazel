/* Small readers and conversions of the syntax proofs are written in,
 * shared by the checker, its definedness analyses and the UI stepper. */

// Reading through wrappers

/* Looks through the wrappers that change neither what an expression
 * denotes nor what it names: the editor's parens and projectors,
 * ascriptions and closures. */
let rec unwrap = (e: Exp.t): Exp.t =>
  switch (e |> Exp.term_of) {
  | Parens(inner)
  | Projector(_, inner)
  | Asc(inner, _)
  | Closure(_, inner) => unwrap(inner)
  | _ => e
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
  | Asc(p1, _) => pat_to_name(p1)
  | _ => None
  };

/* What each variable of the irrefutable pattern `p` takes when `p`
 * matches `e`, where `e` spells out the pattern's tuples. */
let rec pattern_bindings =
        (p: Pat.t, e: Exp.t): option(list((Var.t, Exp.t))) =>
  switch (Pat.term_of(p), Exp.term_of(e)) {
  | (Parens(p) | Asc(p, _) | Standard(p, _), _) => pattern_bindings(p, e)
  | (_, Parens(e)) => pattern_bindings(p, e)
  | (Var(x), _) => Some([(x, e)])
  | (Wild, _) => Some([])
  | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
    List.map2_exn(~f=pattern_bindings, ps, es)
    |> Util.OptUtil.sequence
    |> Option.map(~f=List.concat)
  | _ => None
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
