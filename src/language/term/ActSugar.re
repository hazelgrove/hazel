/* The syntax of actions, as calls of the action
   builtins (BuiltinsAct), no term of its own:

     let p <- m in e    bind(m, fun p -> e)
     a[i]               get(cell(a, i))
     a[i] := v          set(cell(a, i), v)
     c := v             set(c, v)
     m; e               bind(m, fun _ -> e), where m is an action by its form (is_action); otherwise m; e is Seq,
                        which Statics elaborates as the bind when m is an action by its type, JS(T) or ST(s, T)

   MakeTerm builds these from the syntax's tiles (families LetBind, Index, Assign and CellJoin), the menhir parser the
   same from text (Parser.mly), and ExpToSegment prints them back as the syntax (view). The builtins are named by
   BuiltinFun, not Var: a get or set of the program's own does not change what the syntax means, and a call the syntax
   built is told from the same call written out by name, which prints as written. m; e is a bind applied Reverse (as
   x |> f is), so that it prints back as m; e and let _ <- m in e as itself. */

let builtin = (name: string): Exp.t => Exp.fresh(BuiltinFun(name));
let tuple = (es: list(Exp.t)): Exp.t =>
  Exp.fresh(Tuple(List.map(es, ~f=e => Grammar.Unlabeled(e))));
let fn = (p: Pat.t, e: Exp.t): Exp.t => Exp.fresh(Fun(p, e, None, None));

/* the builtins whose calls are actions */
let act_names = ["get", "set", "pure", "bind", "each", "fields"];

/* m is an action by its form: a call of an action builtin, by its name or the syntax's, or one in parentheses */
let rec is_action = (m: Exp.t): bool =>
  switch (Exp.term_of(m)) {
  | Parens(m) => is_action(m)
  | Ap(_, { term: Var(x) | BuiltinFun(x), _ }, _) =>
    List.mem(act_names, x, ~equal=String.equal)
  | _ => false
  };

/* let p <- m in e */
let let_bind = (p: Pat.t, m: Exp.t, e: Exp.t): Exp.term =>
  Ap(Forward, builtin("bind"), tuple([m, fn(p, e)]));

/* m; e, m an action */
let seq_bind = (m: Exp.t, e: Exp.t): Exp.term =>
  Ap(Reverse, builtin("bind"), tuple([m, fn(Pat.fresh(Wild), e)]));

/* the cell a[i] names */
let cell = (a: Exp.t, i: Exp.t): Exp.term =>
  Ap(Forward, builtin("cell"), tuple([a, i]));

/* a[i], read */
let index = (a: Exp.t, i: Exp.t): Exp.term =>
  Ap(Forward, builtin("get"), Exp.fresh(cell(a, i)));

/* c := v */
let assign = (c: Exp.t, v: Exp.t): Exp.term =>
  Ap(Forward, builtin("set"), tuple([c, v]));

/* cell(a, i), as the syntax builds it */
let cell_parts = (c: Exp.t): option((Exp.t, Exp.t)) =>
  switch (Exp.term_of(c)) {
  | Ap(
      Forward,
      { term: BuiltinFun("cell"), _ },
      { term: Tuple([Grammar.Unlabeled(a), Grammar.Unlabeled(i)]), _ },
    ) =>
    Some((a, i))
  | _ => None
  };

/* a[i] read: its cell, which a[i] := v writes */
let cell_of_index = (r: Exp.t): option(Exp.t) =>
  switch (Exp.term_of(r)) {
  | Ap(Forward, { term: BuiltinFun("get"), _ }, c) =>
    Option.map(cell_parts(c), ~f=_ => c)
  | _ => None
  };

/* A term as the syntax that builds it */
type view =
  | LetBind(Pat.t, Exp.t, Exp.t) /* p, m, e */
  | SeqBind(Exp.t, Exp.t) /* m, e */
  | Index(Exp.t, Exp.t) /* a, i */
  | AssignIndex(Exp.t, Exp.t, Exp.t, Exp.t) /* the cell a[i] names, a, i, v */
  | Assign(Exp.t, Exp.t); /* c, v (c not a[i]: set(a[i], v) is not printed as a[i] := v) */

let view = (e: Exp.t): option(view) =>
  switch (Exp.term_of(e)) {
  | Ap(
      Forward,
      { term: BuiltinFun("bind"), _ },
      {
        term:
          Tuple([
            Grammar.Unlabeled(m),
            Grammar.Unlabeled({ term: Fun(p, body, None, _), _ }),
          ]),
        _,
      },
    ) =>
    Some(LetBind(p, m, body))
  | Ap(
      Reverse,
      { term: BuiltinFun("bind"), _ },
      {
        term:
          Tuple([
            Grammar.Unlabeled(m),
            Grammar.Unlabeled({
              term: Fun({ term: Wild, _ }, body, None, _),
              _,
            }),
          ]),
        _,
      },
    )
      when is_action(m) =>
    Some(SeqBind(m, body))
  | Ap(Forward, { term: BuiltinFun("get"), _ }, c) =>
    switch (cell_parts(c)) {
    | Some((a, i)) => Some(Index(a, i))
    | None => None
    }
  | Ap(
      Forward,
      { term: BuiltinFun("set"), _ },
      { term: Tuple([Grammar.Unlabeled(c), Grammar.Unlabeled(v)]), _ },
    ) =>
    switch (cell_parts(c)) {
    | Some((a, i)) => Some(AssignIndex(c, a, i, v))
    | None => Option.is_some(cell_of_index(c)) ? None : Some(Assign(c, v))
    }
  | _ => None
  };

/* The places of the syntax's parts, for a printer's parentheses */
type place =
  | LetDef
  | LetBody
  | SeqLeft
  | SeqRight
  | IndexArray
  | IndexIndex
  | AssignLeft
  | AssignRight;

/* e (view(e) is Some) with its parts mapped, each told its place; the terms the syntax adds keep their annotations */
let map_parts =
    (~exp: (place, Exp.t) => Exp.t, ~pat: Pat.t => Pat.t, e: Exp.t): Exp.t => {
  let (term, rewrap) = Exp.unwrap(e);
  let re = (t: Exp.t, term: Exp.term): Exp.t => {
    let (_, rw) = Exp.unwrap(t);
    rw(term);
  };
  let map_cell = (c: Exp.t): Exp.t =>
    switch (Exp.term_of(c)) {
    | Ap(
        Forward,
        f,
        { term: Tuple([Grammar.Unlabeled(a), Grammar.Unlabeled(i)]), _ } as args,
      ) =>
      re(
        c,
        Ap(
          Forward,
          f,
          re(
            args,
            Tuple([
              Grammar.Unlabeled(exp(IndexArray, a)),
              Grammar.Unlabeled(exp(IndexIndex, i)),
            ]),
          ),
        ),
      )
    | _ => c
    };
  switch (view(e), term) {
  | (
      Some(LetBind(_)),
      Ap(
        d,
        f,
        { term: Tuple([Grammar.Unlabeled(m), Grammar.Unlabeled(fun_)]), _ } as args,
      ),
    ) =>
    switch (Exp.term_of(fun_)) {
    | Fun(p, body, t, n) =>
      rewrap(
        Ap(
          d,
          f,
          re(
            args,
            Tuple([
              Grammar.Unlabeled(exp(LetDef, m)),
              Grammar.Unlabeled(
                re(fun_, Fun(pat(p), exp(LetBody, body), t, n)),
              ),
            ]),
          ),
        ),
      )
    | _ => e
    }
  | (
      Some(SeqBind(_)),
      Ap(
        d,
        f,
        { term: Tuple([Grammar.Unlabeled(m), Grammar.Unlabeled(fun_)]), _ } as args,
      ),
    ) =>
    switch (Exp.term_of(fun_)) {
    | Fun(p, body, t, n) =>
      rewrap(
        Ap(
          d,
          f,
          re(
            args,
            Tuple([
              Grammar.Unlabeled(exp(SeqLeft, m)),
              Grammar.Unlabeled(
                re(fun_, Fun(p, exp(SeqRight, body), t, n)),
              ),
            ]),
          ),
        ),
      )
    | _ => e
    }
  | (Some(Index(_)), Ap(d, f, c)) => rewrap(Ap(d, f, map_cell(c)))
  | (
      Some(AssignIndex(_)),
      Ap(
        d,
        f,
        { term: Tuple([Grammar.Unlabeled(c), Grammar.Unlabeled(v)]), _ } as args,
      ),
    ) =>
    rewrap(
      Ap(
        d,
        f,
        re(
          args,
          Tuple([
            Grammar.Unlabeled(map_cell(c)),
            Grammar.Unlabeled(exp(AssignRight, v)),
          ]),
        ),
      ),
    )
  | (
      Some(Assign(_)),
      Ap(
        d,
        f,
        { term: Tuple([Grammar.Unlabeled(c), Grammar.Unlabeled(v)]), _ } as args,
      ),
    ) =>
    rewrap(
      Ap(
        d,
        f,
        re(
          args,
          Tuple([
            Grammar.Unlabeled(exp(AssignLeft, c)),
            Grammar.Unlabeled(exp(AssignRight, v)),
          ]),
        ),
      ),
    )
  | _ => e
  };
};
