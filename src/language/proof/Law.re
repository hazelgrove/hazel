open Util;

/* A fact declared a law of a kind, `theorem name : kind = …`, is one the
 * prover uses on its own: a focus can select a run of a chain of an
 * `assoc` law's operator (`Occurrence.Chain`). */

/* What a law is about: a builtin operator, list append, or a function of a
 * pair. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type head =
  | Op(Operators.op_bin)
  | ListConcat
  | Fn(Var.t);

/* `e` as a head applied to two arguments, through parentheses. */
let rec split = (e: Exp.t): option((head, Exp.t, Exp.t)) =>
  switch (Exp.term_of(e)) {
  | Parens(inner) => split(inner)
  | BinOp(op, l, r) => Some((Op(op), l, r))
  | ListConcat(l, r) => Some((ListConcat, l, r))
  | Ap(Forward, f, args) =>
    switch (Exp.term_of(f), Exp.term_of(args)) {
    | (Var(name), Tuple([l, r])) => Some((Fn(name), l, r))
    | _ => None
    }
  | _ => None
  };

let join = (head: head, l: Exp.t, r: Exp.t): Exp.t =>
  Exp.fresh(
    switch (head) {
    | Op(op) => BinOp(op, l, r)
    | ListConcat => ListConcat(l, r)
    | Fn(f) => Ap(Forward, Exp.fresh(Var(f)), Exp.fresh(Tuple([l, r])))
    },
  );

/* Why a statement isn't a law of the kind it is declared. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type mismatch =
  | HasPremises
  | NotAssociativity;

/* The statement a law of `kind` makes, with `f` its head. */
let shape: LawKind.t => string =
  fun
  | Assoc => "forall a b c -> f(f(a, b), c) == f(a, f(b, c))";

let kind_names =
  LawKind.all
  |> List.map(~f=k => "`" ++ LawKind.to_string(k) ++ "`")
  |> String.concat(~sep=", ");

let mismatch_message = (kind: LawKind.t, mismatch: mismatch): string => {
  let name = "`" ++ LawKind.to_string(kind) ++ "`";
  switch (mismatch) {
  | HasPremises => "A " ++ name ++ " law has no premises"
  | NotAssociativity =>
    "A "
    ++ name
    ++ " law states `"
    ++ shape(kind)
    ++ "` for an operator or a function `f` of a pair"
  };
};

/* The variables the statement's `forall`s bind, and what they bind it in. */
let rec binders = (e: Exp.t): (list(Var.t), Exp.t) =>
  switch (Exp.term_of(e)) {
  | Parens(inner) => binders(inner)
  | Forall(p, body) =>
    let (xs, core) = binders(body);
    (Option.to_list(ProofSyntax.pat_to_name(p)) @ xs, core);
  | _ => ([], e)
  };

let rec is_implication = (e: Exp.t): bool =>
  switch (Exp.term_of(e)) {
  | Parens(inner) => is_implication(inner)
  | BinOp(Bool(Implies), _, _) => true
  | _ => false
  };

let rec equation = (e: Exp.t): option((Exp.t, Exp.t)) =>
  switch (Exp.term_of(e)) {
  | Parens(inner) => equation(inner)
  | BinOp(Poly(Equals), l, r) => Some((l, r))
  | _ => None
  };

/* `f(f(a, b), c) == f(a, f(b, c))` for distinct variables a, b and c bound
 * in `bound`, and the head f. */
let associativity = (~bound, l: Exp.t, r: Exp.t): option(head) => {
  open OptUtil.Syntax;
  let* (f1, ab, c) = split(l);
  let* (f2, a, b) = split(ab);
  let* (f3, a', bc) = split(r);
  let* (f4, b', c') = split(bc);
  let* names =
    [a, b, c, a', b', c']
    |> List.map(~f=ProofSyntax.exp_to_name)
    |> OptUtil.sequence;
  switch (names) {
  | [a, b, c, a', b', c'] =>
    let distinct =
      !String.equal(a, b) && !String.equal(b, c) && !String.equal(a, c);
    let bound =
      List.for_all([a, b, c], ~f=List.mem(bound, ~equal=String.equal));
    let same_heads = List.for_all([f2, f3, f4], ~f=equal_head(f1));
    distinct
    && bound
    && same_heads
    && String.equal(a, a')
    && String.equal(b, b')
    && String.equal(c, c')
      ? Some(f1) : None;
  | _ => None
  };
};

/* The head `prop` states the law of `kind` about. An `assoc` law is
 * `forall a b c -> f(f(a, b), c) == f(a, f(b, c))`, either way round. */
let recognize = (kind: LawKind.t, prop: Exp.t): result(head, mismatch) => {
  let (bound, core) = binders(prop);
  is_implication(core)
    ? Error(HasPremises)
    : (
      switch (kind) {
      | Assoc =>
        switch (equation(core)) {
        | Some((l, r)) =>
          switch (associativity(~bound, l, r), associativity(~bound, r, l)) {
          | (Some(head), _)
          | (None, Some(head)) => Ok(head)
          | (None, None) => Error(NotAssociativity)
          }
        | None => Error(NotAssociativity)
        }
      }
    );
};

/* What naming a fact `name` declares it. */
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type declaration =
  | Plain
  | Declared(LawKind.t)
  | UnknownKind(string)
  | Mismatch(LawKind.t, mismatch);

let declaration = (name: HypPat.t, prop: Exp.t): declaration =>
  switch (HypPat.kind(name)) {
  | None => Plain
  | Some(k) =>
    switch (LawKind.of_string(k)) {
    | None => UnknownKind(k)
    | Some(kind) =>
      switch (recognize(kind, prop)) {
      | Ok(_) => Declared(kind)
      | Error(mismatch) => Mismatch(kind, mismatch)
      }
    }
  };

/* The kind of law `name` makes `prop`, if it is one. */
let declared_kind = (name: HypPat.t, prop: Exp.t): option(LawKind.t) =>
  switch (declaration(name, prop)) {
  | Declared(kind) => Some(kind)
  | Plain
  | UnknownKind(_)
  | Mismatch(_) => None
  };
