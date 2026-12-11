open Util;

/*
     This module is a combination of a Ctx.t and a ClosureEnvironment.t
     It is used in places where we need to associate both types and values
     with variables, such as in the stepper.

     Hypotheses live only in the theorem namespace of `ctx`
     (`Ctx.TheoremEntry`), never in `env`. Goals and facts name the
     program's definitions, and `env` is what those names mean
     (`Definitions`).
 */

/* What checking a theorem's proof found, for the proofs that cite it. */
[@deriving (show({with_path: false}), sexp, yojson)]
type verdict =
  | Proven
  /* Neither proven nor refuted, or proven only modulo open obligations:
   * a proof citing it rests on its statement. */
  | Unfinished
  | Refuted;

[@deriving (show({with_path: false}), sexp, yojson)]
type t = {
  ctx: Ctx.t,
  env: Environment.t(Exp.t),
  /* The verdicts of the theorems checked before this proof, by the id of
     the name each binds. A hypothesis has none. */
  verdicts: list((Id.t, verdict)),
  /* Theorems in `ctx` that are about a variable since rebound by the
   * program, which `ctx` has no binder for, each with the rebound
   * variables it mentions. */
  captured: list((Id.t, list(Var.t))),
  /* Variables that may stand for an unfinished computation rather than
   * a value: those a `fun` of the goal binds, when a focus rewrites
   * under it. β contracts a lambda at any argument, so its parameter can
   * receive a diverging one, and a step that is sound only on values
   * (an `algebra` unknown, a split, an instantiation) must refuse it.
   * Rebinding a name removes it. */
  unevaluated: list(Var.t),
};

let of_ctx_and_env = (~captured=[], ctx: Ctx.t, env: Environment.t(Exp.t)): t => {
  ctx,
  env,
  verdicts: [],
  captured,
  unevaluated: [],
};

/* `t` with the types, constructors and variables of `typing` under its
 * own entries, for typing an expression in its scope. The facts stay
 * `t`'s. */
let with_typing = (typing: Ctx.t, t: t): t => {
  ...t,
  ctx: {
    ...t.ctx,
    entries:
      t.ctx.entries
      @ List.filter(
          ~f=
            fun
            | Ctx.TheoremEntry(_) => false
            | VarEntry(_)
            | ConstructorEntry(_)
            | TVarEntry(_)
            | LivelitEntry(_) => true,
          typing.entries,
        ),
  },
};

let with_verdicts = (verdicts: list((Id.t, verdict)), t: t): t => {
  ...t,
  verdicts,
};

let map_ctx = (f: Ctx.t => Ctx.t, t: t): t => {
  ...t,
  ctx: f(t.ctx),
};

/* The verdict of the theorem with this id, None for a hypothesis. */
let verdict = (t: t, id: Id.t): option(verdict) =>
  List.Assoc.find(t.verdicts, id, ~equal=Id.equal);

/* The verdict of the theorem `name` cites, None for a hypothesis or an
   axiom. */
let cited_verdict = (t: t, name: Var.t): option(verdict) =>
  Ctx.lookup_theorem(t.ctx, name)
  |> Option.bind(_, ~f=(e: Ctx.theorem_entry) => verdict(t, e.id));

/* `ctx` with the variables `pat` binds, at their types when `pat` has type
   `ty`. `None` when `pat` can't have that type. */
let bind_pattern = (pat: Pat.t, ty: Typ.t, ctx: Ctx.t): option(Ctx.t) => {
  open OptUtil.Syntax;
  let rec var_entries = (pat: Pat.t, ty: Typ.t): option(list(Ctx.entry)) => {
    let labelled_inner =
      switch (Typ.term_of(ty)) {
      | TupLabel(_, inner) => Some(inner)
      | Unknown(_)
      | Atom(_)
      | DrvQuoteTy(_)
      | Var(_)
      | List(_)
      | Arrow(_)
      | Sum(_)
      | Prod(_)
      | ExplicitNonlabel
      | Label(_)
      | Parens(_)
      | Projector(_)
      | Rec(_)
      | Poly(_)
      | ProdProjection(_)
      | ProdExtension(_)
      | Sig(_) => None
      };
    let unlabelled = Option.value(labelled_inner, ~default=ty);
    switch (Pat.term_of(pat)) {
    | Var(name) =>
      Some([
        Ctx.VarEntry({
          name,
          id: Id.invalid,
          typ: unlabelled,
          custom_statics: None,
        }),
      ])
    | Label(name) =>
      Typ.equal(unlabelled, Label(name) |> Typ.temp) ? Some([]) : None
    | ExplicitNonlabel => None
    | TupLabel({term: ExplicitNonlabel, _}, p) => var_entries(p, unlabelled)
    | TupLabel(_, p) =>
      switch (labelled_inner) {
      | Some(inner)
          when
            LabeledTuple.has_same_labels(
              Pat.match_tup_label(pat),
              Typ.match_tup_label(ty),
            ) =>
        var_entries(p, inner)
      | Some(_) => None
      | None => var_entries(p, ty)
      }
    | Tuple(ps) =>
      let (ps, tys) =
        MatchedTyp.prod(ctx, ps, Pat.match_tup_label, unlabelled, (name, p) =>
          TupLabel(Label(name) |> Pat.fresh, p) |> Pat.fresh
        );
      let+ entries =
        List.map2_exn(ps, tys, ~f=var_entries) |> OptUtil.sequence;
      List.concat(entries);
    | Cons(hd, tl) =>
      let* elem = MatchedTyp.list_strict(ctx, unlabelled);
      let* hd = var_entries(hd, elem);
      let+ tl = var_entries(tl, List(elem) |> Typ.temp);
      hd @ tl;
    | Add(p1, p2) =>
      let* l1 = var_entries(p1, unlabelled);
      let+ l2 = var_entries(p2, unlabelled);
      l1 @ l2;
    | ListLit(ps) =>
      let* elem = MatchedTyp.list_strict(ctx, unlabelled);
      let+ entries =
        List.map(ps, ~f=p => var_entries(p, elem)) |> OptUtil.sequence;
      List.concat(entries);
    | Ap(ctr, arg) =>
      let* name = Pat.ctr_name(ctr);
      let* ctrs = Typ.get_sum_constructors(ctx, unlabelled);
      let* arg_ty = ConstructorMap.get_entry(name, ctrs) |> Option.join;
      var_entries(arg, arg_ty);
    | EmptyHole
    | Wild
    | Invalid(_)
    | MultiHole(_) => Some([])
    | Parens(p)
    | Projector(_, p)
    | Standard(p, _) => var_entries(p, unlabelled)
    | Atom(c) =>
      Typ.equal(unlabelled, Atom(Atom.cls_of_t(c)) |> Typ.temp)
        ? Some([]) : None
    | Constructor(_) => Some([]) // TODO: check the constructor against `ty`
    | Asc(p, asc) => var_entries(p, asc)
    };
  };
  let+ entries = var_entries(pat, ty);
  List.fold_left(entries, ~init=ctx, ~f=Ctx.extend);
};

/* `t` with the variables `pattern` binds, as binders over standard
 * values. */
let add_from_pattern =
    ({ctx, env, _} as t: t, pattern: Pat.t, pat_typ: Typ.t) => {
  let names = pattern |> Pat.bindings |> Binding.variable_names;
  let ctx =
    bind_pattern(pattern, pat_typ, ctx) |> Option.value(~default=ctx);
  let env =
    List.fold_left(
      ~f=Environment.extend,
      ~init=env,
      List.map(~f=v => (v, Exp.fresh(Var(v))), names),
    );
  {
    ...t,
    ctx,
    env,
    unevaluated:
      List.filter(
        ~f=x => !List.mem(names, x, ~equal=String.equal),
        t.unevaluated,
      ),
  };
};

/* Whether `x` is a binder over standard values: one bound to itself that
 * isn't possibly unevaluated. A definition isn't a binder: the
 * standardness routine judges it by its value. */
let is_standard = (t: t, x: Var.t): bool =>
  switch (Environment.lookup(t.env, x)) {
  | Some({term: Var(y), _}) =>
    String.equal(x, y) && !List.mem(t.unevaluated, x, ~equal=String.equal)
  | Some(_)
  | None => false
  };

/* `t` with `names` marked as possibly unevaluated (`unevaluated`). */
let mark_unevaluated = (names: list(Var.t), t: t): t => {
  ...t,
  unevaluated: names @ t.unevaluated,
};

/* The first possibly-unevaluated variable free in `e`, if any. */
let unevaluated_in = (t: t, e: Exp.t): option(Var.t) =>
  List.find(~f=x => Exp.occurs_free_any([x], e), t.unevaluated);

/* A hypothesis goes only in the theorem namespace: not in the variable
   namespace (no `Ctx.VarEntry`, so its name is free as far as the
   statics are concerned) and not in `env` (it is not a value, so
   substitution and evaluation never see it).

   The name is used as given, never freshened: an inner `case_eq`
   shadows the outer one rather than becoming `case_eq'`. Citation
   resolves innermost-first because `Ctx.extend` prepends and
   `Ctx.lookup_theorem` takes the first match. To keep a shadowed fact
   citable, name it at introduction (`assume h = e`, `have h = e`)
   or re-bind it with `alias h = <fact> => ...`. */
let add_hypothesis = (t: t, name: Var.t, hyp: Exp.t): (t, Binding.t) => {
  let id = Id.mk();
  (
    {
      ...t,
      ctx:
        Ctx.extend_theorem(
          t.ctx,
          {
            name,
            id,
            prop: Some(hyp),
          },
        ),
    },
    {
      id,
      name,
    },
  );
};

/* The variables the theorem with this id mentions that the program has
   rebound since it was stated, or none if it is not captured. */
let rebound = (t: t, id: Id.t): list(Var.t) =>
  List.Assoc.find(t.captured, id, ~equal=Id.equal)
  |> Option.value(~default=[]);

/* The facts in this scope, innermost first: the theorem-namespace entries
   whose statement is known, split into those a step can cite and the
   captured ones, which are about a binding the program has since
   replaced. Built-in axioms (`prop: None`) are supplied separately as
   `Axioms.v` rule builtins. */
let facts_by_capture =
    (t: t): (list((Var.t, Id.t, Exp.t)), list((Var.t, Id.t, Exp.t))) =>
  Ctx.get_theorem_entries(t.ctx)
  |> List.filter_map(~f=(e: Ctx.theorem_entry) =>
       Option.map(e.prop, ~f=prop => (e.name, e.id, prop))
     )
  |> List.partition_tf(~f=((_, id, _)) => List.is_empty(rebound(t, id)));

let facts = (t: t) => fst(facts_by_capture(t));
let captured_facts = (t: t) => snd(facts_by_capture(t));

/* The statement of the fact `name` cites, the nearest theorem-namespace
   entry of that name, or the variables it mentions that the program has
   rebound since, if it is captured. A captured entry still hides the
   outer ones of its name. */
let lookup_fact = (t: t, name: Var.t): option(result(Exp.t, list(Var.t))) =>
  switch (Ctx.lookup_theorem(t.ctx, name)) {
  | Some({id, prop: Some(prop), _}) =>
    switch (rebound(t, id)) {
    | [] => Some(Ok(prop))
    | names => Some(Error(names))
    }
  | Some({prop: None, _})
  | None => None
  };

let get_ctx = (t: t): Ctx.t => t.ctx;
let get_env = (t: t): Environment.t(Exp.t) => t.env;
