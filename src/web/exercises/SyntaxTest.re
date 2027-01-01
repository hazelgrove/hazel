open Language;
open Util;

/*
  These are the syntax test functions used for the syntax validation
  section of the exercises. The syntax tests are designed to
  ensure that the user implementation satisfies certain syntax properties
  e.g. tail recursive function or variable usage.
 */

[@deriving (show({ with_path: false }), sexp, yojson)]
type syntax_result = {
  results: list(bool),
  percentage: float,
};

/*
  Helper function used in the function find_fn which takes the
  pattern (upat) and the definition (def) of a let expression and
  collects functions in def that are bound to variable name in
  upat. Example: for the expression "let (a,b) = (fun x -> x+1, 41) in"
  if name="a", then l=[fun x -> x+1]
 */
let rec find_in_let =
        (name: string, upat: Pat.t, def: Exp.t, l: list(Exp.t)): list(Exp.t) => {
  let (upat, def) = SugaredLet.desugar(upat, def);
  switch (upat.term, def.term) {
  | (Parens(up), Parens(ue))
  | (Projector(_, up), Projector(_, ue)) => find_in_let(name, up, ue, l)
  | (Parens(up), _)
  | (Projector(_, up), _) => find_in_let(name, up, def, l)
  | (_, Asc(ue, _))
  | (_, Parens(ue))
  | (_, Projector(_, ue)) => find_in_let(name, upat, ue, l)
  | (Asc(up, _), _) => find_in_let(name, up, def, l)
  | (Var(x), Fun(_) | TypFun(_)) => String.equal(x, name) ? [def, ...l] : l
  | (
      Tuple([Labeled(_, { term: Label(lp), _ }, up)]),
      Tuple([Labeled(_, { term: Label(le), _ }, ue)]),
    )
      when String.equal(lp, le) =>
    find_in_let(name, up, ue, l)
  /* Statics lifts a definition without a one-entry tuple pattern's label into
     that tuple, so all of the definition goes to the entry. */
  | (Tuple([Labeled(_, { term: Label(_), _ }, up)]), _) =>
    find_in_let(name, up, def, l)
  | (Tuple(pl), Tuple(ul)) =>
    if (List.length(pl) != List.length(ul)) {
      l;
    } else {
      /* Pair the entries as statics does: by label, the rest in order. */
      let ul =
        TupleEntry.arrange(
          ~place=TupleEntry.term_claim,
          ~entry=TupleEntry.term_claim,
          pl,
          ul,
        );
      List.fold2_exn(pl, ul, ~init=l, ~f=(acc, up, ue) =>
        find_in_let(name, TupleEntry.value(up), TupleEntry.value(ue), acc)
      );
    }
  | (Var(_), _)
  | (TypeParams(_), _)
  | (Tuple(_), _)
  | (
      EmptyHole | Wild | Invalid(_) | MultiHole(_) | Atom(_) | LabelLit(_) |
      ListLit(_) |
      Qualified(_) |
      Constructor(_) |
      Cons(_) |
      Ap(_, _),
      _,
    ) => l
  };
};

/*
 Find any function expressions in uexp that are bound to variable name
 */
let rec find_fn = (name: string, uexp: Exp.t, l: list(Exp.t)): list(Exp.t) => {
  switch (uexp.term) {
  | Let(up, def, body) =>
    l |> find_in_let(name, up, def) |> find_fn(name, body)
  | Theorem(_, _, body) => l |> find_fn(name, body)
  | ListLit((ul, _)) =>
    List.fold(ul, ~init=l, ~f=(acc, u1) => {find_fn(name, u1, acc)})
  | Tuple(entries) =>
    let ul = List.map(~f=TupleEntry.value, entries);
    List.fold(ul, ~init=l, ~f=(acc, u1) => {find_fn(name, u1, acc)});
  | TypFun(_, body, _)
  | FixF(_, body, _)
  | Fun(_, body, _, _) => l |> find_fn(name, body)
  | Forall(_, body) => l |> find_fn(name, body)
  | TypAp(u1, _)
  | Dot(u1, _)
  | Parens(u1)
  | Projector(_, u1)
  | Asc(u1, _)
  | UnOp(_, u1)
  | TyAlias(_, _, u1)
  | Use(_, u1)
  | Test(u1)
  | HintedTest(u1, _)
  | Closure(_, u1)
  | Filter(_, u1) => l |> find_fn(name, u1)
  | Ap(_, u1, u2)
  | Seq(u1, u2)
  | Cons(u1, u2, _)
  | TupleExtension(u1, u2)
  | ListConcat(u1, u2, _)
  | BinOp(_, u1, u2) => l |> find_fn(name, u1) |> find_fn(name, u2)
  | If(u1, u2, u3) =>
    l |> find_fn(name, u1) |> find_fn(name, u2) |> find_fn(name, u3)
  | DeferredAp(fn, args) =>
    l
    |> find_fn(name, fn)
    |> List.fold(args, ~init=_, ~f=(l, u) =>
         find_fn(name, TupleEntry.value(u), l)
       )
  | Match(u1, ul) =>
    List.fold_left(
      ~f=(acc, (_, ue)) => {find_fn(name, ue, acc)},
      ~init=l |> find_fn(name, u1),
      ul,
    )
  | Module(items) =>
    List.fold_left(
      ~f=
        (acc, item: Mod.t) =>
          switch (item.term) {
          | ModLet(p, def)
          | ModRenamed(_, p, def) => acc |> find_in_let(name, p, def)
          | ModuleMod(mp, def) =>
            acc
            |> find_in_let(name, MPat.to_pat(mp), def)
            |> find_fn(name, def)
          | ModVal(_, def)
          | ModExp(def) => acc |> find_fn(name, def)
          | ModType(_, _)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => acc
          },
      ~init=l,
      items,
    )
  | ModuleExp(mp, def, body) =>
    l
    |> find_in_let(name, MPat.to_pat(mp), def)
    |> find_fn(name, def)
    |> find_fn(name, body)
  | EmptyHole
  | Deferral(_)
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | LivelitName(_)
  | Constructor(_)
  | Undefined
  | BuiltinFun(_)
  | Var(_) => l
  };
};

let binds = (name, p) =>
  List.mem(Pat.bound_vars(p), name, ~equal=String.equal);

/* Use the same scopes for mentions, calls, and tail positions. Parameters
   belong to the definition. Only its name can shadow a use after `in`. */
let scoped = (name, p, def, body) => {
  let (p, def) = SugaredLet.desugar(p, def);
  (def, Option.some_if(!binds(name, p), body));
};

/* The exercise asks about term variables, so a path in a type does not
   count. In application mode, count a variable only in callee position. */
let rec occurs = (~applied, name: string, uexp: Exp.t): bool => {
  let visit = occurs(~applied, name);
  let callee = (f: Exp.t) =>
    switch (Exp.strip_value_wrappers(f).term) {
    | Var(x) => String.equal(x, name)
    /* Only a stripped variable directly names the callee; the exhaustive
       visitor below handles nested calls in every other head expression. */
    | _ => visit(f)
    };
  let binding = (p, def, body) => {
    let (def, body) = scoped(name, p, def, body);
    visit(def) || Option.exists(body, ~f=visit);
  };
  switch (uexp.term) {
  | Var(x) => !applied && String.equal(x, name)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | Constructor(_)
  | Undefined
  | LivelitName(_)
  | BuiltinFun(_)
  | Deferral(_) => false
  | Module(items) =>
    let rec in_items = items =>
      switch (items) {
      | [] => false
      | [item, ...rest] =>
        let item = SugaredLet.desugar_item(item);
        let found =
          switch (Mod.def(item)) {
          | Some(Exp(def)) => visit(def)
          | _ => false
          };
        found
        || !List.mem(Mod.bound_names(item), name, ~equal=String.equal)
        && in_items(rest);
      };
    in_items(items);
  | ModuleExp(mp, def, body) => binding(MPat.to_pat(mp), def, body)
  | Let(p, def, body) => binding(p, def, body)
  | Fun(args, body, _, _)
  | FixF(args, body, _)
  | Forall(args, body) => !binds(name, args) && visit(body)
  | ListLit((l, _)) => List.exists(l, ~f=visit)
  | Tuple(entries) =>
    List.exists(entries, ~f=entry => visit(TupleEntry.value(entry)))
  | TypFun(_, u, _)
  | Test(u)
  | HintedTest(u, _)
  | Dot(u, _)
  | Parens(u)
  | Projector(_, u)
  | UnOp(_, u)
  | TyAlias(_, _, u)
  | Use(_, u)
  | Asc(u, _)
  | Filter(_, u) => visit(u)
  | DynamicErrorHole(u, _)
  | Closure(_, u) => !applied && visit(u)
  | TypAp(f, _) => callee(f)
  | Ap(_, f, arg) => callee(f) || visit(arg)
  | DeferredAp(f, args) =>
    callee(f) || List.exists(args, ~f=arg => visit(TupleEntry.value(arg)))
  | Theorem(_, u1, u2)
  | Seq(u1, u2)
  | Cons(u1, u2, _)
  | TupleExtension(u1, u2)
  | ListConcat(u1, u2, _)
  | BinOp(_, u1, u2) => visit(u1) || visit(u2)
  | If(u1, u2, u3) => visit(u1) || visit(u2) || visit(u3)
  | Match(g, l) =>
    visit(g) || List.exists(l, ~f=((p, e)) => !binds(name, p) && visit(e))
  };
};

let var_mention = occurs(~applied=false);
let var_applied = occurs(~applied=true);

/*
 Check whether all functions bound to variable name are recursive.
 */
let is_recursive = (name: string, uexp: Exp.t): bool => {
  let fn_bodies = [] |> find_fn(name, uexp);
  if (List.is_empty(fn_bodies)) {
    false;
  } else {
    List.for_all(fn_bodies, ~f=var_mention(name));
  };
};

/*
 Check if variable name is not mentioned anywhere outside of
 a tail position in uexp. Note that if the variable is not
 mentioned anywhere in the expression, the function returns true.
 */
let rec tail_check = (name: string, uexp: Exp.t): bool => {
  let binding = (p, def, body) => {
    let (def, body) = scoped(name, p, def, body);
    !var_mention(name, def) && Option.for_all(body, ~f=tail_check(name));
  };
  switch (uexp.term) {
  | EmptyHole
  | Deferral(_)
  | Invalid(_)
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | Constructor(_)
  | Undefined
  | Var(_)
  | LivelitName(_)
  | BuiltinFun(_) => true
  | Module(_) => !var_mention(name, uexp)
  | ModuleExp(mp, def, body) => binding(MPat.to_pat(mp), def, body)
  | Let(p, def, body) => binding(p, def, body)
  | FixF(args, body, _)
  | Fun(args, body, _, _)
  | Forall(args, body) => binds(name, args) || tail_check(name, body)
  | Theorem(_, thm, body) =>
    var_mention(name, thm) ? false : tail_check(name, body)
  | ListLit((l, _)) =>
    //If l has no recursive calls then true
    !List.exists(l, ~f=var_mention(name))
  | Tuple(entries) =>
    //If l has no recursive calls then true
    !
      List.exists(entries, ~f=entry =>
        var_mention(name, TupleEntry.value(entry))
      )
  | Test(u)
  | HintedTest(u, _) => !var_mention(name, u)
  | TyAlias(_, _, u)
  | Use(_, u)
  | Asc(u, _)
  | Filter(_, u)
  | Closure(_, u)
  | TypFun(_, u, _)
  | TypAp(u, _)
  | Parens(u)
  | Projector(_, u) => tail_check(name, u)
  | Dot(u, _)
  | UnOp(_, u) => !var_mention(name, u)
  | Ap(_, u1, u2) => var_mention(name, u2) ? false : tail_check(name, u1)
  | DeferredAp(fn, args) =>
    tail_check(name, Ap(Forward, fn, Tuple(args) |> Exp.fresh) |> Exp.fresh)
  | Seq(u1, u2) => var_mention(name, u1) ? false : tail_check(name, u2)
  | Cons(u1, u2, _)
  | TupleExtension(u1, u2)
  | ListConcat(u1, u2, _)
  | BinOp(_, u1, u2) => !(var_mention(name, u1) || var_mention(name, u2))
  | If(u1, u2, u3) =>
    var_mention(name, u1)
      ? false : tail_check(name, u2) && tail_check(name, u3)
  | Match(g, l) =>
    !var_mention(name, g)
    && List.for_all(l, ~f=((p, e)) =>
         binds(name, p) || tail_check(name, e)
       )
  };
};

/*
 Check whether all functions bound to variable name are tail recursive.
 */
let is_tail_recursive = (name: string, uexp: Exp.t): bool => {
  let fn_bodies = [] |> find_fn(name, uexp);
  if (List.is_empty(fn_bodies)) {
    false;
  } else {
    List.for_all(fn_bodies, ~f=ue =>
      var_mention(name, ue) && tail_check(name, ue)
    );
  };
};

let check = (uexp: Exp.t, predicates: list(Exp.t => bool)): syntax_result => {
  let results = List.map(~f=pred => {uexp |> pred}, predicates);
  let length = List.length(predicates);
  let passing = List.count(results, ~f=Fn.id);

  {
    results,
    percentage:
      //vacuously passes if there are no tests
      length == 0 ? 1. : float_of_int(passing) /. float_of_int(length),
  };
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type predicate =
  | VarApplied(string)
  | IsRecursive(string)
  | IsNotRecursive(string)
  | IsTailRecursive(string);

let predicate_fn = predicate => {
  switch (predicate) {
  | VarApplied(name) => var_applied(name)
  | IsRecursive(name) => is_recursive(name)
  | IsNotRecursive(name) => (uexp => !is_recursive(name, uexp))
  | IsTailRecursive(name) => is_tail_recursive(name)
  };
};
