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
  switch (upat.term, def.term) {
  | (Parens(up), Parens(ue))
  | (Projector(_, up), Projector(_, ue)) => find_in_let(name, up, ue, l)
  | (Parens(up), _)
  | (Projector(_, up), _) => find_in_let(name, up, def, l)
  | (_, Parens(ue))
  | (_, Projector(_, ue)) => find_in_let(name, upat, ue, l)
  | (Asc(up, _), _) => find_in_let(name, up, def, l)
  | (Var(x), Fun(_)) => String.equal(x, name) ? [def, ...l] : l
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
  | Theorem(up, def, body) =>
    l |> find_in_let(name, up, def) |> find_fn(name, body)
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
  | ProofObject(u1)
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
          | ModLet(_, p, def)
          | ModRenamed(_, p, def) => acc |> find_in_let(name, p, def)
          | ModuleMod(_, _, def)
          | ModVal(_, def)
          | ModTheorem(_, _, def)
          | ModFilter(_, def)
          | ModExp(def) => acc |> find_fn(name, def)
          | ModUse(_)
          | ModType(_, _, _)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => acc
          },
      ~init=l,
      items,
    )
  | ModuleExp(_, def, body) =>
    l |> find_fn(name, def) |> find_fn(name, body)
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

/*
 Finds whether variable name is ever mentioned in upat.
 */
let rec var_mention_upat = (name: string, upat: Pat.t): bool => {
  switch (upat.term) {
  | Var(x) => String.equal(x, name)
  | EmptyHole
  | Wild
  | Invalid(_)
  | MultiHole(_)
  | Atom(_)
  | LabelLit(_)
  | Constructor(_) => false
  | Cons(up1, up2) =>
    var_mention_upat(name, up1) || var_mention_upat(name, up2)
  | ListLit(l) => List.exists(l, ~f=var_mention_upat(name))
  | Tuple(l) =>
    List.exists(l, ~f=entry =>
      var_mention_upat(name, TupleEntry.value(entry))
    )
  | Parens(up)
  | Projector(_, up) => var_mention_upat(name, up)
  | Ap(up1, up2) =>
    var_mention_upat(name, up1) || var_mention_upat(name, up2)
  | TypeParams(up, _)
  | Asc(up, _) => var_mention_upat(name, up)
  };
};

let rec var_mention_mpat = (name: string, mp: MPat.t): bool => {
  switch (mp.term) {
  | Var(x) => String.equal(x, name)
  | Arguments(inner, p) =>
    var_mention_mpat(name, inner) || var_mention_upat(name, p)
  | TypeParams(inner, _)
  | Asc(inner, _) => var_mention_mpat(name, inner)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => false
  };
};

/*
 Finds whether variable name is ever mentioned in uexp.
 */
let rec var_mention = (name: string, uexp: Exp.t): bool => {
  switch (uexp.term) {
  | Var(x) => String.equal(x, name)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | Constructor(_)
  | Undefined
  | LivelitName(_)
  | Deferral(_) => false
  | Module(items) =>
    List.exists(
      ~f=
        (item: Mod.t) =>
          switch (item.term) {
          | ModLet(_, _, def)
          | ModRenamed(_, _, def)
          | ModuleMod(_, _, def)
          | ModVal(_, def)
          | ModTheorem(_, _, def)
          | ModFilter(_, def)
          | ModExp(def) => var_mention(name, def)
          | ModUse(_)
          | ModType(_, _, _)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => false
          },
      items,
    )
  | ModuleExp(mp, def, body) =>
    var_mention(name, def)
    || (var_mention_mpat(name, mp) ? false : var_mention(name, body))
  | Fun(args, body, _, _) =>
    var_mention_upat(name, args) ? false : var_mention(name, body)
  | ListLit((l, _)) => List.exists(l, ~f=var_mention(name))
  | Tuple(entries) =>
    List.exists(entries, ~f=entry =>
      var_mention(name, TupleEntry.value(entry))
    )
  | Let(p, def, body) =>
    (var_mention_upat(name, p) ? false : var_mention(name, body))
    || var_mention(name, def)
  | Theorem(p, thm, body) =>
    (var_mention_upat(name, p) ? false : var_mention(name, body))
    || var_mention(name, thm)
  | ProofObject(e) => var_mention(name, e)
  | TypFun(_, u, _)
  | TypAp(u, _)
  | Test(u)
  | HintedTest(u, _)
  | Dot(u, _)
  | Parens(u)
  | Projector(_, u)
  | UnOp(_, u)
  | TyAlias(_, _, u)
  | Use(_, u)
  | Filter(_, u) => var_mention(name, u)
  | DynamicErrorHole(u, _) => var_mention(name, u)
  | FixF(args, body, _) =>
    var_mention_upat(name, args) ? false : var_mention(name, body)
  | Forall(args, body) =>
    var_mention_upat(name, args) ? false : var_mention(name, body)
  | Closure(_, u) => var_mention(name, u)
  | BuiltinFun(_) => false
  | Asc(d, _) => var_mention(name, d)
  | Ap(_, u1, u2)
  | Seq(u1, u2)
  | Cons(u1, u2, _)
  | TupleExtension(u1, u2)
  | ListConcat(u1, u2, _)
  | BinOp(_, u1, u2) => var_mention(name, u1) || var_mention(name, u2)
  | DeferredAp(u1, us) =>
    var_mention(name, u1)
    || List.exists(~f=u => var_mention(name, TupleEntry.value(u)), us)
  | If(u1, u2, u3) =>
    var_mention(name, u1) || var_mention(name, u2) || var_mention(name, u3)
  | Match(g, l) =>
    var_mention(name, g)
    || List.fold_left(
         ~f=
           (acc, pe) => {
             let (p, e) = pe;
             var_mention_upat(name, p) ? false : acc || var_mention(name, e);
           },
         ~init=false,
         l,
       )
  };
};

/*
 Finds whether variable name is applied on another expresssion.
 i.e. Ap(Var(name), u) occurs anywhere in the uexp.
 */
let rec var_applied = (name: string, uexp: Exp.t): bool => {
  switch (uexp.term) {
  | Var(_)
  | EmptyHole
  | Invalid(_)
  | MultiHole(_)
  | Atom(_)
  | LabelLit(_)
  | DrvQuote(_)
  | Constructor(_)
  | Undefined
  | LivelitName(_)
  | Deferral(_) => false
  | Module(items) =>
    List.exists(
      ~f=
        (item: Mod.t) =>
          switch (item.term) {
          | ModLet(_, _, def)
          | ModRenamed(_, _, def)
          | ModuleMod(_, _, def)
          | ModVal(_, def)
          | ModTheorem(_, _, def)
          | ModFilter(_, def)
          | ModExp(def) => var_applied(name, def)
          | ModUse(_)
          | ModType(_, _, _)
          | Invalid(_)
          | EmptyHole
          | MultiHole(_) => false
          },
      items,
    )
  | ModuleExp(mp, def, body) =>
    var_applied(name, def)
    || (var_mention_mpat(name, mp) ? false : var_applied(name, body))
  | Fun(args, body, _, _)
  | FixF(args, body, _) =>
    var_mention_upat(name, args) ? false : var_applied(name, body)
  | Forall(args, body) =>
    var_mention_upat(name, args) ? false : var_applied(name, body)
  | ListLit((l, _)) => List.exists(l, ~f=var_applied(name))
  | Tuple(entries) =>
    List.exists(entries, ~f=entry =>
      var_applied(name, TupleEntry.value(entry))
    )
  | Let(p, def, body) =>
    (var_mention_upat(name, p) ? false : var_applied(name, body))
    || var_applied(name, def)
  | Theorem(p, thm, body) =>
    (var_mention_upat(name, p) ? false : var_applied(name, body))
    || var_applied(name, thm)
  | ProofObject(e) => var_applied(name, e)
  | TypFun(_, u, _)
  | Test(u)
  | HintedTest(u, _)
  | Dot(u, _)
  | Parens(u)
  | Projector(_, u)
  | UnOp(_, u)
  | TyAlias(_, _, u)
  | Use(_, u)
  | Filter(_, u) => var_applied(name, u)
  | TypAp(u, _) =>
    switch (u.term) {
    | Var(x) => String.equal(x, name)
    | _ => var_applied(name, u)
    }
  | DynamicErrorHole(_) => false
  // This case shouldn't come up!
  | Closure(_) => false
  | BuiltinFun(_) => false
  | Asc(d, _) => var_applied(name, d)
  | Ap(_, u1, u2) =>
    switch (u1.term) {
    | Var(x) => String.equal(x, name) ? true : var_applied(name, u2)
    | _ => var_applied(name, u1) || var_applied(name, u2)
    }
  | DeferredAp(u1, us) =>
    switch (u1.term) {
    | Var(x) =>
      String.equal(x, name)
        ? true
        : List.exists(~f=u => var_applied(name, TupleEntry.value(u)), us)
    | _ => List.exists(~f=u => var_applied(name, TupleEntry.value(u)), us)
    }
  | Cons(u1, u2, _)
  | Seq(u1, u2)
  | ListConcat(u1, u2, _)
  | TupleExtension(u1, u2)
  | BinOp(_, u1, u2) => var_applied(name, u1) || var_applied(name, u2)
  | If(u1, u2, u3) =>
    var_applied(name, u1) || var_applied(name, u2) || var_applied(name, u3)
  | Match(g, l) =>
    var_applied(name, g)
    || List.fold_left(
         ~f=
           (acc, pe) => {
             let (p, e) = pe;
             var_mention_upat(name, p) ? false : acc || var_applied(name, e);
           },
         ~init=false,
         l,
       )
  };
};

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
  | Module(items) =>
    /* Module items are not in tail position; check that none mention the variable */
    !
      List.exists(
        ~f=
          (item: Mod.t) =>
            switch (item.term) {
            | ModLet(_, _, def)
            | ModRenamed(_, _, def)
            | ModuleMod(_, _, def)
            | ModVal(_, def)
            | ModTheorem(_, _, def)
            | ModFilter(_, def)
            | ModExp(def) => var_mention(name, def)
            | ModUse(_)
            | ModType(_, _, _)
            | Invalid(_)
            | EmptyHole
            | MultiHole(_) => false
            },
        items,
      )
  | ModuleExp(mp, def, body) =>
    var_mention_mpat(name, mp) || var_mention(name, def)
      ? false : tail_check(name, body)
  | FixF(args, body, _)
  | Fun(args, body, _, _) =>
    var_mention_upat(name, args) ? false : tail_check(name, body)
  | Forall(args, body) =>
    var_mention_upat(name, args) ? false : tail_check(name, body)
  | Let(p, def, body) =>
    var_mention_upat(name, p) || var_mention(name, def)
      ? false : tail_check(name, body)
  | Theorem(p, thm, body) =>
    var_mention_upat(name, p) || var_mention(name, thm)
      ? false : tail_check(name, body)
  | ProofObject(_) => false
  | ListLit((l, _)) =>
    //If l has no recursive calls then true
    !List.exists(l, ~f=var_mention(name))
  | Tuple(entries) =>
    //If l has no recursive calls then true
    !
      List.exists(entries, ~f=entry =>
        var_mention(name, TupleEntry.value(entry))
      )
  | Test(_) => false
  | HintedTest(_) => false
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
    var_mention(name, g)
      ? false
      : List.fold_left(
          ~f=
            (acc, (p, e)) => {
              var_mention_upat(name, p) ? false : acc && tail_check(name, e)
            },
          ~init=true,
          l,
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
