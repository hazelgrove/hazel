/* A value cast from type to type, over parameterized and recursive types with
   `?` in them. Each program has no static error, and

   - if the value fits every type on its way, and the types agree but for `?`,
     it comes out as it went in, with no cast that failed. So a type statics
     makes up, such as that of two branches, says no more than the program.
   - if not, a cast has failed, or what comes out is of the last type. So a cast
     is neither dropped nor judged against another type.
   - a constructor or list in what comes out keeps all that the types on its way say,
     and not only the last: a `?` on the way takes nothing back.

   Types and what fits them are those of Test_Statics_TypeEquality, which knows
   nothing of how statics or evaluation go about it. */

open Language;
open Test_Statics_TypeEquality;

type value =
  | Int(int)
  | Bool(bool)
  | List(list(value))
  /* Each with its label, if it has one. */
  | Tuple(list((option(string), value)))
  | Constructor(string, option(value))
  /* A function from a type to a value. */
  | Fun(typ, value);

let rec print_value = (v: value): string => {
  let commas = vs => String.concat(~sep=", ", List.map(vs, ~f=print_value));
  switch (v) {
  | Int(n) => Int.to_string(n)
  | Bool(b) => Bool.to_string(b)
  | List(vs) => "[" ++ commas(vs) ++ "]"
  | Tuple(entries) =>
    "("
    ++ (
      List.map(entries, ~f=((label, v)) =>
        Option.value_map(label, ~default="", ~f=l => l ++ "=")
        ++ print_value(v)
      )
      |> String.concat(~sep=", ")
    )
    ++ ")"
  | Constructor(c, None) => c
  | Constructor(c, Some(Tuple(_) as v)) => c ++ "(" ++ print_value(v) ++ ")"
  | Constructor(c, Some(v)) => c ++ "(" ++ print_value(v) ++ ")"
  | Fun(ty, v) =>
    Printf.sprintf("(fun (z : %s) -> %s)", print(ty), print_value(v))
  };
};

/* A value of [ty], if one is found. */
let rec value_of = (~defs, ~fuel=6, ty: typ, rs): option(value) => {
  open Util.OptUtil.Syntax;
  let sub = ty => value_of(~defs, ~fuel=fuel - 1, ty, rs);
  if (fuel == 0) {
    None;
  } else {
    switch (unroll(defs, ty)) {
    | Int => Some(Int(below(10, rs)))
    | Bool => Some(Bool(below(2, rs) == 0))
    | Hole
    | Held => sub(pick([Int, Bool, List(Int)]: list(typ), rs))
    | List(ty) =>
      switch (sub(ty)) {
      | Some(v) when below(3, rs) > 0 => Some(List([v]))
      | Some(_)
      | None => Some(List([]))
      }
    /* One without a label by itself is `(_=…)`, which is not written here, and
       no value has a label that is not known. */
    | Tuple([(Explicit_none | Label_hole | Unwritten, _)]) => None
    | Tuple(entries) =>
      let+ vs =
        List.map(entries, ~f=((label, ty)) =>
          switch (label) {
          | Label_hole => None
          | Name(name) => Option.map(sub(ty), ~f=v => (Some(name), v))
          | Unwritten
          | Explicit_none => Option.map(sub(ty), ~f=v => (None, v))
          }
        )
        |> Option.all;
      Tuple(vs);
    | Arrow(t1, t2) =>
      let+ v = sub(t2);
      Fun(t1, v);
    | Open([]) => None
    | Sum(entries)
    | Open(entries) =>
      let (c, payload) = pick(entries, rs);
      switch (payload) {
      | None => Some(Constructor(c, None))
      | Some(ty) =>
        switch (sub(ty)) {
        | Some(v) => Some(Constructor(c, Some(v)))
        | None =>
          List.find_map(entries, ~f=((c, payload)) =>
            Option.is_none(payload) ? Some(Constructor(c, None)) : None
          )
        }
      };
    /* Unrolled, a type is of one of the forms above. */
    | Param(_)
    | Use(_)
    | Written(_)
    | Get(_)
    | Poly(_)
    | Bound(_)
    | Dropped(_) => None
    };
  };
};

let unknown = QuickAndSlow.aim("reference search exhausted");

let compatible = (~defs, left, right) =>
  switch (
    reference(
      ~limit=300,
      {
        defs,
        left,
        right,
      },
    )
  ) {
  | Same => true
  | Differ => false
  | Not_found =>
    QuickAndSlow.reach(unknown);
    false;
  };

/* The generated functions return constant values. These can give a
   list a more precise type than the written one. Check them on the
   way in. In the outcome functions are opaque until called. */
let rec fits = (~defs, ~source=false, ~in_list=false, v: value, ty: typ): bool => {
  let part = fits(~defs, ~source, ~in_list);
  switch (v, unroll(defs, ty)) {
  | (_, Hole)
  | (Int(_), Int)
  | (Bool(_), Bool) => true
  | (Fun(left, body), Arrow(right, result)) =>
    !source
    || !in_list
    || compatible(~defs, left, right)
    && part(body, result)
  | (List(vs), List(ty)) =>
    List.for_all(vs, ~f=fits(~defs, ~source, ~in_list=true, _, ty))
  | (Tuple(vs), Tuple(tys)) =>
    List.length(vs) == List.length(tys)
    && List.for_all2_exn(vs, tys, ~f=((name, v), (label, ty)) =>
         part(v, ty)
         && (
           switch (label, name) {
           | (Name(l), Some(name)) => String.equal(l, name)
           | (Unwritten, Some(_)) => Poly.equal(ty, Hole)
           | (Unwritten | Explicit_none, None)
           /* It may: see [has_label_hole]. */
           | (Label_hole, _) => true
           | (Name(_), None)
           | (Explicit_none, Some(_)) => false
           }
         )
       )
  | (Constructor(c, payload), Sum(entries)) =>
    switch (List.Assoc.find(entries, c, ~equal=String.equal), payload) {
    | (Some(None), None) => true
    | (Some(Some(ty)), Some(v)) => part(v, ty)
    | (Some(Some(_)), None)
    | (Some(None), Some(_))
    | (None, _) => false
    }
  | (Constructor(c, payload), Open(entries)) =>
    switch (List.Assoc.find(entries, c, ~equal=String.equal), payload) {
    | (Some(Some(ty)), Some(v)) => part(v, ty)
    | (Some(Some(_)), None)
    | (Some(None), Some(_)) => false
    /* It can be one of those not said. */
    | (Some(None), None)
    | (None, _) => true
    }
  /* A value of any other form than its type's. */
  | _ => false
  };
};

type step =
  /* `let y : T = x` */
  | Annotated(typ)
  /* The same through `?`. */
  | Through_hole(typ)
  /* `if true then x else z`, where z is the value the program begins with, at
     the type. */
  | Merged(typ)
  /* The value the program begins with, written once more beside one of a type
     that nobody wrote, the meet of x's and the type: as the second of a list, or
     in a branch. It is expected to have that type from the start. If it does not
     stand alone, x is taken again. */
  | Beside_in_list(typ)
  | Beside_in_branch(typ)
  /* `f@<T>(x)`, f the identity and cast through `?`. */
  | Applied(typ)
  /* The same, f of two types, or of types it does not name, `typfun ? -> …` or
     `typfun ?, ? -> …`, cast twice so an unnamed first slot can capture
     the second binder without renaming. */
  | Applied_to_two(typ)
  | Applied_unnamed(typ)
  | Applied_unnamed_clash(typ)
  /* The same, f of one type cast to a type function of two. */
  | Misapplied(typ)
  /* The constructor of the value, cast to a function to the type, and applied
     to the value's argument, of type `?`. The argument is taken from x0: as
     written, a constructor in it would be of the type declared last. The
     result is annotated: a constructor alone does not cast its argument. */
  | Rebuilt(typ)
  /* The same, with `?` for what the function takes, alone or under the types of
     a definition with parameters, `poly a, b -> ? -> T(a, b)`. */
  | Rebuilt_from_unknown(typ);

/* Whether a label in the type is not known: a cast to it waits for what the hole
   is filled with. */
let rec has_label_hole = (ty: typ): bool =>
  switch (ty) {
  | Tuple(entries)
      when
        List.exists(entries, ~f=((label, _)) =>
          Poly.equal(label, Label_hole)
        ) =>
    true
  /* Any other has one, if a part of it has. */
  | _ => List.exists(parts(ty), ~f=has_label_hole)
  };

let rec has_constructor = (v: value): bool =>
  switch (v) {
  | Constructor(_) => true
  | List(vs) => List.exists(vs, ~f=has_constructor)
  | Tuple(vs) => List.exists(vs, ~f=((_, v)) => has_constructor(v))
  | Fun(_, v) => has_constructor(v)
  | Int(_)
  | Bool(_) => false
  };
let rec has_label = (ty: typ): bool =>
  switch (ty) {
  | Tuple(entries)
      when
        List.exists(entries, ~f=((label, _)) =>
          !Poly.equal(label, Unwritten)
        ) =>
    true
  /* Any other has one, if a part of it has. */
  | _ => List.exists(parts(ty), ~f=has_label)
  };
/* Whether a value can be written where nothing says its type. A constructor
   would be of the type declared last. That can change another constructor
   inside it, label a tuple or even put a scalar in a new tuple.
   For instance, D(1) can mean D(x=1). */
let stands_alone = (defs: list(def), v: value): bool =>
  switch (v) {
  | Constructor(_, Some(v)) =>
    !has_constructor(v) && !List.exists(defs, ~f=d => has_label(d.body))
  | Constructor(_, None) => true
  | List(_)
  | Tuple(_)
  | Fun(_)
  | Int(_)
  | Bool(_) => !has_constructor(v)
  };

type program = {
  defs: list(def),
  start: typ,
  value,
  steps: list(step),
};
let type_of_step =
  fun
  | Annotated(ty)
  | Through_hole(ty)
  | Merged(ty)
  | Beside_in_list(ty)
  | Beside_in_branch(ty)
  | Applied(ty)
  | Applied_to_two(ty)
  | Applied_unnamed(ty)
  | Applied_unnamed_clash(ty)
  | Misapplied(ty)
  | Rebuilt(ty)
  | Rebuilt_from_unknown(ty) => ty;

/* The types that a constructor or list in the last value has been given: those since it
   was written. With them, those that make up the type statics has for it. */
let given_types = (p: program): list(typ) => {
  let (given, _) =
    List.fold(
      p.steps, ~init=([p.start], [p.start]), ~f=((given, known), step) =>
      switch (step) {
      | Annotated(ty)
      | Through_hole(ty)
      | Applied(ty)
      | Applied_to_two(ty)
      | Applied_unnamed(ty)
      | Applied_unnamed_clash(ty)
      | Misapplied(ty) => ([ty, ...given], [ty])
      | Merged(ty) => ([ty, ...given], [ty, ...known])
      | Beside_in_list(ty)
      | Beside_in_branch(ty) => ([ty, ...known], [ty, ...known])
      | Rebuilt(ty)
      | Rebuilt_from_unknown(ty) => ([ty], [ty])
      }
    );
  given;
};

let last_type = p =>
  List.last(p.steps) |> Option.value_map(~default=p.start, ~f=type_of_step);

let print_program = ({ defs, start, value, steps }) => {
  let v = print_value(value);
  let bare = stands_alone(defs, value);
  let beside = (x, ty) =>
    Printf.sprintf(
      "let z : %s = %s in let m = if true then %s else z in ",
      print(ty),
      v,
      x,
    );
  let step = (i, step) => {
    let (x, y) = (Printf.sprintf("x%d", i), Printf.sprintf("x%d", i + 1));
    /* Use the original binding if spelling the value again can change
       it. Even z can mean something else, as in D(N) at D(?). */
    let again = bare ? v : x;
    let through = ty =>
      Printf.sprintf(
        "let h : ? = %s in let %s : %s = h in ",
        x,
        y,
        print(ty),
      );
    switch (step) {
    | Annotated(ty) =>
      Printf.sprintf("let %s : %s = %s in ", y, print(ty), x)
    | Through_hole(ty) => through(ty)
    | Merged(ty) =>
      Printf.sprintf(
        "let z : %s = %s in let %s = if true then %s else z in ",
        print(ty),
        v,
        y,
        x,
      )
    /* The rest of the program is in the rule, as nothing casts the list's second
       on its way there. */
    | Beside_in_list(ty) =>
      beside(x, ty)
      ++ Printf.sprintf("case m :: [%s] | _ :: %s :: _ => ", again, y)
    | Beside_in_branch(ty) =>
      beside(x, ty)
      ++ Printf.sprintf("let %s = if true then %s else m in ", y, again)
    | Applied(ty) =>
      Printf.sprintf(
        "let h : ? = typfun a -> fun (w : a) -> w in let f : poly b -> b -> b = h in let h : ? = %s in let %s = f@<%s>(h) in ",
        x,
        y,
        print(ty),
      )
    | Applied_to_two(ty) =>
      Printf.sprintf(
        "let h : poly ? -> ? -> ? = typfun a, c -> fun (w : c) -> w in let f : poly b, a -> a -> a = h in let h : ? = %s in let %s = f@<Int, %s>(h) in ",
        x,
        y,
        print(ty),
      )
    | Applied_unnamed(ty) =>
      Printf.sprintf(
        "let h : ? = typfun ? -> fun w -> w in let f : poly a, b -> ? -> b = h in let %s = f@<Int, %s>(%s) in ",
        y,
        print(ty),
        x,
      )
    | Applied_unnamed_clash(ty) =>
      Printf.sprintf(
        "let h0 : ? = typfun ?, ? -> fun w -> w in let h1 : ? = (h0 : poly ?, a -> a -> a) in let f : poly a, b -> b -> b = h1 in let h : ? = %s in let %s = f@<Int, %s>(h) in ",
        x,
        y,
        print(ty),
      )
    | Misapplied(ty) =>
      Printf.sprintf(
        "let h : ? = typfun a -> fun (w : a) -> w in let f : poly b, c -> b -> c = h in let %s = f@<?, %s>(%s) in ",
        y,
        print(ty),
        x,
      )
    | Rebuilt_from_unknown(ty) =>
      switch (value, unroll(defs, ty), ty) {
      | (Constructor(c, Some(_)), Sum(entries) | Open(entries), _)
          when
            !
              Option.is_some(
                Option.join(
                  List.Assoc.find(entries, c, ~equal=String.equal),
                ),
              ) =>
        through(ty)
      | (
          Constructor(c, Some(_)),
          Sum(_) | Open(_),
          Use(d, [_, ..._] as args),
        )
          /* Where a `poly` is expected, a constructor is of the type declared
             last. */
          when d == List.length(defs) - 1 =>
        let params = List.mapi(args, ~f=(i, _) => param(i));
        Printf.sprintf(
          "let h : ? = case x0 | %s(w) => w | _ => ? end in let mk : poly %s -> ? -> %s = %s in let %s : %s = mk@<%s>(h) in ",
          c,
          String.concat(~sep=", ", params),
          print(Use(d, List.mapi(args, ~f=(i, _) => Param(i)))),
          c,
          y,
          print(ty),
          String.concat(~sep=", ", List.map(args, ~f=print)),
        );
      | (Constructor(c, Some(_)), Sum(_) | Open(_), _) =>
        Printf.sprintf(
          "let h : ? = case x0 | %s(w) => w | _ => ? end in let mk : ? -> %s = %s in let %s : %s = mk(h) in ",
          c,
          print(ty),
          c,
          y,
          print(ty),
        )
      | _ => through(ty)
      }
    | Rebuilt(ty) =>
      switch (value, unroll(defs, ty)) {
      | (Constructor(c, Some(_)), Sum(entries)) =>
        switch (List.Assoc.find(entries, c, ~equal=String.equal)) {
        | Some(Some(payload)) =>
          Printf.sprintf(
            "let h : ? = case x0 | %s(w) => w | _ => ? end in let mk : %s -> %s = %s in let %s : %s = mk(h) in ",
            c,
            print(payload),
            print(ty),
            c,
            y,
            print(ty),
          )
        | Some(None)
        | None => through(ty)
        }
      | _ => through(ty)
      }
    };
  };
  Printf.sprintf(
    "%slet x0 : %s = %s in %sx%d%s",
    print_defs_for(defs, [start, ...List.map(steps, ~f=type_of_step)]),
    print(start),
    v,
    String.concat(List.mapi(steps, ~f=step)),
    List.length(steps),
    String.concat(
      List.map(
        steps,
        ~f=
          fun
          | Beside_in_list(_) => " | _ => ? end"
          | Annotated(_)
          | Through_hole(_)
          | Merged(_)
          | Beside_in_branch(_)
          | Applied(_)
          | Applied_to_two(_)
          | Applied_unnamed(_)
          | Applied_unnamed_clash(_)
          | Misapplied(_)
          | Rebuilt(_)
          | Rebuilt_from_unknown(_) => "",
      ),
    ),
  );
};

/* What came out. A cast that is left on a value is one that failed. Those in a
   function wait for it to be called. */
type outcome =
  | Failed
  | Value(value);
let rec outcome_of = (e: Exp.t): option(outcome) => {
  let all = (es, make) =>
    List.map(es, ~f=outcome_of)
    |> Option.all
    |> Option.map(~f=outcomes =>
         List.map(
           outcomes,
           ~f=
             fun
             | Value(v) => Some(v)
             | Failed => None,
         )
         |> Option.all
         |> Option.value_map(~default=Failed, ~f=vs => Value(make(vs)))
       );
  switch (e.term) {
  | Asc(_) => Some(Failed)
  /* Beside_in_list selects the second element. When a label in the
     tail's cast is still open, the match itself can be the blocked call.
     Require the independent finality check to explain the stop. */
  | Match({ term: Cons(_, { term: Asc(_, ty), _ }, _), _ }, _)
      when Typ.has_label_hole(ty) =>
    switch (Final.observe(Statics.Map.empty, e).status) {
    | Indeterminate(Hole | Failed_cast) => Some(Failed)
    | Indeterminate(Marked | Unbound | Undefined_operation | Proposition)
    | Value
    | Unexplained(_) => None
    }
  | Parens(e) => outcome_of(e)
  | Atom(Int(n)) => Some(Value(Int(Bigint.to_int_exn(n))))
  | Atom(Bool(b)) => Some(Value(Bool(b)))
  | ListLit((es, _)) => all(es, vs => List(vs))
  | Tuple(entries) =>
    all(List.map(entries, ~f=TupleEntry.value), vs =>
      Tuple(
        List.zip_exn(List.map(entries, ~f=TupleEntry.known_label_name), vs),
      )
    )
  | Constructor(c, _) => Some(Value(Constructor(c, None)))
  | Ap(_, { term: Constructor(c, _), _ }, e) =>
    all([e], vs => Constructor(c, List.hd(vs)))
  /* An application can get stuck when its function failed a cast,
     including a type application to the wrong number of types. */
  | Ap(_, { term: Asc(_) | TypAp(_), _ }, _) => Some(Failed)
  | Fun(_)
  | Closure(_, { term: Fun(_), _ }) => Some(Value(Fun(Hole, Int(0))))
  /* The programs make no other value. */
  | _ => None
  };
};
let rec same_value = (v1: value, v2: value): bool =>
  switch (v1, v2) {
  | (Fun(_), Fun(_)) => true
  | (List(vs1), List(vs2)) => List.equal(same_value, vs1, vs2)
  | (Tuple(vs1), Tuple(vs2)) =>
    List.equal(
      ((l1, v1), (l2, v2)) =>
        Option.equal(String.equal, l1, l2) && same_value(v1, v2),
      vs1,
      vs2,
    )
  | (Constructor(c1, v1), Constructor(c2, v2)) =>
    String.equal(c1, c2) && Option.equal(same_value, v1, v2)
  /* Numbers and booleans, or two values of different forms. */
  | _ => Poly.equal(v1, v2)
  };

let truncated = QuickAndSlow.aim("partial constructor or list type checks");

/* The type each constructor or list in a value keeps says at least what the value's
   type [ty] says of it. */
let rec keeps_type = (e: Exp.t, ty: Typ.t): bool => {
  let precise = (kept, ty) => is_meet(~truncated, Ctx.empty, kept, ty, kept);
  switch (e.term, Typ.written_term(Typ.head(Ctx.empty, ty))) {
  | (Parens(e), _) => keeps_type(e, ty)
  | (Constructor(_, Some(Some(kept))), _) => precise(kept, ty)
  | (
      Ap(_, { term: Constructor(c, Some(Some(schema))), _ }, e),
      Sum(entries),
    ) =>
    switch (Typ.written_term(schema)) {
    | Arrow(_, kept) =>
      precise(kept, ty)
      && (
        switch (ConstructorMap.get_entry(c, entries)) {
        | Some(Some(ty)) => keeps_type(e, ty)
        | Some(None) => false
        | None => ConstructorMap.has_bad_entry(entries)
        }
      )
    | _ => false
    }
  /* A known sum requires a stored result type, including on a payload
     constructor whose annotation must be an arrow. */
  | (Constructor(_, None | Some(None)), Sum(_))
  | (Ap(_, { term: Constructor(_), _ }, _), Sum(_)) => false
  | (ListLit((es, kept)), List(ty)) =>
    precise(kept, ty) && List.for_all(es, ~f=keeps_type(_, ty))
  | (Tuple(es), Prod(tys)) =>
    List.length(es) == List.length(tys)
    && List.for_all2_exn(es, tys, ~f=(e, ty) =>
         keeps_type(TupleEntry.value(e), TupleEntry.value(ty))
       )
  /* Nothing in it keeps a type, or nothing is known of the type. */
  | _ => true
  };
};

/* Whether a value is written where a `poly` is expected, and so has a `typfun`
   put around it (ImplicitQuantification): it is then a polymorphic value, of
   which [value] has none. */
let has_implicit_typfun = (e: Exp.t): bool => {
  let found = ref(false);
  let f_exp = (continue, e: Exp.t) => {
    if (Option.is_some(ImplicitQuantification.split_implicit_typfun(e))) {
      found := true;
    };
    continue(e);
  };
  ignore(Exp.map_term(~f_exp, e));
  found^;
};

let no_value = QuickAndSlow.aim("no finite starting value drawn");
let ill_typed = QuickAndSlow.aim("static errors");
let implicit = QuickAndSlow.aim("implicit type abstraction");
let wrong_arity = QuickAndSlow.aim("wrong number of type arguments");
let unresolved = QuickAndSlow.aim("unresolved labels");
let stuck = QuickAndSlow.aim("residual cast or blocked call");
let functions = QuickAndSlow.aim(~minimum=1, "starting functions");
let preserved = QuickAndSlow.aim(~minimum=1, "values required to survive");

let exclude = aim => {
  QuickAndSlow.reach(aim);
  QCheck.assume_fail();
};

/* A deliberate arity error or an unresolved label can block a chain
   even when its types agree. Count the first obstacle. */
let can_apply = (p: program, types) => {
  let misapplied =
    fun
    | Misapplied(_) => true
    /* Every other step supplies the declared number of arguments. */
    | _ => false;
  if (List.exists(p.steps, ~f=misapplied)) {
    QuickAndSlow.reach(wrong_arity);
    false;
  } else if (List.exists(types, ~f=has_label_hole)
             || List.exists(p.defs, ~f=d => has_label_hole(d.body))) {
    QuickAndSlow.reach(unresolved);
    false;
  } else {
    true;
  };
};

/* The input must survive an applicable chain if all the types fit it
   and agree pairwise. */
let should_survive = (p: program) => {
  let types = [p.start, ...List.map(p.steps, ~f=type_of_step)];
  can_apply(p, types)
  && List.for_all(types, ~f=fits(~defs=p.defs, ~source=true, p.value))
  && List.for_all(List.cartesian_product(types, types), ~f=((left, right)) =>
       compatible(~defs=p.defs, left, right)
     );
};

/* A constructor or list keeps at least the information given at each cast. */
let keeps_promises = (p: program, result) => {
  let keeps = given => {
    let (ctx, ty) =
      Test_Statics_TypeLoops.annotation(
        Printf.sprintf(
          "%slet x : %s = ? in 0",
          print_defs_for(p.defs, [given]),
          print(given),
        ),
      );
    keeps_type(result, Typ.normalize(ctx, ty));
  };
  List.for_all(given_types(p), ~f=keeps);
};

/* A compatible chain preserves the input. Every value that emerges
   fits the last type and keeps the promises made to its constructors and lists. */
let check_result = (p: program, result) => {
  let shown = () => Test_Evaluator_Prelude.printed_with_ascriptions(result);
  let fits_all = should_survive(p);
  if (fits_all) {
    QuickAndSlow.reach(preserved);
  };
  switch (outcome_of(result)) {
  | None => QCheck.Test.fail_reportf("no value: %s", shown())
  | Some(Failed) when fits_all =>
    QCheck.Test.fail_reportf("a cast failed that should not: %s", shown())
  /* With a disagreement, an unresolved label or no proof of agreement,
     failure is allowed. The callee and label laws check its location. */
  | Some(Failed) =>
    QuickAndSlow.reach(stuck);
    true;
  | Some(Value(v)) when fits_all && !same_value(v, p.value) =>
    QCheck.Test.fail_reportf("another value: %s", shown())
  | Some(Value(v)) when !fits(~defs=p.defs, v, last_type(p)) =>
    QCheck.Test.fail_reportf("not of the last type: %s", shown())
  | Some(Value(_)) when !keeps_promises(p, result) =>
    QCheck.Test.fail_reportf(
      "a constructor or list lost the type: %s",
      shown(),
    )
  | Some(Value(_)) => true
  };
};

/* Check every well-typed chain in the model, including failing casts. */
let holds = (p: program): bool => {
  let src = print_program(p);
  let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  /* The oracle models well-typed programs without implicit polymorphism. */
  if (!List.is_empty(Test_Statics_Prelude.errors(info_map))) {
    exclude(ill_typed);
  };
  if (has_implicit_typfun(elab)) {
    exclude(implicit);
  };
  switch (p.value) {
  | Fun(_) => QuickAndSlow.reach(functions)
  /* All other starting values are data. */
  | _ => ()
  };
  let result = Test_Evaluator_Prelude.evaluate(elab);
  check_result(p, result);
};

let program = (rs): option(program) => {
  let case = pick([two_with_holes, one_family, two_with_labels], rs, rs);
  let { defs, left, right } =
    below(3, rs) == 0 ? case_written_through(case, rs) : case;
  let near = () =>
    switch (below(5, rs)) {
    | 0 => Hole
    | 1 => with_holes(left, rs)
    | 2 => left
    | 3 => right
    | _ => with_holes(right, rs)
    };
  let step = _ => {
    let ty = near();
    switch (below(13, rs)) {
    | 0 => Annotated(ty)
    | 1 => Through_hole(ty)
    | 2 => Merged(ty)
    | 3 => Applied(ty)
    /* The two types as they are, as their meet says more than either. */
    | 4 => Beside_in_list(pick([left, right], rs))
    | 5 => Beside_in_branch(pick([left, right], rs))
    | 6 when below(3, rs) == 0 => Misapplied(ty)
    | 7 => Applied_to_two(ty)
    | 8 => Applied_unnamed(ty)
    | 9 => Applied_unnamed_clash(ty)
    | 10
    | 11 => Rebuilt_from_unknown(ty)
    /* The remaining choices use the original constructor. */
    | _ => Rebuilt(ty)
    };
  };
  let start =
    switch (below(5, rs)) {
    | 0 =>
      Arrow(
        pick([Int, Bool, Hole]: list(typ), rs),
        pick([left, right], rs),
      )
    | 1
    | 2 => near()
    /* Use either unmodified side. */
    | _ => pick([left, right], rs)
    };
  value_of(~defs, start, rs)
  |> Option.map(~f=value =>
       {
         defs,
         start,
         value,
         steps: List.init(1 + below(3, rs), ~f=step),
       }
     );
};

/* Swap two named fields among fixed positional entries. Leave one of
   the destination labels open in the third program. */
let mixed_tuple = (~in_list, rs) => {
  let x: (label, typ) = (Name("x"), Int);
  let y: (label, typ) = (Name("y"), Bool);
  let positions =
    List.init(1 + below(3, rs), ~f=_ =>
      (
        pick([Unwritten, Explicit_none], rs),
        pick([Int, Bool]: list(typ), rs),
      )
    );
  let fields = QCheck.Gen.shuffle_list([x, y, ...positions], rs);
  let v = value_of(~defs=[], Tuple(fields), rs) |> Option.value_exn;
  let target =
    List.map(fields, ~f=e =>
      Poly.equal(e, x) ? y : Poly.equal(e, y) ? x : e
    );
  let wrap =
    if (in_list) {
      pick(
        [
          s => "[" ++ s ++ "]",
          s => "[[" ++ s ++ "]]",
          s => "[(a=" ++ s ++ ")]",
        ],
        rs,
      );
    } else {
      s => s;
    };
  let src = wrap(print_value(v));
  let ty = wrap(print(Tuple(target)));
  let through = ty => Printf.sprintf("((%s : ?) : %s)", src, ty);
  let missing =
    List.map(target, ~f=e => Poly.equal(e, x) ? (Label_hole, snd(x)) : e);
  (
    Printf.sprintf("(%s : %s)", src, ty),
    through(ty),
    through(wrap(print(Tuple(missing)))),
  );
};

/* A cast through ? produces the direct value, including stored list types. */
let same_as_direct = (direct, through) =>
  switch (outcome_of(direct)) {
  | Some(Value(_)) => Exp.fast_equal(direct, through)
  | Some(Failed)
  | None => false
  };

/* A missing destination label must keep the cast waiting. */
let waits_for_label = pending =>
  Poly.equal(outcome_of(pending), Some(Failed));

let mixed_cast_law = (~in_list, name) => {
  let checked = src => {
    let (info, elab) = StandaloneProgram.statics_and_elab(AtOnce.exp(src));
    if (!List.is_empty(Test_Statics_Prelude.errors(info))) {
      QCheck.Test.fail_reportf("static errors: %s", src);
    };
    Test_Evaluator_Prelude.evaluate(elab);
  };
  QuickAndSlow.law(
    ~quick=3,
    ~count=60,
    name,
    QCheck.make(
      ~print=((a, b, c)) => String.concat(~sep="\n", [a, b, c]),
      mixed_tuple(~in_list),
    ),
    ((a, b, c)) =>
    (
      same_as_direct(checked(a), checked(b))
      || QCheck.Test.fail_report("same_as_direct")
    )
    && (
      waits_for_label(checked(c))
      || QCheck.Test.fail_report("waits_for_label")
    )
  );
};

/* Two recursive definitions with `?` in different places, joined by the branches. */
let joined_branches = {
  let both = "type T(a) = + N + C((a, ?)) + D(T(a)) in type U(a) = + N + C((?, a)) + D(U(a)) in ";
  let pair: value =
    Constructor("C", Some(Tuple([(None, Bool(true)), (None, Int(9))])));
  List.map(
    [
      (
        "a constructor beside a value of another definition",
        both
        ++ "let z : T(Bool) = C((true, 9)) in let x = if true then C((true, 9)) else z in x",
      ),
      (
        "values of two definitions",
        both
        ++ "let z : T(Bool) = C((true, 9)) in let w : U(Int) = C((true, 9)) in if true then w else z",
      ),
      (
        "with more parameters, in another order",
        "type T(a, b) = + N + C((a, ?)) + D(T(a, b)) in type U(b, a) = + N + C((?, b)) + D(U(b, a)) in let z : T(Bool, String) = C((true, 9)) in let w : U(Int, String) = C((true, 9)) in if true then w else z",
      ),
    ],
    ~f=((name, src)) =>
    Alcotest.test_case(
      "branches of two recursive definitions: " ++ name,
      `Quick,
      () => {
        let (info_map, elab) =
          StandaloneProgram.statics_and_elab(AtOnce.exp(src));
        Alcotest.(check(list(string)))(
          "no static error",
          [],
          Haz3lcore.ErrorPrint.all(info_map),
        );
        let result = Test_Evaluator_Prelude.evaluate(elab);
        Alcotest.(check(bool))(
          Test_Evaluator_Prelude.printed_with_ascriptions(result),
          true,
          switch (outcome_of(result)) {
          | Some(Value(v)) => same_value(v, pair)
          | Some(Failed)
          | None => false
          },
        );
      },
    )
  );
};

let beside_same_value =
  Alcotest.test_case(
    "another declaration can give a scalar a label or change a nested constructor",
    `Quick,
    () => {
      let sum = fields => {
        arity: 0,
        body: Sum(fields),
      };
      let check = (defs, start, payload, ty) =>
        List.iter(
          [Beside_in_branch(ty), Beside_in_list(ty)],
          ~f=step => {
            let p = {
              defs,
              start,
              value: Constructor("D", Some(payload)),
              steps: [step],
            };
            Alcotest.(check(bool))(print_program(p), true, holds(p));
          },
        );
      let d = (ty: typ) => ("D", Some(ty));
      let n = ("N", None);
      let t = i => Use(i, []);
      check(
        [sum([d(Hole)]), sum([d(Tuple([(Name("x"), Bool)]))])],
        t(0),
        Bool(false),
        t(0),
      );
      check(
        [sum([n]), sum([n, d(t(0))]), sum([n, d(Hole)])],
        t(1),
        Constructor("N", None),
        t(2),
      );
    },
  );

/* Two recursive definitions with `?` in different places, joined by the branches. */
let tests = (
  "Evaluator.Casts",
  joined_branches
  @ mixed_cast_law(
      ~in_list=false,
      "A mixed tuple cast through ? agrees with its annotation and waits for a missing label",
    )
  @ QuickAndSlow.law(
      ~quick=8,
      ~parts=48,
      ~count=3000,
      ~aims=[
        no_value,
        ill_typed,
        implicit,
        wrong_arity,
        unresolved,
        unknown,
        truncated,
        stuck,
        functions,
        preserved,
      ],
      "a value cast from type to type",
      QCheck.make(
        program,
        ~print=
          fun
          | None => "no program"
          | Some(p) => print_program(p),
      ),
      fun
      /* No finite inhabitant was found within value_of's depth limit. */
      | None => exclude(no_value)
      | Some(p) => holds(p),
    )
  @ [beside_same_value],
);
