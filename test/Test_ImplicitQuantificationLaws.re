/* Laws of implicit quantification (#1270). A random program is generated as
   the two texts of one program: one that leaves its quantifiers out, and one
   with every `poly` and `typfun` written by hand. The generator knows the
   type variables it uses, so what the second text says does not depend on
   ImplicitQuantification.

   Generated: functions, lists, tuples, options, `if`, `let`, `case` and
   parentheses, definitions with an annotation, a header or an alias of a
   `poly`, definitions nested in others whose variables they may use, `let`s,
   `type`s, `if`s, `case`s and ascriptions around an annotated definition's
   function that use its variables too, functions that are defined together and
   name each other, a second name for a function that is a `poly` already, and
   modules whose signature's lines quantify, given through an alias or not. Types
   name aliases of a module (`lib.T`), some with parameters that they drop or
   reorder, and a module may have such aliases of its own, which its items' types
   are shown without outside of it. Every program has a `same` and an `apply`: what
   is made at a type goes through the one, is taken apart by a pattern after it, or
   comes to a function without a type by the other, maybe as a module's member.

   A `poly` further inside an annotation names nothing in the definition, and a
   name that is used there means what it does outside.

   A name is bound more than once: a written `poly` or `typfun` and a `type`
   take the name of a variable that is in scope, or of the annotation around.
   The generator tells its variables apart by more than the name (`typ`), and
   writes one only where its name means it (`writable`).

   Not generated: recursive types and calls that recur, which
   Statics.ImplicitQuantification covers by example.

   `Programs` puts such definitions among its own, with the quantifiers left
   out: the laws about running programs see them there. */
open Alcotest;
open Language;
open Test_Statics_Prelude;

module Gen = QCheck.Gen;

/* One piece of text of the program, as written on each side. */
type src = {
  implicit: string,
  explicit: string,
};

let same = (text: string): src => {
  implicit: text,
  explicit: text,
};

let cat = (parts: list(src)): src => {
  implicit: String.concat(List.map(parts, ~f=s => s.implicit)),
  explicit: String.concat(List.map(parts, ~f=s => s.explicit)),
};

let sep_by = (sep: string, parts: list(src)): src =>
  cat(List.intersperse(parts, ~sep=same(sep)));

type typ =
  | Int
  | Bool
  /* Its name and, after a `#`, what tells it from others of the name. */
  | Var(string)
  | List(typ)
  | Option(typ)
  | Pair(typ, typ)
  | Arrow(typ, typ)
  /* An alias by its name, applied to these if it has parameters, and what that
     stands for. */
  | Alias(string, list(typ), typ);

let name_of = (a: string): string =>
  Option.value_map(String.lsplit2(a, ~on='#'), ~default=a, ~f=fst);

let rec print = (t: typ): string =>
  switch (t) {
  | Int => "Int"
  | Bool => "Bool"
  | Var(a) => name_of(a)
  | List(t) => "[" ++ print(t) ++ "]"
  | Option(t) => "Option(" ++ print(t) ++ ")"
  | Pair(t1, t2) => "(" ++ print(t1) ++ ", " ++ print(t2) ++ ")"
  | Arrow(t1, t2) => "(" ++ print(t1) ++ " -> " ++ print(t2) ++ ")"
  | Alias(name, [], _) => name
  | Alias(name, args, _) =>
    name ++ "(" ++ String.concat(List.map(args, ~f=print), ~sep=", ") ++ ")"
  };

let dedup = (names: list(string)): list(string) =>
  List.fold(names, ~init=[], ~f=(seen, a) =>
    List.mem(seen, a, ~equal=String.equal) ? seen : seen @ [a]
  );

/* In order of occurrence. */
let rec vars = (t: typ): list(string) =>
  switch (t) {
  | Int
  | Bool => []
  | Var(a) => [a]
  | List(t)
  | Option(t) => vars(t)
  | Pair(t1, t2)
  | Arrow(t1, t2) => dedup(vars(t1) @ vars(t2))
  | Alias(_, args, _) => dedup(List.concat_map(args, ~f=vars))
  };

/* Without its aliases. */
let rec expand = (t: typ): typ =>
  switch (t) {
  | Int
  | Bool
  | Var(_) => t
  | List(t) => List(expand(t))
  | Option(t) => Option(expand(t))
  | Pair(t1, t2) => Pair(expand(t1), expand(t2))
  | Arrow(t1, t2) => Arrow(expand(t1), expand(t2))
  | Alias(_, _, t) => expand(t)
  };

let rec instantiate = (args: list((string, typ)), t: typ): typ => {
  let go = instantiate(args);
  switch (t) {
  | Int => Int
  | Bool => Bool
  | Var(a) =>
    List.Assoc.find(args, a, ~equal=String.equal)
    |> Option.value(~default=Var(a))
  | List(t) => List(go(t))
  | Option(t) => Option(go(t))
  | Pair(t1, t2) => Pair(go(t1), go(t2))
  | Arrow(t1, t2) => Arrow(go(t1), go(t2))
  | Alias(name, args, t) => Alias(name, List.map(args, ~f=go), go(t))
  };
};

/* The aliases that types are written with: one that drops a parameter, one that
   reorders them and one without any. */
let alias_declarations = (prefix: string): list(string) =>
  List.map(["Const(x, y) = x", "Swap(x, y) = (y, x)", "T = Int"], ~f=alias =>
    "type " ++ prefix ++ alias
  );
let alias_items = String.concat(~sep="; ", alias_declarations(""));
let alias_module = "module lib = { " ++ alias_items ++ " }";

/* In an ill-typed program the names can start with one of these, which nothing
   binds: `gone.Const` has a module and `goneConst` a type function that is not
   there, and neither is a variable to quantify. */
let unbound = ["gone.", "gone"];

/* One use of them, each named after [prefix]; [t2] is dropped or comes first. */
let const = (prefix, t1, t2) => Alias(prefix ++ "Const", [t1, t2], t1);
let gen_alias = (prefix, gen: Gen.t(typ), rs): typ =>
  /* `goneT` would be a variable. */
  switch (Gen.int_bound(String.equal(prefix, "gone") ? 1 : 2, rs)) {
  | 0 =>
    let t = gen(rs);
    const(prefix, t, gen(rs));
  | 1 =>
    let t = gen(rs);
    let t' = gen(rs);
    Alias(prefix ++ "Swap", [t, t'], Pair(t', t));
  /* 2 */
  | _ => Alias(prefix ++ "T", [], Int)
  };

/* Where a piece of the program stands. */
type env = {
  /* the variables in scope with a type that is not a `poly` */
  values: list((string, typ)),
  /* the type variables that a written name can mean here, and the types that
     are declared under the name of one: the innermost first */
  bound: list(string),
  /* what the names of the aliases start with here */
  aliases: string,
  /* Whether the program says every type but the type arguments: it has no `[]`,
     no bare `None` and no function whose parameter has no type. What is
     wrong in such a program is then a use of a value that is not wrong itself,
     so that its type arguments are what they would be. */
  is_said: bool,
  /* Only the standalone programs bind same and apply. */
  with_helpers: bool,
};

/* Every program begins with a module of the aliases, whose name nothing in scope
   binds as a type. */
let empty_env = {
  values: [],
  bound: [],
  aliases: "lib.",
  is_said: false,
  with_helpers: true,
};

/* Whether its name means [a] here. It does not mean the variable of a `poly` in
   an alias or in a signature's line, nor one that another of its name hides. */
let writable = (env, a: string): bool =>
  switch (
    List.find(env.bound, ~f=b => String.equal(name_of(a), name_of(b)))
  ) {
  | Some(b) => String.equal(a, b)
  | None => false
  };

let fresh = (counter, prefix: string): string => {
  incr(counter);
  prefix ++ string_of_int(counter^);
};

let new_var = (counter, name: string): string => fresh(counter, name ++ "#");

/* What the full program calls a binder that nothing in it can mean, and what is
   said of types without that, without the numbers of renamed variables, and
   without the parentheses that a variable can have where it is bound. */
let unmistakable = (counter, a: string): string =>
  fresh(counter, name_of(a) ++ "_h");
let shown = (text: string): string =>
  text
  |> Str.global_replace(Str.regexp("_h[0-9]+\\|~[0-9]+"), "")
  |> Str.global_replace(Str.regexp("(\\([a-z][0-9]+\\))"), "\\1");

/* A list of binders, now and then with one in parentheses of its own. */
let binders = (names: list(string), rs): string =>
  List.map(names, ~f=a => Gen.int_bound(4, rs) == 0 ? "(" ++ a ++ ")" : a)
  |> String.concat(~sep=", ");

let typfun_of = (names: list(string), rs): src => {
  implicit: "",
  explicit: "typfun " ++ binders(names, rs) ++ " -> ",
};

let poly_of = (quantified: list(string), rs): string =>
  "poly " ++ binders(List.map(quantified, ~f=name_of), rs) ++ " -> ";

/* A type over the type variables [names], without functions if
   [first_order], so that its values can be compared. */
let rec gen_typ = (~aliases, ~first_order, names, fuel, rs): typ => {
  let leaf = rs =>
    Gen.oneof_list([Int, Bool] @ List.map(names, ~f=a => Var(a)), rs);
  let sub = rs => gen_typ(~aliases, ~first_order, names, fuel / 2, rs);
  fuel <= 1
    ? leaf(rs)
    : (
      switch (Gen.int_bound(first_order ? 6 : 7, rs)) {
      | 0 => List(sub(rs))
      | 1 => Option(sub(rs))
      | 2 =>
        let t1 = sub(rs);
        Pair(t1, sub(rs));
      | 3 => gen_alias(aliases, sub, rs)
      | 7 =>
        let t1 = sub(rs);
        Arrow(t1, sub(rs));
      /* 4, 5 and 6 */
      | _ => leaf(rs)
      }
    );
};

/* More than nested definitions can use up. A binder that is written can take
   one of the first again. */
let type_names = List.init(26, ~f=i => "t" ++ string_of_int(i));
let repeated_names = List.take(type_names, 3);

/* How a definition leaves its quantifier out. */
type form =
  /* `let f : t = e` */
  | Annotated
  /* `let f : poly a -> t = e`: only the `typfun` */
  | PolyAnnotated
  /* `let f(x : t1)(y : t2) : t = e` */
  | Sugar
  /* `let f = fun (x : t1) -> fun (y : t2) -> (e : t)` */
  | Literal
  /* `let f : poly a -> poly b -> t = typfun c -> e`: only the inner `typfun` */
  | Half
  /* `type P = poly a -> t in let f : P = e`: only the `typfun` */
  | Aliased
  /* `let f = e`, where a signature's line says `let f : t` */
  | Line;

/* A definition's parameters and result, over the type variables [names] and
   [outer]. One parameter is of each of [names], so that they have values, or an
   alias drops the name there. The result can be a list of such a one, which is
   the empty list. */
let gen_signature = (env, names, outer, fuel, rs): (list(typ), typ) => {
  let aliases = env.aliases;
  let (dropped, names) =
    List.partition_tf(names, ~f=_ =>
      Gen.int_bound(4, rs) == 0 && !env.is_said
    );
  let extra = gen_typ(~aliases, ~first_order=false, names @ outer, fuel, rs);
  let params =
    Gen.shuffle_list(
      [extra]
      @ List.map(names, ~f=a => Var(a))
      @ List.map(dropped, ~f=a => const(aliases, Int, Var(a))),
      rs,
    );
  let result = gen_typ(~aliases, ~first_order=true, names @ outer, fuel, rs);
  (
    params,
    switch (dropped) {
    | [a, ..._] when Gen.bool(rs) =>
      Gen.bool(rs) ? List(Var(a)) : Pair(result, List(Var(a)))
    | []
    | [_, ..._] => result
    },
  );
};

/* This signature with a result that is of type [want] at some type arguments, and
   the one that says so; or None if it has no variable for that. */
let at_result =
    ((params, result): (list(typ), typ), names, want: typ)
    : option(((list(typ), typ), (string, typ))) => {
  let given =
    List.find(names, ~f=a =>
      List.exists(params, ~f=t => Poly.equal(t, Var(a)))
    );
  switch (given, result, want) {
  | (_, List(Var(a)), List(t))
      when
        List.mem(names, a, ~equal=String.equal)
        && !List.exists(params, ~f=t => Poly.equal(t, Var(a))) =>
    Some(((params, result), (a, t)))
  | (Some(a), _, _) => Some(((params, Var(a)), (a, want)))
  | (None, _, _) => None
  };
};

let arrows = (params, result: typ): typ =>
  List.fold_right(params, ~init=result, ~f=(p, t) => Arrow(p, t));

/* A closed type for each of [names]. */
let gen_typ_args = (~aliases, names, fuel, rs): list((string, typ)) =>
  List.map(names, ~f=a =>
    (a, gen_typ(~aliases, ~first_order=true, [], fuel, rs))
  );

let print_typ_args = (args: list((string, typ))): string =>
  String.concat(List.map(args, ~f=((_, t)) => print(t)), ~sep=", ");

/* Whether each type variable of [t] has a value in scope. */
let has_values = (env, t: typ): bool =>
  List.for_all(vars(expand(t)), ~f=a =>
    List.exists(env.values, ~f=((_, t)) => Poly.equal(t, Var(a)))
  );

/* [ill]: some literals have the wrong type, the same ones on both sides. */
let rec gen_exp = (~ill, counter, env, fuel, t: typ, rs): src => {
  let gen = (~env=env, t, rs) =>
    gen_exp(~ill, counter, env, fuel / 2, t, rs);
  let literal = text =>
    same(ill && Gen.int_bound(4, rs) == 0 ? "\"ill\"" : text);
  let variables =
    List.filter(env.values, ~f=((_, t')) =>
      Poly.equal(expand(t), expand(t'))
    );
  let variable = () =>
    switch (variables) {
    | [] => None
    | [_, ..._] => Some(same(fst(Gen.oneof_list(variables, rs))))
    };
  let form = () =>
    switch (t) {
    | Int => literal(string_of_int(Gen.int_bound(9, rs)))
    | Bool => literal(Gen.bool(rs) ? "true" : "false")
    | Var(a) =>
      switch (variable()) {
      | Some(x) => x
      /* a type variable is used only where a value of it is in scope */
      | None => failf("no value of type %s", a)
      }
    | List(t) =>
      switch (
        env.is_said
          ? 1 + Gen.int_bound(1, rs)
          : fuel <= 1 || !has_values(env, t) ? 0 : Gen.int_bound(2, rs)
      ) {
      | 0 => same("[]")
      | 1 => cat([same("["), gen(t, rs), same("]")])
      /* 2 */
      | _ => cat([same("("), gen(t, rs), same(" :: [])")])
      }
    | Option(t) =>
      !env.is_said && (fuel <= 1 || !has_values(env, t) || Gen.bool(rs))
        ? same("None")
        : env.is_said && List.for_all(vars(t), ~f=writable(env))
            ? {
              let o = fresh(counter, "o");
              let e = gen(t, rs);
              cat([
                same(
                  "(let " ++ o ++ " : " ++ print(Option(t)) ++ " = Some(",
                ),
                e,
                same(") in " ++ o ++ ")"),
              ]);
            }
            : cat([same("Some("), gen(t, rs), same(")")])
    | Pair(t1, t2) =>
      let e1 = gen(t1, rs);
      cat([same("("), e1, same(", "), gen(t2, rs), same(")")]);
    | Arrow(t1, t2) =>
      let x = fresh(counter, "x");
      let binder =
        List.for_all(vars(t1), ~f=writable(env))
        && (env.is_said || Gen.bool(rs))
          ? "(" ++ x ++ " : " ++ print(t1) ++ ")" : x;
      let env = {
        ...env,
        values: [(x, t1), ...env.values],
      };
      cat([
        same("(fun " ++ binder ++ " -> "),
        gen(~env, t2, rs),
        same(")"),
      ]);
    | Alias(_, _, t) => gen(t, rs)
    };
  let with_definition = () => {
    let is_closed = List.is_empty(vars(t));
    let (definition, gen_use) =
      gen_definition(
        ~want=?is_closed ? Some(t) : None,
        ~ill,
        counter,
        env,
        fuel / 2,
        rs,
      );
    let (use, result) = gen_use(rs);
    if (is_closed && Poly.equal(result, t) && Gen.bool(rs)) {
      /* The use stands where [t] is expected, or beside others. */
      cat([
        same("("),
        definition,
        use,
        same(")"),
      ]);
    } else {
      let y = fresh(counter, "y");
      let env = {
        ...env,
        values: [(y, result), ...env.values],
      };
      cat([
        same("("),
        definition,
        same("let " ++ y ++ " = "),
        use,
        same(" in "),
        gen(~env, t, rs),
        same(")"),
      ]);
    };
  };
  let is_closed = List.is_empty(vars(t));
  /* What is made at a type, given to another function. */
  let use_same = (t, e) =>
    cat([
      same("same"),
      same("@<" ++ print(t) ++ ">"),
      same("("),
      e,
      same(")"),
    ]);
  /* A term of type [t] where [x] is a value of the closed type [t']. */
  let with_value = (x, t') => {
    let value = Gen.bool(rs) ? use_same(t', same(x)) : same(x);
    let e =
      Poly.equal(t, t') && Gen.bool(rs)
        ? use_same(t, same(x))
        : gen(
            ~env={
              ...env,
              values: [(x, t'), ...env.values],
            },
            t,
            rs,
          );
    /* A function given a variable whose type fits its parameter's but for a part,
       which says all the same what the type argument is. */
    let misfit = () => {
      let (f, y) = (fresh(counter, "f"), fresh(counter, "y"));
      let t' = print(t');
      let (param, typ, value) =
        Gen.oneof_list(
          [
            ("(a, Int)", "(" ++ t' ++ ", Bool)", "(" ++ x ++ ", true)"),
            ("[(Int, a)]", "[(Bool, " ++ t' ++ ")]", "[(true, " ++ x ++ ")]"),
            (
              "(Int -> (Int, a))",
              "(Int -> (Bool, " ++ t' ++ "))",
              "fun _ -> (true, " ++ x ++ ")",
            ),
            (
              "Option((a, Int))",
              "Option((" ++ t' ++ ", Bool))",
              "Some((" ++ x ++ ", true))",
            ),
          ],
          rs,
        );
      cat([
        same("(let " ++ f ++ " : "),
        {
          implicit: "",
          explicit: poly_of(["a"], rs),
        },
        same(param ++ " -> Int = "),
        typfun_of(["a"], rs),
        same("fun _ -> 1 in let " ++ y ++ " : " ++ typ ++ " = " ++ value),
        same(" in let _ = " ++ f ++ "@<" ++ t' ++ ">(" ++ y ++ ") in "),
        e,
        same(")"),
      ]);
    };
    /* A wrong use, in a definition of its own or in that around. */
    let wrong = [value, same(" ++ \"ill\"")];
    switch (env.is_said ? Gen.int_bound(8, rs) : 8) {
    | 0 =>
      cat([same("(let _ = "), ...wrong] @ [same(" in "), e, same(")")])
    | 1 =>
      cat(
        [same("(case "), ...wrong] @ [same(" | _ => "), e, same(" end)")],
      )
    | 2 => misfit()
    /* 3 to 8 */
    | _ => e
    };
  };
  let closed = rs =>
    gen_typ(~aliases=env.aliases, ~first_order=true, [], fuel / 2, rs);
  let taken_apart = () => {
    let t' = Gen.bool(rs) ? t : closed(rs);
    let x = fresh(counter, "x");
    let e' = gen(t', rs);
    let case = (whole, e, rules) =>
      cat(
        [same("(case "), use_same(whole, e), ...rules] @ [same(" end)")],
      );
    switch (Gen.int_bound(2, rs)) {
    | 0 =>
      case(
        List(t'),
        cat([same("["), e', same("]")]),
        [
          same(" | " ++ x ++ " :: _ => "),
          with_value(x, t'),
          same(" | [] => "),
          gen(t, rs),
        ],
      )
    | 1 =>
      case(
        Pair(t', Int),
        cat([same("("), e', same(", 1)")]),
        [same(" | (" ++ x ++ ", _) => "), with_value(x, t')],
      )
    /* 2: a constructor alone says nothing of its type arguments */
    | _ =>
      let o = fresh(counter, "o");
      cat([
        same("(let " ++ o ++ " : " ++ print(Option(t')) ++ " = Some("),
        e',
        same(") in "),
        case(
          Option(t'),
          same(o),
          [
            same(" | Some(" ++ x ++ ") => "),
            with_value(x, t'),
            same(" | None => "),
            gen(t, rs),
          ],
        ),
        same(")"),
      ]);
    };
  };
  let applied = () => {
    let t' = closed(rs);
    let x = fresh(counter, "x");
    let body =
      if (Gen.bool(rs)) {
        with_value(x, t');
      } else {
        let (m, y) = (fresh(counter, "N"), fresh(counter, "y"));
        cat([
          same("(module " ++ m ++ " = { let v = " ++ x ++ " } in "),
          same("let " ++ y ++ " = "),
          use_same(t', same(m ++ ".v")),
          same(" in "),
          with_value(y, t'),
          same(")"),
        ]);
      };
    cat([
      same("apply@<" ++ print(t') ++ ", " ++ print(t) ++ ">"),
      same("(fun " ++ x ++ " -> "),
      body,
      same(", "),
      gen(t', rs),
      same(")"),
    ]);
  };
  switch (
    fuel <= 1 ? 9 : Gen.int_bound(is_closed && env.with_helpers ? 13 : 9, rs)
  ) {
  | 0 => cat([same("("), gen(t, rs), same(")")])
  | 1 =>
    let e1 = gen(t, rs);
    cat([
      same("(if true then "),
      e1,
      same(" else "),
      gen(t, rs),
      same(")"),
    ]);
  | 2 =>
    let z = fresh(counter, "z");
    let e =
      gen(
        ~env={
          ...env,
          values: [(z, Int), ...env.values],
        },
        t,
        rs,
      );
    cat([same("(let " ++ z ++ " = 1 in "), e, same(")")]);
  | 3 => cat([same("(case 1 | _ => "), gen(t, rs), same(" end)")])
  | 4 => with_definition()
  | 5
  | 6 => variable() |> Option.value_or_thunk(~default=form)
  | 10 => use_same(t, gen(t, rs))
  | 11
  | 12 => taken_apart()
  | 13 => applied()
  /* 7, 8 and 9 */
  | _ => form()
  };
}

/* A definition, up to its `in`, a use of what it defines, and the type of
   the use, which is [want] if that can be. */
and gen_definition =
    (~want=?, ~ill, counter, env, fuel, rs): (src, Gen.t((src, typ))) => {
  let form =
    Gen.oneof_list(
      [Annotated, PolyAnnotated, Half, Sugar, Literal, Aliased],
      rs,
    );
  let new_names = gen_new_names(counter, env, form, rs);
  let signature =
    gen_signature(env, new_names, usable(env, new_names), fuel, rs);
  let (signature, wanted) =
    switch (Option.bind(want, ~f=at_result(signature, new_names))) {
    | Some((signature, arg)) => (signature, [arg])
    | None => (signature, [])
    };
  let (params, result) = signature;
  let quantified = quantified_in(new_names, signature);
  let form =
    switch (form, quantified) {
    /* It would leave nothing out. */
    | (Half, [_]) => PolyAnnotated
    | _ => form
    };
  let f = fresh(counter, "f");
  let definition =
    switch (form) {
    | PolyAnnotated when Gen.bool(rs) =>
      gen_together(~ill, counter, env, fuel, (f, quantified, signature), rs)
    | _ =>
      cat([
        gen_binding(
          ~ill,
          counter,
          env,
          fuel,
          form,
          f,
          ~quantified,
          signature,
          rs,
        ),
        same(" in "),
      ])
    };
  let is_half = Poly.equal(form, Half);
  let (copy, f) =
    !is_half && Gen.int_bound(2, rs) == 0
      ? gen_copy(~ill, counter, env, fuel, (f, quantified, signature), rs)
      : (same(""), f);
  let gen_use = rs => {
    let args =
      gen_typ_args(~aliases=env.aliases, quantified, fuel, rs)
      |> List.map(~f=((a, t)) =>
           (
             a,
             List.Assoc.find(wanted, a, ~equal=String.equal)
             |> Option.value(~default=t),
           )
         );
    let groups = is_half ? List.map(args, ~f=arg => [arg]) : [args];
    let use = (env, rs) =>
      cat(
        [
          same(f),
          ...List.map(groups, ~f=args =>
               same("@<" ++ print_typ_args(args) ++ ">")
             ),
        ]
        @ [gen_args(~ill, counter, env, fuel, args, params, rs)],
      );
    (
      gen_where_taken(counter, env, quantified, use, rs),
      instantiate(args, result),
    );
  };
  (cat([definition, copy]), gen_use);
}

/* [use], maybe where the name of a variable that it instantiates means another
   type. */
and gen_where_taken =
    (counter, env, quantified, use: env => Gen.t(src), rs): src =>
  if (Gen.bool(rs)) {
    let a = name_of(Gen.oneof_list(quantified, rs));
    let env = {
      ...env,
      bound: [new_var(counter, a), ...env.bound],
    };
    cat([same("(type " ++ a ++ " = Bool in "), use(env, rs), same(")")]);
  } else {
    use(env, rs);
  }

/* Those of [names] in a definition's type, in order of occurrence. */
and quantified_in = (names, (params, result)): list(string) =>
  List.filter(
    vars(arrows(params, result)),
    ~f=List.mem(names, ~equal=String.equal),
  )

/* Up to two variables for a definition of this form. A name that is in scope
   can be bound again where the binder is written, and is not quantified where
   it is left out. */
and gen_new_names = (counter, env, form, rs): list(string) => {
  let is_written =
    switch (form) {
    | PolyAnnotated
    | Half
    | Aliased => true
    | Annotated
    | Sugar
    | Literal
    | Line => false
    };
  let unbound =
    List.filter(type_names, ~f=a =>
      !List.exists(env.bound, ~f=b => String.equal(a, name_of(b)))
    );
  let names =
    is_written && Gen.bool(rs)
      ? Gen.shuffle_list(repeated_names, rs) : unbound;
  List.take(names, 1 + Gen.int_bound(1, rs))
  |> List.map(~f=new_var(counter));
}

/* An enclosing definition's variables that can be written beside [new_names],
   where a value of them is in scope. */
and usable = (env, new_names): list(string) =>
  List.filter(env.bound, ~f=a =>
    writable(
      {
        ...env,
        bound: new_names @ env.bound,
      },
      a,
    )
    && List.exists(env.values, ~f=((_, t)) => Poly.equal(t, Var(a)))
  )

/* A function literal, whose body is put into [around]. */
and gen_function =
    (~around=Fn.id, ~ill, counter, env, fuel, (params, result), rs): src => {
  let xs = List.map(params, ~f=t => (fresh(counter, "x"), t));
  let binder = ((x, t)) =>
    List.for_all(vars(t), ~f=writable(env)) && Gen.bool(rs)
      ? "(" ++ x ++ " : " ++ print(t) ++ ")" : x;
  cat([
    same(
      String.concat(List.map(xs, ~f=x => "fun " ++ binder(x) ++ " -> ")),
    ),
    around(
      gen_exp(
        ~ill,
        counter,
        {
          ...env,
          values: List.rev(xs) @ env.values,
        },
        fuel,
        result,
        rs,
      ),
    ),
  ]);
}

/* Functions defined together, up to the `in`: the given one, and another. Each
   names the other, and does not call it, as that might not end. */
and gen_together =
    (~ill, counter, env, fuel, (f, quantified, signature), rs): src => {
  let new_names = gen_new_names(counter, env, PolyAnnotated, rs);
  let signature' =
    gen_signature(env, new_names, usable(env, new_names), fuel, rs);
  let quantified' = quantified_in(new_names, signature');
  let g = fresh(counter, "f");
  let typ = (quantified, (params, result)) =>
    poly_of(quantified, rs) ++ print(arrows(params, result));
  let one = (quantified, signature, (other, others), rs) => {
    let args =
      List.map(others, ~f=_ => name_of(Gen.oneof_list(quantified, rs)));
    let u = fresh(counter, "u");
    let use =
      "(let "
      ++ u
      ++ " = fun (_ : Int) -> "
      ++ other
      ++ "@<"
      ++ String.concat(args, ~sep=", ")
      ++ "> in ";
    cat([
      typfun_of(List.map(quantified, ~f=name_of), rs),
      gen_function(
        ~around=body => cat([same(use), body, same(")")]),
        ~ill,
        counter,
        {
          ...env,
          bound: quantified @ env.bound,
        },
        fuel,
        signature,
        rs,
      ),
    ]);
  };
  let (t, t') = (typ(quantified, signature), typ(quantified', signature'));
  let e = one(quantified, signature, (g, quantified'), rs);
  let e' = one(quantified', signature', (f, quantified), rs);
  let labeled = Printf.sprintf("let (l=%s, m=%s) : (l=%s, m=%s) = (");
  let (pattern, entries) =
    switch (Gen.int_bound(3, rs)) {
    | 0 => (
        Printf.sprintf("let (%s, %s) : (%s, %s) = (", f, g, t, t'),
        [e, e'],
      )
    | 1 => (
        Printf.sprintf("let (%s : %s, %s : %s) = (", f, t, g, t'),
        [e, e'],
      )
    | 2 => (
        labeled(f, g, t, t'),
        [cat([same("l="), e]), cat([same("m="), e'])],
      )
    /* 3: in another order than their type */
    | _ => (
        labeled(f, g, t, t'),
        [cat([same("m="), e']), cat([same("l="), e])],
      )
    };
  cat([same(pattern), sep_by(", ", entries), same(") in ")]);
}

/* A second name for [f], up to the `in`, and the name. As [f] is a `poly`
   already, there is no `typfun` around it, whatever is beside it binds the names
   of the annotation: one there would not fit. */
and gen_copy =
    (~ill, counter, env, fuel, (f, quantified, (params, result)), rs)
    : (src, string) => {
  let g = fresh(counter, "f");
  let is_written = Gen.bool(rs);
  let outer =
    List.filter(vars(arrows(params, result)), ~f=a =>
      !List.mem(quantified, a, ~equal=String.equal)
    );
  if (!List.for_all(outer, ~f=writable(env))) {
    (same(""), f);
  } else {
    let taken = is_written ? outer : env.bound;
    let own =
      List.filter(type_names, ~f=a =>
        !List.exists(taken, ~f=b => String.equal(a, name_of(b)))
      )
      |> List.take(_, List.length(quantified))
      |> List.map(~f=new_var(counter));
    let to_own =
      instantiate(List.zip_exn(quantified, List.map(own, ~f=a => Var(a))));
    let (params, result) as signature = (
      List.map(params, ~f=to_own),
      to_own(result),
    );
    let t = arrows(params, result);
    /* A `type` between the annotation and the function can hide a name. */
    let another = (env', rs) => {
      let declared =
        List.take(
          env'.bound,
          List.length(env'.bound) - List.length(env.bound),
        );
      let (hidden, seen) =
        List.partition_tf(own, ~f=a =>
          List.exists(declared, ~f=b =>
            String.equal(name_of(a), name_of(b))
          )
        );
      let binder = a =>
        List.mem(hidden, a, ~equal=String.equal)
          ? unmistakable(counter, a) : name_of(a);
      cat([
        same("(if true then " ++ f ++ " else "),
        typfun_of(List.map(own, ~f=binder), rs),
        gen_function(
          ~ill,
          counter,
          {
            ...env',
            bound: seen @ env'.bound,
          },
          fuel,
          signature,
          rs,
        ),
        same(")"),
      ]);
    };
    let poly = poly_of(own, rs);
    (
      cat([
        same("let " ++ g ++ " : "),
        is_written
          ? same(poly)
          : {
            implicit: "",
            explicit: poly,
          },
        same(print(t) ++ " = "),
        gen_around(
          counter,
          env,
          ~used=[],
          List.map(own, ~f=name_of),
          t,
          (env, rs) => Gen.bool(rs) ? same(f) : another(env, rs),
          rs,
        ),
        same(" in "),
      ]),
      g,
    );
  };
}

/* [inner], which makes a term of type [t], in up to two forms that have beside
   it a use of a variable of the definition's annotation, one of [used], or
   another binder of one of its [names]. */
and gen_around =
    (counter, env, ~used, names, t, inner: env => Gen.t(src), rs): src => {
  let rec go = (n, env, rs) => {
    let rest = (~env=env, ~values=[], rs) =>
      go(
        n - 1,
        {
          ...env,
          values: values @ env.values,
        },
        rs,
      );
    let around = (before, ~env=env, ~values=[], after) =>
      cat([same(before), rest(~env, ~values, rs), same(after)]);
    let uses =
      List.filter(used, ~f=writable(env))
      |> List.concat_map(~f=v =>
           List.map([0, 1, 2, 3, 4, 5, 12, 13, 14, 15, 17, 18, 19], ~f=i =>
             (i, name_of(v), v)
           )
         );
    let binds =
      List.concat_map(names, ~f=a =>
        List.map([6, 7, 8, 9, 10, 16], ~f=i => (i, a, a))
      );
    let (form, a, v) =
      n <= 0
        ? (11, "", "")
        : Gen.oneof_list(
            [(11, "", "")]
            @ (List.is_empty(uses) || Gen.bool(rs) ? binds : uses),
            rs,
          );
    switch (form) {
    | 0 =>
      let g = fresh(counter, "g");
      around(
        "(let " ++ g ++ "(y : " ++ a ++ ") = y in ",
        ~values=[(g, Arrow(Var(v), Var(v)))],
        ")",
      );
    | 1 =>
      let z = fresh(counter, "z");
      around(
        "(let " ++ z ++ " : [" ++ a ++ "] = [] in ",
        ~values=[(z, List(Var(v)))],
        ")",
      );
    | 2 =>
      let (alias, z) = (fresh(counter, "T"), fresh(counter, "z"));
      around(
        "(type "
        ++ alias
        ++ " = "
        ++ a
        ++ " in let "
        ++ z
        ++ " : Option("
        ++ alias
        ++ ") = None in ",
        ~values=[(z, Option(Var(v)))],
        ")",
      );
    | 3 =>
      let e = rest(rs);
      cat([
        same("(if (let z : [" ++ a ++ "] = [] in true) then "),
        e,
        same(" else "),
        rest(rs),
        same(")"),
      ]);
    | 4 => around("(case ([] : [" ++ a ++ "]) | _ => ", " end)")
    | 5 =>
      List.for_all(vars(t), ~f=writable(env))
        ? around("((", ") : " ++ print(t) ++ ")") : rest(rs)
    /* The name is another's: a type's, */
    | 6 =>
      let z = fresh(counter, "z");
      around(
        "(type " ++ a ++ " = Int in let " ++ z ++ " : " ++ a ++ " = 1 in ",
        ~env={
          ...env,
          bound: [new_var(counter, a), ...env.bound],
        },
        ~values=[(z, Int)],
        ")",
      );
    | 7 =>
      around(
        "(let "
        ++ fresh(counter, "m")
        ++ " = { type "
        ++ a
        ++ " = Int; let v : "
        ++ a
        ++ " = 1 } in ",
        ")",
      )
    /* or that of a `poly`, whose `typfun` is left out. */
    | 8
    | 9
    | 10 =>
      let poly = poly_of([a], rs) ++ a ++ " -> " ++ a;
      let identity =
        cat([typfun_of([a], rs), same("fun (y : " ++ a ++ ") -> y")]);
      let (before, after) =
        switch (form) {
        | 8 => ("(let " ++ fresh(counter, "g") ++ " : " ++ poly ++ " = ", "")
        | 9 => (
            "(module " ++ fresh(counter, "G") ++ " : " ++ poly ++ " = ",
            "",
          )
        /* 10 */
        | _ => (
            "(let " ++ fresh(counter, "g") ++ " = ((",
            ") : (" ++ poly ++ "))",
          )
        };
      cat([
        same(before),
        identity,
        same(after ++ " in "),
        rest(rs),
        same(")"),
      ]);
    /* The uses below are ascriptions, as a `let` whose annotation has a name that
       is not bound would quantify it, and no error would tell.
       A use in the definition of an annotation that has the name further inside,
       which hides nothing: in a list, whose `typfun` is left out and calls its
       variable by no name one can write, */
    | 12 =>
      cat([
        same(
          "(let "
          ++ fresh(counter, "g")
          ++ " : ["
          ++ poly_of([a], rs)
          ++ a
          ++ " -> "
          ++ a
          ++ "] = [",
        ),
        typfun_of([unmistakable(counter, a)], rs),
        same("fun y -> (case ([] : [" ++ a ++ "]) | _ => y end)] in "),
        rest(rs),
        same(")"),
      ])
    /* in the result of a function, */
    | 13 =>
      around(
        Printf.sprintf(
          "(let %s : Int -> (poly %s -> %s -> %s) = (fun (_ : [%s]) -> fun _ -> typfun c -> fun y -> y)([]) in ",
          fresh(counter, "g"),
          a,
          a,
          a,
          a,
        ),
        ")",
      )
    /* or bound by a `rec`. */
    | 14 =>
      around(
        Printf.sprintf(
          "(let %s : (rec %s -> [%s]) = [(case ([] : [%s]) | _ => [] end)] in ",
          fresh(counter, "g"),
          a,
          a,
          a,
        ),
        ")",
      )
    /* A use in a signature's type (one in a proposition is slow to read, and
       Statics.ImplicitQuantification has it). */
    | 15 =>
      around(
        "(type " ++ fresh(counter, "S") ++ " = { type T = " ++ a ++ " } in ",
        ")",
      )
    /* A use in the entry of a tuple beside the one that has the name, where the
       labels say which is which. */
    | 17 =>
      let identity = cat([typfun_of([a], rs), same("fun y -> y")]);
      cat([
        same(
          Printf.sprintf(
            "(let (l = %s, %s) : (l = poly %s -> %s -> %s, Int) = (_ = (case ([] : [%s]) | _ => 1 end), ",
            fresh(counter, "g"),
            fresh(counter, "n"),
            a,
            a,
            a,
            a,
          ),
        ),
        identity,
        same(") in "),
        rest(rs),
        same(")"),
      ]);
    /* The name is also that of a module with types, whose type is no use, */
    | 16 =>
      let n = fresh(counter, "N");
      let (modules, t) =
        Gen.oneof_list(
          [
            ("let " ++ a ++ " = { type T = Int }", ".T"),
            ("module " ++ a ++ " = { type T = Int }", ".T"),
            ("module " ++ a ++ " = { module P = { type T = Int } }", ".P.T"),
            (
              "module " ++ n ++ " = { type T = Int } in let " ++ a ++ " = " ++ n,
              ".T",
            ),
          ],
          rs,
        );
      around(
        "(let "
        ++ fresh(counter, "m")
        ++ " = ("
        ++ modules
        ++ " in (1 : "
        ++ a
        ++ t
        ++ ")) in ",
        ")",
      );
    /* or of a module or a value without any, beside which it is one. */
    | 18 =>
      let n = fresh(counter, "N");
      let value =
        Gen.oneof_list(
          [
            "let " ++ a ++ " = 1",
            "let " ++ a ++ " = { let x = 1 }",
            "module " ++ a ++ " = { module P = { let x = 1 } }",
            "module " ++ n ++ " = { let x = 1 } in let " ++ a ++ " = " ++ n,
          ],
          rs,
        );
      around(
        "(let "
        ++ fresh(counter, "m")
        ++ " = ("
        ++ value
        ++ " in ([] : ["
        ++ a
        ++ "])) in ",
        ")",
      );
    /* A use in an item of a module that is an expression alone. */
    | 19 =>
      around(
        "(let "
        ++ fresh(counter, "m")
        ++ " = { ([] : ["
        ++ a
        ++ "]); let v = 1 } in ",
        ")",
      )
    /* 11 */
    | _ => inner(env, rs)
    };
  };
  go(Gen.int_bound(2, rs), env, rs);
}

/* A definition of [f] in this form, up to its `in`, or to the `;` of a
   module. It quantifies [quantified], the names of its type that nothing in
   [env] binds. */
and gen_binding =
    (~ill, counter, env, fuel, form, f, ~quantified, (params, result), rs)
    : src => {
  let t = arrows(params, result);
  let typfun = typfun_of(List.map(quantified, ~f=name_of), rs);
  let hidden_typfun = () =>
    typfun_of(List.map(quantified, ~f=unmistakable(counter)), rs);
  let poly = {
    implicit: "",
    explicit: poly_of(quantified, rs),
  };
  let env' = {
    ...env,
    bound: quantified @ env.bound,
  };
  let xs = List.map(params, ~f=t => (fresh(counter, "x"), t));
  let body = (~env=env', rs) =>
    gen_exp(
      ~ill,
      counter,
      {
        ...env,
        values: List.rev(xs) @ env.values,
      },
      fuel,
      result,
      rs,
    );
  let param = ((x, t)) => "(" ++ x ++ " : " ++ print(t) ++ ")";
  let funs = name =>
    String.concat(List.map(xs, ~f=p => "fun " ++ name(p) ++ " -> "));
  /* No name in it means one of [quantified]. */
  let hidden_body = rs => gen_exp(~ill, counter, env, fuel, t, rs);
  switch (form) {
  | Line =>
    cat([same("let " ++ f ++ " = "), hidden_typfun(), hidden_body(rs)])
  | Aliased =>
    let p = fresh(counter, "P");
    cat([
      same("type " ++ p ++ " = " ++ poly.explicit ++ print(t) ++ " in "),
      same("let " ++ f ++ " : " ++ p ++ " = "),
      hidden_typfun(),
      hidden_body(rs),
    ]);
  | Annotated =>
    /* the whole type, so not always a function literal at once */
    cat([
      same("let " ++ f ++ " : "),
      poly,
      same(print(t) ++ " = "),
      typfun,
      gen_around(
        counter,
        env',
        ~used=quantified,
        List.map(quantified, ~f=name_of),
        t,
        env => gen_exp(~ill, counter, env, fuel, t),
        rs,
      ),
    ])
  | PolyAnnotated =>
    cat([
      same("let " ++ f ++ " : " ++ poly.explicit ++ print(t) ++ " = "),
      typfun,
      gen_around(
        counter,
        env',
        ~used=quantified,
        List.map(quantified, ~f=name_of),
        t,
        (env, rs) =>
          gen_function(~ill, counter, env, fuel, (params, result), rs),
        rs,
      ),
    ])
  | Half =>
    /* The annotation's names, one `poly` for each, and what the `typfun` that is
       written calls the first. */
    let (first, others) = (
      List.hd_exn(quantified),
      List.tl_exn(quantified),
    );
    let own =
      new_var(
        counter,
        Gen.oneof_list(
          List.map(quantified, ~f=name_of) @ repeated_names,
          rs,
        ),
      );
    let to_own = instantiate([(first, Var(own))]);
    let (params, result) = (List.map(params, ~f=to_own), to_own(result));
    let (hidden, seen) =
      List.partition_tf(others, ~f=a =>
        String.equal(name_of(a), name_of(own))
      );
    let binder = a =>
      List.mem(hidden, a, ~equal=String.equal)
        ? unmistakable(counter, a) : name_of(a);
    let env' = {
      ...env,
      /* The annotation's first name means no other variable, though the
         definition calls that one otherwise. */
      bound: seen @ [own, new_var(counter, name_of(first)), ...env.bound],
    };
    cat(
      [
        same("let " ++ f ++ " : "),
        same(
          String.concat(List.map(quantified, ~f=a => poly_of([a], rs))),
        ),
        same(print(t) ++ " = typfun " ++ name_of(own) ++ " -> "),
        ...List.map(others, ~f=a => typfun_of([binder(a)], rs)),
      ]
      @ [
        gen_around(
          counter,
          env',
          ~used=seen,
          List.map(others, ~f=name_of),
          arrows(params, result),
          (env, rs) =>
            gen_function(~ill, counter, env, fuel, (params, result), rs),
          rs,
        ),
      ],
    );
  | Sugar =>
    let written = {
      implicit:
        f
        ++ String.concat(List.map(xs, ~f=param))
        ++ " : "
        ++ print(result)
        ++ " = ",
      explicit: f ++ " = " ++ typfun.explicit ++ funs(param) ++ "(",
    };
    let closed = {
      implicit: "",
      explicit: " : " ++ print(result) ++ ")",
    };
    cat([same("let "), written, body(rs), closed]);
  | Literal =>
    cat([
      same("let " ++ f ++ " = "),
      typfun,
      same(funs(param) ++ "("),
      body(rs),
      same(" : " ++ print(result) ++ ")"),
    ])
  };
}

/* Arguments for [params] at the type arguments [args]. */
and gen_args = (~ill, counter, env, fuel, args, params, rs): src =>
  cat(
    List.map(params, ~f=t =>
      cat([
        same("("),
        gen_exp(~ill, counter, env, fuel / 2, instantiate(args, t), rs),
        same(")"),
      ])
    ),
  );

/* A module whose signature's lines quantify, and a use of each with its type. An item may
   quantify variables of its own. No two of the names are the same, as an
   item's `a` is not its line's. */
let gen_module =
    (~ill, counter, outside, fuel, rs): (src, list((src, typ))) => {
  /* The module's own aliases, or those from outside. */
  let env =
    Gen.bool(rs)
      ? {
        ...outside,
        aliases: "",
      }
      : outside;
  let aliases = env.aliases;
  let members = String.is_empty(aliases) ? [same(alias_items)] : [];
  let names = rs =>
    List.init(1 + Gen.int_bound(1, rs), ~f=_ => fresh(counter, "v"));
  let fields =
    List.init(
      1 + Gen.int_bound(1, rs),
      ~f=_ => {
        let p = fresh(counter, "p");
        (p, gen_signature(env, names(rs), [], fuel, rs));
      },
    );
  let typ_of = ((params, result)) => arrows(params, result);
  let line = ((p, s)) => {
    let t = typ_of(s);
    cat([
      same("let " ++ p ++ " : "),
      {
        implicit: "",
        explicit: poly_of(vars(t), rs),
      },
      same(print(t)),
    ]);
  };
  let item = ((p, (params, result) as s)) => {
    let quantified = vars(typ_of(s));
    let form = Gen.oneof_list([Line, Line, Annotated, Sugar, Literal], rs);
    let own =
      switch (form) {
      | Line => quantified
      | Annotated
      | PolyAnnotated
      | Half
      | Sugar
      | Literal
      | Aliased => List.map(quantified, ~f=_ => fresh(counter, "w"))
      };
    let to_own =
      instantiate(List.zip_exn(quantified, List.map(own, ~f=a => Var(a))));
    gen_binding(
      ~ill,
      counter,
      env,
      fuel,
      form,
      p,
      ~quantified=own,
      (List.map(params, ~f=to_own), to_own(result)),
      rs,
    );
  };
  let signature =
    cat([
      same("{ "),
      sep_by("; ", members @ List.map(fields, ~f=line)),
      same(" }"),
    ]);
  let items =
    cat([
      same("{ "),
      sep_by("; ", members @ List.map(fields, ~f=item)),
      same(" }"),
    ]);
  let head =
    Gen.bool(rs)
      ? cat([same("module M : "), signature])
      : cat([same("type S = "), signature, same(" in module M : S")]);
  (
    cat([head, same(" = "), items, same(" in ")]),
    List.map(
      fields,
      ~f=((p, (params, result) as s)) => {
        let quantified = vars(typ_of(s));
        let args =
          gen_typ_args(~aliases=outside.aliases, quantified, fuel, rs);
        /* The module's own aliases have no name out here. */
        let params = List.map(params, ~f=expand);
        let use = (env, rs) =>
          cat([
            same("M." ++ p ++ "@<" ++ print_typ_args(args) ++ ">"),
            gen_args(~ill, counter, env, fuel, args, params, rs),
          ]);
        (
          gen_where_taken(counter, outside, quantified, use, rs),
          instantiate(args, expand(result)),
        );
      },
    ),
  );
};

let definition_of = (f, params, t, e) =>
  cat([
    same("let " ++ f ++ " : "),
    {
      implicit: "",
      explicit: "poly " ++ params ++ " -> ",
    },
    same(t ++ " = "),
    {
      implicit: "",
      explicit: "typfun " ++ params ++ " -> ",
    },
    same(e ++ " in "),
  ]);

/* A list whose elements get their labels from a function parameter, a
   variable in the list, or a result annotation. The type is chosen first.
   After shuffling, a literal may leave out any of its labels. */
let tuple_names = rs =>
  Gen.shuffle_list(["a", "b", "c", "d"], rs)
  |> List.take(_, 1 + Gen.int_bound(3, rs));
let gen_flat_tuples = (~ill, rs): src => {
  let names = tuple_names(rs);
  let tuple = entries =>
    cat([same("("), sep_by(", ", entries), same(")")]);
  let point =
    tuple(List.map(names, ~f=name => same(name ++ "=Int"))).implicit;
  let number = () => gen_exp(~ill=false, ref(0), empty_env, 0, Int, rs);
  let literal = (~omit, ~bad=false, ()) => {
    let entries =
      List.mapi(
        Gen.shuffle_list(names, rs),
        ~f=(i, name) => {
          let value = bad && i == 0 ? same("false") : number();
          omit && Gen.bool(rs) ? value : cat([same(name ++ "="), value]);
        },
      );
    tuple(entries);
  };
  let one = List.length(names) == 1;
  let omitted = () =>
    one ? same("n") : tuple(List.map(names, ~f=_ => number()));
  let branch = () =>
    Gen.bool(rs)
      ? cat([
          same("(if true then "),
          omitted(),
          same(" else "),
          literal(~omit=true, ()),
          same(")"),
        ])
      : cat([
          same("(case false | true => "),
          literal(~omit=true, ()),
          same(" | false => "),
          omitted(),
          same(" end)"),
        ]);
  /* Sometimes there is no type to decide between the literals. */
  let source = Gen.int_bound(ill && !one ? 3 : 2, rs);
  let entries = [
    omitted(),
    source == 3
      ? literal(~omit=false, ()) : literal(~omit=true, ~bad=ill, ()),
    Gen.bool(rs) ? branch() : literal(~omit=false, ()),
  ];
  let entries = source == 1 ? [same("p"), ...entries] : entries;
  let elements =
    cat([
      same("["),
      sep_by(", ", Gen.shuffle_list(entries, rs)),
      same("]"),
    ]);
  /* With no parameter or result annotation the mixed list keeps [?]. */
  let list_ty =
    source == 3 || source == 1 && ill ? "[?]" : "[" ++ point ++ "]";
  let (definition, call) =
    if (source == 0) {
      (
        definition_of(
          "run",
          "x, y",
          "([x], x -> y) -> [y]",
          "fun (xs, f) -> case xs | [] => [] | h :: _ => [f(h)] end",
        ),
        cat([
          same("run@<" ++ point ++ ",Int>("),
          elements,
          same(", read)"),
        ]),
      );
    } else {
      (
        definition_of("same", "x", "x -> x", "fun x -> x"),
        cat([same("same@<" ++ list_ty ++ ">("), elements, same(")")]),
      );
    };
  cat([
    definition,
    one ? same("let n = 2 in ") : same(""),
    switch (source) {
    | 0 =>
      same(
        "let read : "
        ++ point
        ++ " -> Int = fun r -> r."
        ++ List.hd_exn(names)
        ++ " in ",
      )
    | 1 =>
      cat([
        same("let p : " ++ point ++ " = "),
        literal(~omit=false, ()),
        same(" in "),
      ])
    /* Only the function and variable draws need a definition here. */
    | _ => same("")
    },
    same(source == 2 ? "let answer : " ++ list_ty ++ " = " : "let answer = "),
    call,
    same(" in answer"),
  ]);
};

/* Give the quantifier laws their two spellings of a definition, and
   a declaration for every displayed type variable to point to. */
let with_constructors = (decl, body) =>
  cat([
    definition_of("identity", "t", "t -> t", "fun x -> x"),
    same(decl ++ "let r = " ++ body ++ " in (r, identity@<Int>(0))"),
  ]);

let option_decl = "type Option(a) = + Some(a) + None in ";

/* Give a payload its labels through a value beside the application. */
let gen_constructor_tuple = (~ill, rs) => {
  let names = tuple_names(rs);
  let tuple = f =>
    "(" ++ String.concat(~sep=",", List.mapi(names, ~f)) ++ ")";
  let typ = tuple((_, l) => l ++ "=Int");
  let value = (i, _) => Int.to_string(i + 1);
  let payload = tuple((i, l) => l ++ "=" ++ value(i, l));
  let bare = tuple((i, l) => i == 0 && ill ? "true" : value(i, l));
  let pair = (a, b) => Gen.bool(rs) ? (a, b) : (b, a);
  /* In a disagreement, the supplied Bool still determines the
     argument. Writing the neighbor's Int instead puts an error at
     true and changes the tuple. No field order or instance for None
     follows from incompatible payloads. */
  let actual = ill ? tuple((i, _) => i == 0 ? "Bool" : "Int") : typ;
  let some = "Some@<" ++ actual ++ ">(" ++ bare ++ ")";
  let (x, y) = pair("p", some);
  let term =
    if (Gen.bool(rs)) {
      x ++ " == " ++ y;
    } else {
      let zs =
        Gen.oneof_list(
          [[], [some], ["None@<" ++ (ill ? "?" : typ) ++ ">"]],
          rs,
        );
      "["
      ++ String.concat(~sep=",", Gen.shuffle_list([x, y, ...zs], rs))
      ++ "]";
    };
  with_constructors(
    option_decl
    ++ "let p : Option("
    ++ typ
    ++ ") = Some@<"
    ++ typ
    ++ ">("
    ++ payload
    ++ ") in ",
    term,
  );
};

/* The former default for an argument without an expected type was ?.
   Keep this spelling as a reference for acceptance and evaluation, even
   where inference can now give a more precise type. */
let gen_unknown_constructor = rs => {
  let payload =
    Gen.oneof_list(["true", "1", "[2]", "(1,2)", "Some@<?>(3)"], rs);
  let (prefix, empty) =
    Gen.bool(rs) ? ("let n = None@<?> in ", "n") : ("", "None@<?>");
  let some = "Some@<?>(" ++ payload ++ ")";
  let (x, y) = Gen.bool(rs) ? (empty, some) : (some, empty);
  /* Both branches typecheck at ?. Run the one that fits the actual
     argument, so whichever use is checked first cannot fix its type. */
  let n = Int.to_string(Gen.int_bound(20, rs));
  let (k, value) = Gen.bool(rs) ? ("true", n) : ("false", "\"text\"");
  let dynamic = (scrutinee, arg) =>
    "let f = fun (k, u) -> case "
    ++ scrutinee
    ++ " | Some(v) => if k then string_of_int(v) else "
    ++ (Gen.bool(rs) ? "v" : "v ++ \"!\"")
    ++ " | None => \"\" end in f("
    ++ k
    ++ ", "
    ++ arg
    ++ ")";
  prefix
  ++ Gen.oneof_list(
       [
         dynamic("Some@<?>(u)", value),
         "case Some@<[?]>(([] : [?])) | Some(xs) => "
         ++ (
           Gen.bool(rs)
             ? "(" ++ n ++ "::xs,true::xs)" : "(true::xs," ++ n ++ "::xs)"
         )
         ++ " | _ => ([],[]) end",
         "let o : ? = Some@<?>((x="
         ++ n
         ++ ",y=true)) in "
         ++ "let q : Option((y=Bool,x=Int)) = o in "
         ++ "case q | Some(r) => r | None => (y=false,x=0) end",
         dynamic(
           "if true then u else " ++ empty,
           "Some@<?>(" ++ value ++ ")",
         ),
         x ++ " :: [" ++ y ++ "]",
         "[" ++ x ++ "] @ [" ++ y ++ "]",
         "[[" ++ x ++ "], [" ++ y ++ "]]",
         "if true then [" ++ x ++ "] else [" ++ y ++ "]",
         "Some@<?>(" ++ x ++ ") == Some@<?>(" ++ y ++ ")",
         "case " ++ empty ++ " | None => 0 | _ => 1 end",
         "let f = fun o -> case o | None => true | _ => false end in f("
         ++ empty
         ++ ")",
         "let f = fun x -> x == "
         ++ empty
         ++ " in (f("
         ++ x
         ++ "), f("
         ++ y
         ++ "))",
         "let f = fun x -> if true then x else "
         ++ empty
         ++ " in f("
         ++ some
         ++ ")",
         "let f = fun xs -> " ++ empty ++ " :: xs in f([" ++ some ++ "])",
         "let f = fun x -> [" ++ empty ++ ", x] in f(" ++ some ++ ")",
       ],
       rs,
     );
};

/* Values of one sum can determine different parameters. A nullary
   constructor can get all of them from its neighbors. */
let gen_constructors = rs => {
  let n = Int.to_string(Gen.int_bound(20, rs));
  let (prefix, typ, a, b) =
    Gen.oneof_list(
      [
        (
          option_decl ++ "let n = None in ",
          "Option(Int)",
          "Some@<Int>(" ++ n ++ ")",
          "n",
        ),
        (option_decl, "Option(Int)", "Some@<Int>(" ++ n ++ ")", "None@<Int>"),
        (
          option_decl,
          "(x=Option(Int),y=Option(Bool))",
          "(x=Some@<Int>(" ++ n ++ "),y=None@<Bool>)",
          "(x=None@<Int>,y=Some@<Bool>(true))",
        ),
        (
          "type Either(a,b) = + L(a) + R(b) in ",
          "Either(Int,Bool)",
          "L@<Int,Bool>(" ++ n ++ ")",
          "R@<Int,Bool>(true)",
        ),
        (
          "type Chain(a) = + Nil + Cons(a, Chain(a)) in ",
          "Chain(Int)",
          "Cons@<Int>(" ++ n ++ ",Nil@<Int>)",
          "Nil@<Int>",
        ),
        (
          "type P(a) = + E(Int) + F(P((a,a))) in let w : P(Int) = E@<Int>(1) in ",
          "P(Int)",
          "E@<Int>(" ++ n ++ ")",
          "w",
        ),
        (
          "type T = rec R -> "
          ++ (
            Gen.bool(rs)
              ? "abs a -> rec S -> + Leaf + One(R(a)) + Two(S)"
              : "rec S -> abs a -> + Leaf + One(R(a)) + Two(S(a))"
          )
          ++ " in let w : T(Int) = Two@<Int>(Leaf@<Int>) in ",
          "T(Int)",
          "Leaf@<Int>",
          "w",
        ),
      ],
      rs,
    );
  let (x, y) = Gen.bool(rs) ? (a, b) : (b, a);
  let body =
    Gen.oneof_list(
      [
        x ++ " :: [" ++ y ++ "]",
        "[" ++ x ++ "] @ [" ++ y ++ "]",
        "[" ++ x ++ "," ++ y ++ "]",
        "identity@<[" ++ typ ++ "]>([" ++ x ++ "," ++ y ++ "])",
        "if true then " ++ x ++ " else " ++ y,
        "case true | true => " ++ x ++ " | false => " ++ y ++ " end",
        x ++ " == " ++ y,
      ],
      rs,
    );
  with_constructors(prefix, body);
};
/* One labeled product under zero or more lists and pairs. The two
   inhabitants need not put their variables at the same depth. */
type shape =
  | Point
  | Elements(shape)
  | Beside(shape, bool, bool);

let gen_nested = (~mixed=false, rs) => {
  let names = Gen.shuffle_list(["a", "b", "c"], rs);
  let x = List.nth_exn(names, 0);
  let y = List.nth_exn(names, 1);
  let point = "(" ++ x ++ "=Int," ++ y ++ "=Int)";
  let named = "(" ++ x ++ "=1," ++ y ++ "=2)";
  let n = () => Int.to_string(Gen.int_bound(9, rs));
  let rec draw = depth =>
    depth == 0
      ? Point
      : Gen.bool(rs)
          ? Elements(draw(depth - 1))
          : Beside(draw(depth - 1), Gen.bool(rs), Gen.bool(rs));
  let shape = draw(Gen.int_bound(3, rs));
  let beside = (~named=false, left, a, b) => {
    let b = named ? "n=" ++ b : b;
    left ? "(" ++ a ++ "," ++ b ++ ")" : "(" ++ b ++ "," ++ a ++ ")";
  };
  let rec typ =
    fun
    | Point => point
    | Elements(t) => "[" ++ typ(t) ++ "]"
    | Beside(t, left, named) => beside(~named, left, typ(t), "Int");
  let list = e => "[" ++ e ++ "]";
  let singleton = e =>
    Gen.oneof_list(
      [list(e), "(" ++ e ++ " :: [])", "(" ++ list(e) ++ " @ [])"],
      rs,
    );
  let branch = (a, b) =>
    Gen.bool(rs)
      ? "(if true then " ++ a ++ " else " ++ b ++ ")"
      : "(case false | true => " ++ a ++ " | false => " ++ b ++ " end)";
  let rec inhabit = (t, typed, leaf) => {
    let term =
      switch (t) {
      | Point => leaf
      | Elements(t) => singleton(inhabit(t, typed, leaf))
      | Beside(t, left, named) =>
        beside(~named, left, inhabit(t, typed, leaf), n())
      };
    let term = Gen.int_bound(6, rs) == 0 ? branch(term, term) : term;
    typed && Gen.int_bound(3, rs) == 0
      ? "(let v : " ++ typ(t) ++ " = " ++ term ++ " in v)" : term;
  };
  let ty = typ(shape);
  let literal =
    Gen.oneof_list(
      [
        "(" ++ n() ++ "," ++ n() ++ ")",
        "(" ++ y ++ "=" ++ n() ++ "," ++ x ++ "=" ++ n() ++ ")",
      ],
      rs,
    );
  let value = same("let p = " ++ named ++ " in ");
  let identity = definition_of("same", "x", "x -> x", "fun x -> x");
  let call = (ty, arg) =>
    cat([identity, value, same("same@<" ++ ty ++ ">(" ++ arg ++ ")")]);
  let together = (a, b) => "[" ++ a ++ "," ++ b ++ "]";
  if (mixed) {
    /* Place the disagreement under the same lists and pairs on each
       side. The enclosing list is allowed to have element type ?. */
    let (a, b) =
      Gen.oneof_list(
        [
          ("(let r = (a=1) in r)", "true"),
          ("p", "(true,3)"),
          ("(let w = (" ++ x ++ "=p) in w)", "(" ++ x ++ "=1," ++ y ++ "=2)"),
          ("p", "(1,2,3)"),
          ("p", "true"),
          ("p", "(let u = (1,2) in u)"),
          ("(let t = (x=[p],y=0) in t)", "([(true,3),(1,2)],1)"),
          ("(let t = (x=p,y=0) in t)", "((let u=(1,2) in u),1)"),
          ("p", "(" ++ y ++ "=false," ++ x ++ "=1)"),
        ],
        rs,
      );
    let a = inhabit(shape, false, a);
    let a = Gen.bool(rs) ? "(let t = " ++ a ++ " in t)" : a;
    let b = inhabit(shape, false, b);
    call("[?]", Gen.bool(rs) ? together(a, b) : together(b, a));
  } else {
    let a = inhabit(shape, false, literal);
    let b = inhabit(shape, true, "p");
    let other = Gen.oneof_list(["true", n()], rs);
    switch (Gen.int_bound(9, rs)) {
    | 0 => call(ty, "(type T = " ++ ty ++ " in (" ++ b ++ " : T))")
    | 1 => call("[?]", together("p", other))
    | 2 => call("[?]", together(named, other))
    | 3 => call(list(ty), "(" ++ a ++ " :: " ++ list(b) ++ ")")
    | 4 => call(list(ty), "(" ++ list(a) ++ " @ " ++ list(b) ++ ")")
    | 5 => call(ty, branch(a, b))
    | 6 =>
      cat([
        definition_of("pair", "x", "(x,x) -> [x]", "fun (x,y) -> [x,y]"),
        value,
        same("pair@<" ++ ty ++ ">" ++ beside(Gen.bool(rs), a, b)),
      ])
    | 7 =>
      /* Supply the constructor argument type from outside the constructor. */
      cat([
        identity,
        same(
          "let o : Option("
          ++ ty
          ++ ") = same@<Option("
          ++ ty
          ++ ")>(Some("
          ++ a
          ++ ")) in o",
        ),
      ])
    /* All remaining draws exercise an ordinary list literal. */
    | _ => call(list(ty), together(a, b))
    };
  };
};

let gen_tuples = (~ill, rs) =>
  Gen.int_bound(2, rs) == 0
    ? gen_constructor_tuple(~ill, rs)
    : Gen.bool(rs) ? gen_flat_tuples(~ill, rs) : gen_nested(rs);

let gen_program = (~ill, ~is_said): Gen.t(src) =>
  rs => {
    let counter = ref(0);
    let fuel = 2 + Gen.int_bound(14, rs);
    let env =
      ill && Gen.int_bound(2, rs) == 0
        ? {
          ...empty_env,
          aliases: Gen.oneof_list(unbound, rs),
        }
        : {
          ...empty_env,
          is_said,
        };
    let (definition, uses) =
      Gen.int_bound(2, rs) == 0
        ? gen_module(~ill, counter, env, fuel, rs)
        : {
          let (definition, gen_use) =
            gen_definition(~ill, counter, env, fuel, rs);
          (definition, [gen_use(rs)]);
        };
    cat([
      same(alias_module ++ " in "),
      definition_of("same", "a", "a -> a", "fun x -> x"),
      definition_of(
        "apply",
        "a, b",
        "(a -> b, a) -> b",
        "fun (f, x) -> f(x)",
      ),
      definition,
      same("("),
      sep_by(", ", List.map(uses, ~f=fst) @ [same("0")]),
      same(")"),
    ]);
  };

/* Each callback binds a value or a function whose definition uses
   its argument. Leaving out the applications opens all those inputs
   at once. The written version gives the result type at every depth. */
let gen_callbacks = (~conflict=false, rs) => {
  let (ty, value) = Gen.bool(rs) ? ("Int", "2") : ("(a=Int)", "(a=2)");
  let callback = (x, body) => {
    let recursive = Gen.bool(rs);
    let (bind, use) =
      recursive || Gen.bool(rs) ? ("fun (_ : Int) -> ", "y(0)") : ("", "y");
    let guard = conflict ? "pair(1, true) == [1]" : "true";
    let body =
      if (recursive || conflict) {
        "if " ++ guard ++ " then " ++ body ++ " else " ++ (recursive ? use : x);
      } else {
        body;
      };
    Printf.sprintf("fun %s -> let y = %s%s in %s", x, bind, body, use);
  };
  let rec nest = (depth, arg) =>
    if (depth == 0) {
      (ty, arg);
    } else {
      let x = "x" ++ Int.to_string(depth);
      let (result, body) = nest(depth - 1, x);
      let callback = callback(x, body);
      (
        "[" ++ result ++ "]",
        Printf.sprintf("umap@<%s,%s>([%s], %s)", ty, result, arg, callback),
      );
    };
  if (conflict) {
    /* Unlike umap, run has no list to settle the input before the
       solver has to report the conflict. */
    cat([
      definition_of("pair", "a", "(a,a) -> [a]", "fun (x,y) -> [x,y]"),
      definition_of("run", "a,b", "(a -> b) -> (a -> b)", "fun f -> f"),
      same("run(" ++ callback("x", "x") ++ ")"),
    ]);
  } else {
    cat([
      definition_of(
        "umap",
        "a,b",
        "([a], a -> b) -> [b]",
        "fun (xs,f) -> case xs | [] => [] | x :: _ => [f(x)] end",
      ),
      same(snd(nest(Gen.int_range(2, 4, rs), value))),
    ]);
  };
};

/* The result parameter has no evidence. The input can be known
   or get its type from a hole. */
let gen_open_result = rs => {
  let (ty, input) =
    Gen.oneof_list([("Int", "1"), ("Bool", "true"), ("?", "?")], rs);
  cat([
    definition_of("empty", "a,b", "a -> [b]", "fun _ -> []"),
    same("empty@<" ++ ty ++ ",?>(" ++ input ++ ")"),
  ]);
};

let programs = (~ill, ~is_said) =>
  QCheck.make(
    Gen.oneof_weighted([
      (8, gen_program(~ill, ~is_said)),
      (1, gen_tuples(~ill)),
      (2, gen_constructors),
      (1, gen_callbacks(~conflict=false)),
      (1, gen_open_result),
    ]),
    ~print=p =>
    "left out: " ++ p.implicit ++ "\nwritten:  " ++ p.explicit
  );

/* The type of each use of a name, with its quantifiers. */
let types_of_names = (map: Statics.Map.t): list(string) =>
  Id.Map.fold(map, ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({
        user_term: { term: Var(x) | Constructor(x, _), _ },
        syn_ty,
        _,
      }) => [
        x ++ " : " ++ shown(Typ.pretty_print(syn_ty)),
        ...acc,
      ]
    /* the other infos are not of a name in an expression */
    | _ => acc
    }
  )
  |> List.sort(~compare=String.compare);

/* The infos of the program and its elaboration. */
let checked = (text: string): (Statics.Map.t, Exp.t) =>
  Statics.mk(
    CoreSettings.on,
    Builtins.ctx_init(Some(Int)),
    AtOnce.exp(text),
  );

let result = (elaborated: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elaborated));

let same_result = Alcotest.equal(Test_Evaluator_Prelude.testable_exp());

let marks = Test_Statics_AlphaRenaming.errors_in;

/* Whether statics inserted a `typfun` in what it elaborated. */
let inserts = (elaborated: Exp.t): bool => {
  let found = ref(false);
  let _ =
    Exp.map_term(
      ~f_tpat=
        (continue, tp) => {
          if (ImplicitQuantification.is_implicit_tpat(tp)) {
            found := true;
          };
          continue(tp);
        },
      elaborated,
    );
  found^;
};

/* Says what differs, which the two programs do not show. */
let same_lines = (left_out: list(string), written: list(string)): bool =>
  List.equal(String.equal, left_out, written)
  || QCheck.Test.fail_reportf(
       "left out:\n%s\nwritten:\n%s",
       String.concat(left_out, ~sep="\n"),
       String.concat(written, ~sep="\n"),
     );

/* [quick]: as many programs as take up to half a second. */
let law = (~quick, ~aims=[], ~is_said=false, ~count=1000, name, ~ill, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims,
    name,
    programs(~ill, ~is_said),
    holds,
  );

/* Every `let` of [e]: its pattern and its definition. */
let lets = (e: Exp.t): list((Pat.t, Exp.t)) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (e.term) {
          | Let(p, def, _) => found := [(p, def), ...found^]
          /* only a `let` has what is collected; map_term visits every node */
          | _ => ()
          };
          continue(e);
        },
      e,
    );
  found^;
};

let hide_pat = (p: Pat.t): Pat.t =>
  Pat.map_term(~f_typ=(_, t) => ImplicitQuantification.strip_typ(t), p);

let ctx = Builtins.ctx_init(Some(Int));

/* [ty] as text where [ctx] is in scope. */
let text_of = (~show_implicit_quantifiers, ctx: Ctx.t, ty: Typ.t): string =>
  Haz3lcore.(
    TypToSegment.typ_to_segment(
      ~settings=
        ProjectorInfo.seg_settings(~inline=true, ~show_implicit_quantifiers),
      ~ctx,
      ty,
    )
    |> Printer.of_segment(~holes="?")
  );

/* What a `let` annotated with this text has as its type there. */
let read_back = (ctx: Ctx.t, text: string): Typ.t => {
  let e = AtOnce.exp("let x : " ++ text ++ " = ? in x");
  let (map, _) = Statics.mk(CoreSettings.on, ctx, e);
  Option.value_exn(type_of(~static_map=map, e));
};

/* The types that a view shows, each with the ctx it is shown in: those of the
   program's terms and, of the variables in scope there, those of its own. */
let shown_types = (map: Statics.Map.t): list((Ctx.t, Typ.t)) => {
  let of_terms =
    Id.Map.data(map)
    |> List.filter_map(~f=(info: Info.t) =>
         switch (info) {
         | InfoExp({ syn_ty, typ_ctx, _ }) => Some((typ_ctx, syn_ty))
         /* the views of the other infos show no type of a value */
         | _ => None
         }
       );
  let builtins = List.length(Builtins.ctx_init(Some(Int)).entries);
  let of_variables = (ctx: Ctx.t) =>
    List.take(ctx.entries, List.length(ctx.entries) - builtins)
    |> List.filter_map(~f=(entry: Ctx.entry) =>
         switch (entry) {
         | VarEntry({ typ, _ }) => Some((ctx, typ))
         | TVarEntry(_)
         | ConstructorEntry(_)
         | LivelitEntry(_) => None
         }
       );
  let ctxs =
    List.fold(Id.Map.data(map), ~init=[], ~f=(ctxs, info) =>
      List.mem(ctxs, Info.ctx_of(info), ~equal=(a: Ctx.t, b: Ctx.t) =>
        phys_equal(a.entries, b.entries)
      )
        ? ctxs : [Info.ctx_of(info), ...ctxs]
    );
  of_terms @ List.concat_map(ctxs, ~f=of_variables);
};

/* Those of [shown_types] that an implicit `poly` is left out of, each with its
   body. What a type reads as depends on the types in scope alone, and most are
   shown again at each term and in the scope of each value: each is taken once
   for the types in scope. */
let shown_without_poly = (e: Exp.t): list((Ctx.t, Typ.t, Typ.t)) => {
  let seen = Hash_set.Poly.create();
  let is_new = (ctx: Ctx.t, ty) => {
    let types =
      List.filter_map(ctx.entries, ~f=(entry: Ctx.entry) =>
        switch (entry) {
        | TVarEntry({ id, _ }) => Some(id)
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => None
        }
      );
    switch (
      Hash_set.strict_add(
        seen,
        (Typ.pretty_print(ty), List.map(types, ~f=Id.to_string)),
      )
    ) {
    | Ok => true
    | Duplicate => false
    };
  };
  List.filter_map(
    shown_types(statics(e)),
    ~f=((ctx, ty)) => {
      let displayed = Typ.as_displayed(ty);
      switch (ImplicitQuantification.split_implicit_poly(displayed)) {
      | Some((_, body)) when is_new(ctx, ty) => Some((ctx, ty, body))
      | Some(_)
      | None => None
      };
    },
  );
};

/* What binds a variable in the type that it is in. */
type binder =
  | Quantifier
  /* The binder of a `rec` or an `abs`, by the id of its name. */
  | Constructor(Id.t);

/* The variables in a type, each where it is used and where it is bound, with the
   innermost binder of the type that has it, if any does. */
let vars_in = (ty: Typ.t) => {
  let found = ref([]);
  let around = ref([]);
  let note = (~as_root=false, id, x) => {
    let binder =
      as_root ? None : List.Assoc.find(around^, x, ~equal=TyVar.equal);
    found := [(id, x, binder, as_root), ...found^];
  };
  let under = (tp, binder: TPat.t => binder, go) => {
    let outside = around^;
    around :=
      List.filter_map(TPat.binders_of(tp), ~f=b =>
        TPat.tyvar_of_utpat(b) |> Option.map(~f=x => (x, binder(b)))
      )
      @ outside;
    let ty = go();
    around := outside;
    ty;
  };
  let rec visit = (ty: Typ.t) =>
    Typ.map_term(
      ~f_typ=
        (continue, t) =>
          switch (t.term) {
          | Var(x) =>
            note(Typ.rep_id(t), x);
            t;
          /* The leftmost single dot reads a value name. A type
             binder cannot bind it, even with the same spelling. */
          | Path(Select(left, _, _)) =>
            let root = Typ.strip_wrappers(left);
            switch (root.term) {
            | Var(x) =>
              note(~as_root=true, Typ.rep_id(root), x);
              t;
            | _ => continue(t)
            };
          /* The generic map turns a tag into a Var for id changes.
             In a sum only the payloads and unfinished entries can
             contain type variables. */
          | Sum(_) => TypWalk.map_parts(visit, t)
          | Poly(tp, _) => under(tp, _ => Quantifier, () => continue(t))
          | Rec(tp, _)
          | TypAbs(tp, _) =>
            under(
              tp,
              b => Constructor(TPat.rep_id(TPat.unwrap_parens(b))),
              () => continue(t),
            )
          /* No other form binds a variable for what is in it, but a signature
             for its `type`s, which has no binder to tell. */
          | _ => continue(t)
          },
      ~f_tpat=
        (continue, tp) => {
          switch (tp.term) {
          | Var(x) => note(TPat.rep_id(tp), x)
          /* No other form is a variable. */
          | _ => ()
          };
          continue(tp);
        },
      ty,
    );
  ignore(visit(ty));
  found^;
};

/* The first place of the text, whose nodes are in this [order], where one of
   these types has the variable free. */
let first_use =
    (order: Id.Map.t(int), x: string, tys: list(Typ.t)): option(Id.t) =>
  List.concat_map(tys, ~f=vars_in)
  |> List.filter_map(~f=((id, y, binder, as_root)) =>
       !as_root
       && String.equal(TyVar.written(y), x)
       && Option.is_none(binder)
         ? Id.Map.find(order, id) |> Option.map(~f=nth => (nth, id)) : None
     )
  |> List.min_elt(~compare=((n, _), (m, _)) => Int.compare(n, m))
  |> Option.map(~f=snd);

/* The names that a program binds, by the ids of their binders: one can be in
   parentheses. A `let` can bind a module, whose name is one in types too. */
let names_bound = (e: Exp.t): Id.Map.t((Id.t, string)) => {
  let found = ref(Id.Map.empty);
  let note = (binder, id, x) =>
    found := Id.Map.set(found^, ~key=binder, ~data=(id, x));
  let _ =
    Exp.map_term(
      ~f_tpat=
        (continue, tp) => {
          TPat.tyvar_of_utpat(tp)
          |> Option.iter(~f=x =>
               note(
                 TPat.rep_id(tp),
                 TPat.rep_id(TPat.unwrap_parens(tp)),
                 TyVar.written(x),
               )
             );
          continue(tp);
        },
      ~f_pat=
        (continue, p) => {
          switch (p.term) {
          | Var(x) => note(Pat.rep_id(p), Pat.rep_id(p), x)
          /* No other form is a name. */
          | _ => ()
          };
          continue(p);
        },
      ~f_mpat=
        (continue, mp) => {
          switch (mp.term) {
          | Var(x) => note(MPat.rep_id(mp), MPat.rep_id(mp), x)
          /* No other form is a name. */
          | _ => ()
          };
          continue(mp);
        },
      e,
    );
  found^;
};

/* The types written in an expression. */
let types_written = (e: Exp.t): list(Typ.t) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_typ=
        (_, t) => {
          found := [t, ...found^];
          t;
        },
      e,
    );
  found^;
};

/* Where the program writes the name of each variable that it binds, by the id of
   the binder, with the name. For the binder of an inserted `typfun`, which is
   found without what it carries, that is where the `poly` that it is for has the
   name, and if that is inserted too, or there is none, the first use in what is
   quantified: the annotation, or the function, whose parameters come first. */
let places =
    (e: Exp.t, order: Id.Map.t(int), map: Statics.Map.t)
    : Id.Map.t((Id.t, string)) => {
  let of_inserted = (ctx, ana, tp, body) => {
    let quantified =
      switch (MatchedTyp.head(ctx, ana).term) {
      | Poly(tp, ty) => List.map(TPat.binders_of(tp), ~f=b => (b, ty))
      /* Any other type has no variable for the `typfun`. */
      | _ => []
      };
    List.mapi(
      TPat.binders_of(tp),
      ~f=(i, b) => {
        let x =
          Option.value_map(
            TPat.tyvar_of_utpat(b),
            ~default="",
            ~f=TyVar.written,
          );
        let is_named = b' =>
          Option.exists(TPat.tyvar_of_utpat(b'), ~f=y =>
            String.equal(TyVar.written(y), x)
          );
        let place =
          switch (List.nth(quantified, i)) {
          | Some((b', ty)) when is_named(b') =>
            ImplicitQuantification.is_implicit_tpat(b')
              ? first_use(order, x, [ty])
              : Some(TPat.rep_id(TPat.unwrap_parens(b')))
          | Some(_)
          | None => first_use(order, x, types_written(body))
          };
        Option.map(place, ~f=place => (TPat.rep_id(b), (place, x)));
      },
    )
    |> List.filter_opt;
  };
  Id.Map.data(map)
  |> List.concat_map(~f=(info: Info.t) =>
       switch (info) {
       | InfoExp({
           user_term: { term: TypFun(tp, body, _), _ },
           ana,
           ctx,
           _,
         })
           when ImplicitQuantification.is_implicit_tpat(tp) =>
         of_inserted(ctx, ana, tp, body)
       /* Nothing else is an inserted `typfun`. */
       | _ => []
       }
     )
  |> List.fold(~init=names_bound(e), ~f=(places, (binder, place)) =>
       Id.Map.set(places, ~key=binder, ~data=place)
     );
};

/* The [shown_types], together where they are shown in one ctx, each once. */
let shown_by_scope = (map: Statics.Map.t): list((Ctx.t, list(Typ.t))) =>
  List.fold(
    shown_types(map),
    ~init=[],
    ~f=(scopes, (ctx, ty)) => {
      let (same, others) =
        List.partition_tf(scopes, ~f=((other: Ctx.t, _)) =>
          phys_equal(other.entries, ctx.entries)
        );
      let tys = List.concat_map(same, ~f=snd);
      [
        (ctx, List.mem(tys, ty, ~equal=phys_equal) ? tys : [ty, ...tys]),
        ...others,
      ];
    },
  );

/* What binds a variable that is shown. */
type bound_by =
  /* A `poly` in the shown type, or the one that is left out of it. */
  | Poly
  /* A `rec`, an `abs` or a `type` in the shown type, by the id of the name, but
     for a `type`. */
  | Inside(option(Id.t))
  /* A definition of the program around the place where it is shown, by the id
     of the binder: None if it is not in scope there, which is wrong. */
  | Program(option(Id.t))
  | Builtin
  /* Nothing there: a module that is out of scope. It has no site, which each
     type variable of a definition has. */
  | Nothing;

/* A variable where it is shown, [nth] being the type. */
type shown_use = {
  nth: int,
  as_root: bool,
  bound_by,
  shown: Typ.shown_var,
};

/* Each use in these types, which are shown together in ctx. */
let uses_in = (ctx: Ctx.t, tys: list(Typ.t)): list(shown_use) => {
  let left_out =
    List.map(tys, ~f=ty =>
      ImplicitQuantification.leave_out_poly(ctx, ty)
      |> Option.value_map(~default=[], ~f=fst)
    );
  let tys = List.map(tys, ~f=ImplicitQuantification.shown_type(ctx));
  let show = Typ.show_vars_in(~ctx, tys);
  List.map2_exn(tys, left_out, ~f=(ty, left_out) => (ty, left_out))
  |> List.concat_mapi(~f=(nth, (ty, left_out)) => {
       let (ty, shown) = show(ty);
       let is_in = List.mem(~equal=TyVar.equal);
       let free = Typ.free_vars(ty);
       List.map(vars_in(ty), ~f=((id, x, binder, as_root)) =>
         switch (Id.Map.find(shown, id)) {
         | Some(shown) => {
             nth,
             as_root,
             bound_by:
               switch (binder) {
               | Some(Quantifier) => Poly
               | Some(Constructor(id)) => Inside(Some(id))
               | None when is_in(left_out, x) => Poly
               | None when !is_in(free, x) => Inside(None)
               | None
                   when TyVar.equal(x, TyVar.at(TyVar.written(x), Builtin)) =>
                 Builtin
               | None =>
                 let site =
                   as_root
                     ? Option.map(
                         Ctx.lookup_var_named(ctx, x), ~f=(v: Ctx.var_entry) =>
                         v.id
                       )
                     : Ctx.lookup_tvar_id(ctx, x);
                 switch (site) {
                 | Some(id) => Program(Some(id))
                 | None =>
                   Option.is_none(TyVar.site(x)) ? Nothing : Program(None)
                 };
               },
             shown,
           }
         | None =>
           QCheck.Test.fail_reportf(
             "nothing says how %s shows",
             TyVar.show(x),
           )
         }
       );
     });
};

/* Compare spellings as they are read. In (t, t.T, t..T), only
   the second t names a value. The single dot distinguishes it.
   Two value roots still need distinct spellings even if different
   members follow them. */
let text_of_var =
    ({ shown: { written, tag, _ }, as_root, _ }: shown_use): string =>
  written ++ Option.value(tag, ~default="") ++ (as_root ? "." : "");

/* A shown type variable leads to where the program writes its name, unless a
   `poly` of the type binds it: that name stands for no place. */
let leads_to_its_name =
    (
      places: Id.Map.t((Id.t, string)),
      { bound_by, shown: { site, written, _ }, _ },
    )
    : bool => {
  let place = binder => Option.map(Id.Map.find(places, binder), ~f=fst);
  switch (bound_by) {
  | Poly => Option.is_none(site)
  | Program(binder) =>
    Option.is_some(site)
    && Option.equal(Id.equal, site, Option.bind(binder, ~f=place))
  | Inside(binder) =>
    switch (Option.bind(binder, ~f=place)) {
    | Some(place) => Option.equal(Id.equal, site, Some(place))
    /* One that is there twice has an id of its own the second time: it leads to
       a binder of its name. */
    | None =>
      Option.bind(site, ~f=Id.Map.find(places))
      |> Option.exists(~f=((_, x)) => String.equal(x, written))
    }
  | Builtin
  | Nothing => true
  };
};

/* Two different variables never look alike in types that are shown together,
   but for those that types bind themselves: each type is read by itself. */
let look_apart = (a: shown_use, b: shown_use): bool =>
  switch (a.bound_by, b.bound_by) {
  | (Poly | Inside(_), _)
  | (_, Poly | Inside(_)) => true
  | (Program(_) | Builtin | Nothing, Program(_) | Builtin | Nothing) =>
    TyVar.equal(a.shown.var, b.shown.var)
    || !String.equal(text_of_var(a), text_of_var(b))
  };

/* No primed name is free in the shown type: a prime is for a variable that the
   type binds itself. */
let has_no_free_prime = ({ bound_by, shown: { tag, _ }, _ }): bool =>
  switch (bound_by) {
  | Program(_) => !Option.exists(tag, ~f=String.mem(_, '\''))
  | Poly
  | Inside(_)
  /* No type variables, and in scope there is no place of their names. */
  | Builtin
  | Nothing => true
  };

/* Whether each variable of [ty] reads as itself, and none has a tag, which is
   not in the text. */
let is_legible = (ctx: Ctx.t, ty: Typ.t): bool =>
  Id.Map.for_all(
    snd(Typ.show_vars_in(~ctx, [ty], ty)), ~f=({ tag, _ }: Typ.shown_var) =>
    Option.is_none(tag)
  );

/* What the reader takes the rest of a type for whose `poly` is left out: with the
   names that nothing binds quantified in the order in which the text has them. */
let read_as = (ctx: Ctx.t, ~left_out: list(TyVar.t), body: Typ.t): Typ.t => {
  let is_unbound = x =>
    Option.is_none(Ctx.lookup_tvar(ctx, x))
    && !
         List.is_empty(
           ImplicitQuantification.free_tvars(~ctx, [Typ.temp(Var(x))]),
         );
  let found =
    List.filter(Typ.free_vars(~types_only=true, body), ~f=x =>
      List.mem(left_out, x, ~equal=TyVar.equal) || is_unbound(x)
    );
  switch (List.map(found, ~f=x => TPat.temp(Var(x)))) {
  | [] => body
  | [tp] => Poly(tp, body) |> Typ.temp
  | [_, _, ..._] as tps => Poly(Tuple(tps) |> TPat.temp, body) |> Typ.temp
  };
};

/* A type as a message has it (as does the inspector, by the same two functions),
   what is left of it without its `poly`, and what the text is read as there:
   the type itself, but that the `poly` that is left out binds the variables in
   the order in which the text has them, and only those. An alias that is out of
   scope can drop or reorder them: `M.f` of type `Const(Int, a) -> Int` is
   `Int -> Int` outside of M. None if a variable of the program has a tag, which
   is not in the text that is read. */
let in_message = (ctx: Ctx.t, ty: Typ.t): option((string, Typ.t, Typ.t)) => {
  /* A local name can retain a phantom variable or reorder the
     parameters. Read the visible name with its arguments, just as
     when a human copies it. If a name stands for the whole poly,
     there is no binder to reconstruct from the text. */
  let named = Naming.called_applied(ctx, ty);
  let (left_out, body) =
    ImplicitQuantification.leave_out_poly(ctx, named)
    |> Option.value(~default=([], named));
  let is_left_out = List.mem(left_out, ~equal=TyVar.equal);
  let (_, shown) = Typ.show_vars_in(~ctx, [ty], body);
  Id.Map.for_all(shown, ~f=({ var, tag, _ }: Typ.shown_var) =>
    Option.is_none(tag) || is_left_out(var)
  )
    ? Some((
        Haz3lcore.ErrorPrint.Print.typ_among(ctx, [ty], ty),
        body,
        read_as(ctx, ~left_out, body),
      ))
    : None;
};

let with_primes = QuickAndSlow.aim("types that need primes");
let with_tags =
  QuickAndSlow.aim(~minimum=100, "variables from outside that need a tag");

/* The law of the variables in the types that a program's views show. */
let shows_its_variables = (text: string): bool => {
  let (e, segment) = AtOnce.exp_and_segment(text);
  let order =
    Haz3lcore.Segment.ids(segment)
    |> List.foldi(~init=Id.Map.empty, ~f=(nth, order, id) =>
         Id.Map.set(order, ~key=id, ~data=nth)
       );
  let map = statics(e);
  let places = places(e, order, map);
  let says = (property, use, holds) =>
    holds
    || QCheck.Test.fail_reportf(
         "%s: %s (%s)",
         property,
         text_of_var(use),
         TyVar.show(use.shown.var),
       );
  List.for_all(
    shown_by_scope(map),
    ~f=((ctx, tys)) => {
      /* One of each look, to compare the others with. */
      let looks = Hashtbl.create((module String));
      let first_alike = use =>
        Hashtbl.find_or_add(looks, text_of_var(use), ~default=() => use);
      List.for_all(
        uses_in(ctx, tys),
        ~f=use => {
          let alike =
            switch (use.bound_by) {
            | Poly
            | Inside(_) => use
            | Program(_) =>
              if (Option.is_some(use.shown.tag)) {
                QuickAndSlow.reach(with_tags);
              };
              first_alike(use);
            | Builtin
            | Nothing => first_alike(use)
            };
          says(
            "does not lead to its name",
            use,
            leads_to_its_name(places, use),
          )
          && says("looks like another", use, look_apart(use, alike))
          && says("is free and has a prime", use, has_no_free_prime(use));
        },
      );
    },
  );
};

let quantify = p => fst(ImplicitQuantification.quantify_pat(~ctx, p));

let wrap = (~scope, ~ana, e: Exp.t): option(Exp.t) =>
  ImplicitQuantification.(
    wrap_exp(~ctx, ~ana, ~own=[], ~scope, ~chain=empty_chain, e)
  )
  |> Option.map(~f=fst);

let tests = (
  "ImplicitQuantification.Laws",
  List.concat([
    law(
      ~quick=2,
      "a program means what it does with its quantifiers written out",
      ~ill=false,
      p => {
        let (left_out, e) = checked(p.implicit);
        let (written, e') = checked(p.explicit);
        List.is_empty(marks(left_out))
        && List.is_empty(marks(written))
        && same_lines(types_of_names(left_out), types_of_names(written))
        && same_result(result(e), result(e'));
      },
    ),
    law(
      ~quick=2,
      "an ill-typed program has the errors it has with its quantifiers written out",
      ~ill=true,
      p => {
        let (left_out, e) = checked(p.implicit);
        let (written, e') = checked(p.explicit);
        same_lines(marks(left_out), marks(written))
        && same_result(result(e), result(e'));
      },
    ),
    law(
      ~quick=2,
      "quantifiers are inserted only where they are left out",
      ~ill=false,
      p =>
      inserts(snd(checked(p.implicit)))
      && !inserts(snd(checked(p.explicit)))
    ),
    law(
      ~quick=2,
      "a type copied without its poly reads back as itself",
      ~ill=false,
      p =>
      List.for_all(
        shown_without_poly(AtOnce.exp(p.implicit)),
        ~f=((ctx, ty, body)) => {
          let shown = (~show_implicit_quantifiers) =>
            text_of(~show_implicit_quantifiers, ctx, ty);
          let with_poly = shown(~show_implicit_quantifiers=true);
          let text = shown(~show_implicit_quantifiers=false);
          String.equal(text, with_poly)
          || !is_legible(ctx, body)
          || Typ.fast_equal(
               Typ.normalize(ctx, Typ.as_displayed(ty)),
               Typ.normalize(ctx, read_back(ctx, text)),
             )
          || QCheck.Test.fail_reportf("%s\nis shown as:\n%s", with_poly, text);
        },
      )
    ),
    law(
      ~quick=2,
      ~aims=[with_primes],
      "a type in the inspector or a message reads back as itself, without its poly",
      ~ill=false,
      p =>
      List.for_all(
        shown_without_poly(AtOnce.exp(p.implicit)), ~f=((ctx, ty, _)) =>
        switch (in_message(ctx, ty)) {
        | None => true
        | Some((text, body, expected)) =>
          if (String.mem(text, '\'')) {
            QuickAndSlow.reach(with_primes);
          };
          let read = read_back(ctx, text);
          Typ.fast_equal(
            Typ.normalize(ctx, expected),
            Typ.normalize(ctx, read),
          )
          /* Nor does the text have a `poly` that nobody wrote. */
          && Bool.equal(
               String.is_prefix(text, ~prefix="poly "),
               String.is_prefix(Typ.pretty_print(body), ~prefix="poly "),
             )
          || QCheck.Test.fail_reportf(
               "%s\nis shown as:\n%s\nwhich reads as:\n%s",
               Typ.pretty_print(ty),
               text,
               Typ.pretty_print(read),
             );
        }
      )
    ),
    law(
      ~quick=1,
      ~aims=[with_tags],
      "a shown type variable leads to where its name is written, two never look alike, and none that is free has a prime",
      ~ill=false,
      p =>
      List.for_all([p.implicit, p.explicit], ~f=shows_its_variables)
    ),
    [
      test_case(
        "a sum shows its payload variables, even when one has its tag's name",
        `Quick,
        () => {
          let ty =
            parse_typ("poly T -> (+ T(T) + Empty + Other(+ Nested(T)))");
          let written =
            uses_in(ctx, [ty]) |> List.map(~f=u => u.shown.written);
          check(
            list(string),
            "one binder and both uses",
            ["T", "T", "T"],
            written,
          );
        },
      ),
      /* The one case of the quick run seldom has a tag. */
      test_case(
        "the same of programs in which variables need tags or places",
        `Quick,
        () =>
        List.iter(
          [
            "let f : a -> Int = fun x -> let g : poly a -> a -> Int = fun y -> type a = Bool in let z = (x, y) in 1 in 1 in f",
            "typfun t -> fun (p:t) -> module t={type T=Int} in (p, (1:t.T))",
            "module t={type T=Int} in typfun t -> fun (p:t) -> (p, (1:t.T))",
            "module t={type T=Int} in type t={type T=Bool} in ((true:t..T),(1:t.T))",
            "module t={type T=Bool} in let a=(true:t.T) in module t={type T=Int} in (a,(1:t.T))",
            /* One place for both. */
            "type P = poly a -> a -> Int in let f : P = fun x -> let g : P = fun y -> type a = Bool in let z = (x, y) in 1 in 1 in f",
            /* One that the type binds itself, and that has a place. */
            "let x : rec t -> [t] = ? in x",
          ],
          ~f=text =>
          check(bool, text, true, shows_its_variables(text))
        )
      ),
    ],
    /* `Poly.equal`: ids and all. */
    law(
      ~quick=12,
      "hiding what quantification inserted gives back the program",
      ~ill=false,
      p =>
      List.for_all(
        lets(AtOnce.exp(p.implicit)),
        ~f=((p, def)) => {
          let quantified = quantify(p);
          let ana =
            switch (quantified.term) {
            | Asc(_, t) => t
            /* `programs` binds only variables, and one without an annotation is
               checked against `?` */
            | _ => Typ.temp(Unknown(SynSwitch))
            };
          Poly.equal(hide_pat(quantified), p)
          && Poly.equal(quantify(quantified), quantified)
          && (
            switch (
              wrap(
                ~scope=
                  ImplicitQuantification.(
                    enter(annotate(ctx, written_type(quantified), def), def)
                  ),
                ~ana,
                def,
              )
            ) {
            | Some(wrapped) =>
              !Poly.equal(wrapped, def)
              && Poly.equal(ImplicitQuantification.strip_exp(wrapped), def)
            | None => true
            }
          );
        },
      )
    ),
  ]),
);
