/* Laws of implicit quantification (#1270). A random program is generated as
   the two texts of one program: one that leaves its quantifiers out, and one
   with every `poly` and `typfun` written by hand. The generator knows the
   type variables it uses, so what the second text says does not depend on
   ImplicitQuantification.

   Generated: functions, lists, tuples, options, `if`, `let`, `case` and
   parentheses, definitions with an annotation, a header or an alias of a
   `poly`, definitions nested in others whose variables they may use, `let`s,
   `type`s, `if`s, `case`s and ascriptions around an annotated definition's
   function that use its variables too, and modules whose signature's lines quantify, given through an alias or not. Not
   generated: recursive types and recursive functions, which
   Statics.ImplicitQuantification covers by example. */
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
  | Var(string)
  | List(typ)
  | Option(typ)
  | Pair(typ, typ)
  | Arrow(typ, typ);

let rec print = (t: typ): string =>
  switch (t) {
  | Int => "Int"
  | Bool => "Bool"
  | Var(a) => a
  | List(t) => "[" ++ print(t) ++ "]"
  | Option(t) => "Option(" ++ print(t) ++ ")"
  | Pair(t1, t2) => "(" ++ print(t1) ++ ", " ++ print(t2) ++ ")"
  | Arrow(t1, t2) => "(" ++ print(t1) ++ " -> " ++ print(t2) ++ ")"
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
  };
};

/* Where a piece of the program stands. */
type env = {
  /* the variables in scope with a type that is not a `poly` */
  values: list((string, typ)),
  /* the type variables bound here */
  bound: list(string),
  /* the type variables of values here that no written name finds: those of a
     `poly` in an alias or in a signature's line */
  hidden: list(string),
};

let empty_env = {
  values: [],
  bound: [],
  hidden: [],
};

let fresh = (counter, prefix: string): string => {
  incr(counter);
  prefix ++ string_of_int(counter^);
};

/* A type over the type variables [names], without functions if
   [first_order], so that its values can be compared. */
let rec gen_typ = (~first_order, names, fuel, rs): typ => {
  let leaf = rs =>
    Gen.oneof_list([Int, Bool] @ List.map(names, ~f=a => Var(a)), rs);
  let sub = rs => gen_typ(~first_order, names, fuel / 2, rs);
  fuel <= 1
    ? leaf(rs)
    : (
      switch (Gen.int_bound(first_order ? 5 : 6, rs)) {
      | 0 => List(sub(rs))
      | 1 => Option(sub(rs))
      | 2 =>
        let t1 = sub(rs);
        Pair(t1, sub(rs));
      | 6 =>
        let t1 = sub(rs);
        Arrow(t1, sub(rs));
      /* 3, 4 and 5 */
      | _ => leaf(rs)
      }
    );
};

/* More than nested definitions can use up. */
let type_names = List.init(26, ~f=i => "t" ++ string_of_int(i));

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
  /* `type P = poly a -> t in let f : P = e`: only the `typfun` */
  | Aliased
  /* `let f = e`, where a signature's line says `let f : t` */
  | Line;

/* A definition's parameters and result, over the type variables [names] and
   [outer]. One parameter is of each of [names], so that they have values. */
let gen_signature = (names, outer, fuel, rs): (list(typ), typ) => {
  let extra = gen_typ(~first_order=false, names @ outer, fuel, rs);
  let params =
    Gen.shuffle_list([extra, ...List.map(names, ~f=a => Var(a))], rs);
  (params, gen_typ(~first_order=true, names @ outer, fuel, rs));
};

let arrows = (params, result: typ): typ =>
  List.fold_right(params, ~init=result, ~f=(p, t) => Arrow(p, t));

/* A closed type for each of [names]. */
let gen_typ_args = (names, fuel, rs): list((string, typ)) =>
  List.map(names, ~f=a => (a, gen_typ(~first_order=true, [], fuel, rs)));

let print_typ_args = (args: list((string, typ))): string =>
  String.concat(List.map(args, ~f=((_, t)) => print(t)), ~sep=", ");

/* [ill]: some literals have the wrong type, the same ones on both sides. */
let rec gen_exp = (~ill, counter, env, fuel, t: typ, rs): src => {
  let gen = (~env=env, t, rs) =>
    gen_exp(~ill, counter, env, fuel / 2, t, rs);
  let literal = text =>
    same(ill && Gen.int_bound(4, rs) == 0 ? "\"ill\"" : text);
  let variables =
    List.filter(env.values, ~f=((_, t')) => Poly.equal(t, t'));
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
      switch (fuel <= 1 ? 0 : Gen.int_bound(2, rs)) {
      | 0 => same("[]")
      | 1 => cat([same("["), gen(t, rs), same("]")])
      /* 2 */
      | _ => cat([same("("), gen(t, rs), same(" :: [])")])
      }
    | Option(t) =>
      fuel <= 1 || Gen.bool(rs)
        ? same("None") : cat([same("Some("), gen(t, rs), same(")")])
    | Pair(t1, t2) =>
      let e1 = gen(t1, rs);
      cat([same("("), e1, same(", "), gen(t2, rs), same(")")]);
    | Arrow(t1, t2) =>
      let x = fresh(counter, "x");
      let writable =
        !
          List.exists(
            vars(t1),
            ~f=List.mem(env.hidden, ~equal=String.equal),
          );
      let binder =
        writable && Gen.bool(rs) ? "(" ++ x ++ " : " ++ print(t1) ++ ")" : x;
      let env = {
        ...env,
        values: [(x, t1), ...env.values],
      };
      cat([
        same("(fun " ++ binder ++ " -> "),
        gen(~env, t2, rs),
        same(")"),
      ]);
    };
  let with_definition = () => {
    let (definition, use, result) =
      gen_definition(~ill, counter, env, fuel / 2, rs);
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
  switch (fuel <= 1 ? 9 : Gen.int_bound(9, rs)) {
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
  /* 7, 8 and 9 */
  | _ => form()
  };
}

/* A definition, up to its `in`, a use of what it defines, and the type of
   the use. */
and gen_definition = (~ill, counter, env, fuel, rs): (src, src, typ) => {
  let new_names =
    List.take(
      List.filter(type_names, ~f=a =>
        !List.mem(env.bound @ env.hidden, a, ~equal=String.equal)
      ),
      1 + Gen.int_bound(1, rs),
    );
  /* an enclosing definition's variables, where a value of them is in scope */
  let outer =
    List.filter(env.bound, ~f=a =>
      List.exists(env.values, ~f=((_, t)) => Poly.equal(t, Var(a)))
    );
  let (params, result) = gen_signature(new_names, outer, fuel, rs);
  let t = arrows(params, result);
  let quantified =
    List.filter(vars(t), ~f=a =>
      !List.mem(env.bound, a, ~equal=String.equal)
    );
  let f = fresh(counter, "f");
  let form =
    Gen.oneof_list([Annotated, PolyAnnotated, Sugar, Literal, Aliased], rs);
  let definition =
    gen_binding(
      ~ill,
      counter,
      env,
      fuel,
      form,
      f,
      ~quantified,
      (params, result),
      rs,
    );
  let args = gen_typ_args(quantified, fuel, rs);
  (
    cat([definition, same(" in ")]),
    cat([
      same(f ++ "@<" ++ print_typ_args(args) ++ ">"),
      gen_args(~ill, counter, env, fuel, args, params, rs),
    ]),
    instantiate(args, result),
  );
}

/* [inner], which makes a term of type [t], in up to two forms that use a
   variable of the definition's annotation beside the part that has the type of
   the whole. */
and gen_around = (counter, env, names, t, inner: env => Gen.t(src), rs): src => {
  let rec go = (n, env, rs) => {
    let a = Gen.oneof_list(names, rs);
    let rest = (~values=[], rs) =>
      go(
        n - 1,
        {
          ...env,
          values: values @ env.values,
        },
        rs,
      );
    let around = (before, ~values=[], after) =>
      cat([same(before), rest(~values, rs), same(after)]);
    switch (n <= 0 ? 6 : Gen.int_bound(6, rs)) {
    | 0 =>
      let g = fresh(counter, "g");
      around(
        "(let " ++ g ++ "(y : " ++ a ++ ") = y in ",
        ~values=[(g, Arrow(Var(a), Var(a)))],
        ")",
      );
    | 1 =>
      let z = fresh(counter, "z");
      around(
        "(let " ++ z ++ " : [" ++ a ++ "] = [] in ",
        ~values=[(z, List(Var(a)))],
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
        ~values=[(z, Option(Var(a)))],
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
    | 5 => around("((", ") : " ++ print(t) ++ ")")
    /* 6 */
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
  let binders = String.concat(quantified, ~sep=", ");
  let typfun = {
    implicit: "",
    explicit: "typfun " ++ binders ++ " -> ",
  };
  let poly = {
    implicit: "",
    explicit: "poly " ++ binders ++ " -> ",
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
  let hidden_body = rs =>
    gen_exp(
      ~ill,
      counter,
      {
        ...env,
        hidden: quantified @ env.hidden,
      },
      fuel,
      t,
      rs,
    );
  switch (form) {
  | Line => cat([same("let " ++ f ++ " = "), typfun, hidden_body(rs)])
  | Aliased =>
    let p = fresh(counter, "P");
    cat([
      same("type " ++ p ++ " = " ++ poly.explicit ++ print(t) ++ " in "),
      same("let " ++ f ++ " : " ++ p ++ " = "),
      typfun,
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
        quantified,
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
        quantified,
        t,
        (env, rs) => cat([same(funs(fst)), body(~env, rs)]),
        rs,
      ),
    ])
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

/* A module whose signature's lines quantify, and a use of each. An item may
   quantify variables of its own. No two of the names are the same, as an
   item's `a` is not its line's. */
let gen_module = (~ill, counter, fuel, rs): (src, list(src)) => {
  let names = rs =>
    List.init(1 + Gen.int_bound(1, rs), ~f=_ => fresh(counter, "v"));
  let fields =
    List.init(
      1 + Gen.int_bound(1, rs),
      ~f=_ => {
        let p = fresh(counter, "p");
        (p, gen_signature(names(rs), [], fuel, rs));
      },
    );
  let typ_of = ((params, result)) => arrows(params, result);
  let line = ((p, s)) => {
    let t = typ_of(s);
    cat([
      same("let " ++ p ++ " : "),
      {
        implicit: "",
        explicit: "poly " ++ String.concat(vars(t), ~sep=", ") ++ " -> ",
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
      | Sugar
      | Literal
      | Aliased => List.map(quantified, ~f=_ => fresh(counter, "w"))
      };
    let to_own =
      instantiate(List.zip_exn(quantified, List.map(own, ~f=a => Var(a))));
    gen_binding(
      ~ill,
      counter,
      empty_env,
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
      sep_by("; ", List.map(fields, ~f=line)),
      same(" }"),
    ]);
  let items =
    cat([
      same("{ "),
      sep_by("; ", List.map(fields, ~f=item)),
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
      ~f=((p, (params, _) as s)) => {
        let args = gen_typ_args(vars(typ_of(s)), fuel, rs);
        cat([
          same("M." ++ p ++ "@<" ++ print_typ_args(args) ++ ">"),
          gen_args(~ill, counter, empty_env, fuel, args, params, rs),
        ]);
      },
    ),
  );
};

let gen_program = (~ill): Gen.t(src) =>
  rs => {
    let counter = ref(0);
    let fuel = 2 + Gen.int_bound(14, rs);
    let (definition, uses) =
      Gen.int_bound(2, rs) == 0
        ? gen_module(~ill, counter, fuel, rs)
        : {
          let (definition, use, _) =
            gen_definition(~ill, counter, empty_env, fuel, rs);
          (definition, [use]);
        };
    cat([
      definition,
      same("("),
      sep_by(", ", uses @ [same("0")]),
      same(")"),
    ]);
  };

let programs = (~ill) =>
  QCheck.make(gen_program(~ill), ~print=p =>
    "left out: " ++ p.implicit ++ "\nwritten:  " ++ p.explicit
  );

/* As the editor loads a program. Test_Statics_Prelude.parse_exp types it in
   one character at a time, which takes minutes for this many programs. */
let parse = (text: string): Exp.t =>
  switch (Haz3lcore.FastParse.of_text(~root=Exp, text)) {
  | Some(segment) => Haz3lcore.MakeTerm.go(segment).term
  | None => failf("did not parse: %s", text)
  };

/* The type of each use of a name, with its quantifiers. */
let types_of_names = (e: Exp.t): list(string) =>
  Id.Map.fold(
    statics(e), ~init=[], ~f=(~key as _, ~data as info: Info.t, acc) =>
    switch (info) {
    | InfoExp({
        user_term: { term: Var(x) | Constructor(x, _), _ },
        syn_ty,
        _,
      }) => [
        x ++ " : " ++ Typ.pretty_print(syn_ty),
        ...acc,
      ]
    /* the other infos are not of a name in an expression */
    | _ => acc
    }
  )
  |> List.sort(~compare=String.compare);

let elaborate = (e: Exp.t): Exp.t =>
  snd(Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e));

let result = (e: Exp.t): Exp.t =>
  fst(Evaluator.evaluate(~env=Builtins.env_init, elaborate(e)));

let same_result = Alcotest.equal(Test_Evaluator_Prelude.testable_exp());

let marks = Test_Statics_AlphaRenaming.errors;

/* Whether statics inserted a `typfun` in [e]. */
let inserts = (e: Exp.t): bool => {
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
      elaborate(e),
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

let law = (name, ~count, ~ill, holds) =>
  QCheck_alcotest.to_alcotest(
    ~speed_level=`Quick,
    QCheck.Test.make(~name, ~count, programs(~ill), holds),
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

let quantify = p => fst(ImplicitQuantification.quantify_pat(~ctx, p));

let wrap = (~in_scope, ~ana, e: Exp.t): option(Exp.t) =>
  ImplicitQuantification.(
    wrap_exp(~ctx, ~ana, ~own=[], ~in_scope, ~chain=empty_chain, e)
  )
  |> Option.map(~f=fst);

let tests = (
  "ImplicitQuantification.Laws",
  [
    law(
      "a program means what it does with its quantifiers written out",
      ~count=200,
      ~ill=false,
      p => {
        let (left_out, written) = (parse(p.implicit), parse(p.explicit));
        List.is_empty(marks(left_out))
        && List.is_empty(marks(written))
        && same_lines(types_of_names(left_out), types_of_names(written))
        && same_result(result(left_out), result(written));
      },
    ),
    law(
      "an ill-typed program has the errors it has with its quantifiers written out",
      ~count=150,
      ~ill=true,
      p => {
        let (left_out, written) = (parse(p.implicit), parse(p.explicit));
        same_lines(marks(left_out), marks(written))
        && same_result(result(left_out), result(written));
      },
    ),
    law(
      "quantifiers are inserted only where they are left out",
      ~count=150,
      ~ill=false,
      p =>
      inserts(parse(p.implicit)) && !inserts(parse(p.explicit))
    ),
    /* `Poly.equal`: ids and all. */
    law(
      "hiding what quantification inserted gives back the program",
      ~count=150,
      ~ill=false,
      p =>
      List.for_all(
        lets(parse(p.implicit)),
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
                ~in_scope=ImplicitQuantification.pat_binders(quantified),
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
  ],
);
