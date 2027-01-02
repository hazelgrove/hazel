/* The types on a binder: in `(p : T1) : T2` the names of p get their types and
   places from T1, and T2 is the type of the whole, in a `let`, a recursive one
   and a `fix`. The laws come first; the binders they are tried on, below. */

open Language;
open Test_Statics_TypeEquality;

/* A program, and what can be seen of it from outside */
type seen = {
  ty: Typ.t,
  errors: list(string),
  result: string,
  /* whether it stops before it is one, with a function in it */
  stops: bool,
};

/* A binder of functions, their definition, with the names in it used or not,
   and an expression that calls them. */
type case = {
  binder: string,
  /* the outermost type on it, and its labels, one for each name */
  whole: string,
  labels: list(string),
  calling: string,
  unused: string,
  /* the names stand in it, where evaluation does not look at them */
  idle: string,
  calls: string,
  /* Each function's call both on its own and in the group. */
  functions: list((string, string, string)),
  plain: option(int),
};

let let_ = (binder, def, body) =>
  Printf.sprintf("let %s = %s in %s", binder, def, body);
let fix = (binder, def) => Printf.sprintf("(fix %s -> %s)", binder, def);

/* Two programs have the same type. */
let same_type = (a: seen, b: seen): bool => Typ.fast_equal(a.ty, b.ty);

/* Two programs have the same errors. */
let same_errors = (a: seen, b: seen): bool =>
  List.equal(String.equal, a.errors, b.errors);

/* Two programs have the same result. */
let same_result = (a: seen, b: seen): bool =>
  String.equal(a.result, b.result);

/* The names of a `let` are bound in its definition: it is a recursive one. Where
   the size of the definition is not that of the binder's type, it is not. */
let binds_its_names = (program: seen): bool =>
  !
    List.exists(
      program.errors,
      ~f=String.is_substring(~substring="not bound"),
    );

/* The elaboration of a recursive `let`, or of a `fix`, has the type that the
   program has, whatever types are on the binder. */
let elaboration_keeps_types = ({ binder, calling, calls, _ }: case): bool =>
  Test_Statics_ElabTypes.(
    holds(let_(binder, calling, calls))
    && holds(let_(binder, fix(binder, calling), calls))
  );

/* A `fix` whose body does not use its names is its body. */
let unused_fix_is_its_body = (see, { binder, unused, calls, _ }: case): bool => {
  let fixed = see(let_(binder, fix(binder, unused), calls));
  let plain = see(let_(binder, unused, calls));
  same_type(fixed, plain)
  && same_errors(fixed, plain)
  && same_result(fixed, plain);
};

/* What a function, or each of a tuple of them, gives, taken by position and by
   label */
let looks_at = (plain, labels: list(string), value: string): list(string) =>
  switch (labels) {
  | []
  | [_] => [value ++ "(1)"]
  | _ =>
    let call = (i, name) =>
      Poly.equal(plain, Some(i)) ? name : name ++ "(1)";
    let names = List.mapi(labels, ~f=(i, _) => Printf.sprintf("p%d", i));
    let tuple = parts => "(" ++ String.concat(~sep=", ", parts) ++ ")";
    [
      Printf.sprintf(
        "case %s | %s => %s end",
        value,
        tuple(names),
        tuple(List.mapi(names, ~f=call)),
      ),
      ...List.filter_mapi(labels, ~f=(i, label) =>
           String.is_empty(label)
             ? None : Some(call(i, value ++ "." ++ label))
         ),
    ];
  };

/* The whole is of the outermost type on the binder: a `fix` whose body does not use
   its names gives what its body of that type does, by position and by label. Where
   neither gives a value, the casts on its functions may differ. */
let whole_is_of_the_outer_type =
    (see, { binder, whole, labels, plain, unused, _ }: case): bool =>
  List.for_all2_exn(
    looks_at(plain, labels, fix(binder, unused)),
    looks_at(plain, labels, Printf.sprintf("(%s : %s)", unused, whole)),
    ~f=(of_fix, of_body) => {
      let (fixed, plain) = (see(of_fix), see(of_body));
      same_result(fixed, plain)
      || fixed.stops
      && plain.stops
      || QCheck.Test.fail_reportf(
           "`%s` gives %s, but\n`%s` gives %s",
           of_fix,
           fixed.result,
           of_body,
           plain.result,
         );
    },
  );

/* A recursive `let` whose names are never looked at is the `let` without them. */
let idle_recursion_is_a_let =
    (see, { binder, unused, idle, calls, _ }: case): bool => {
  let recursive = see(let_(binder, idle, calls));
  let plain = see(let_(binder, unused, calls));
  QCheck.assume(binds_its_names(recursive));
  same_type(recursive, plain)
  && same_errors(recursive, plain)
  && same_result(recursive, plain);
};

/* A recursive `let` is the `let` of its definition with the names bound once more:
   what a recursive call finds is what the `let` gives its body. */
let unrolls = (see, { binder, calling, calls, _ }: case): bool => {
  let recursive = see(let_(binder, calling, calls));
  let unrolled =
    see(let_(binder, "(" ++ let_(binder, calling, calling) ++ ")", calls));
  QCheck.assume(binds_its_names(recursive));
  same_type(recursive, unrolled)
  && same_errors(recursive, unrolled)
  && same_result(recursive, unrolled);
};

/* Each independent function in a recursive tuple gives what it gives alone. */
let same_as_alone = (see, { binder, calling, functions, _ }: case) =>
  !List.is_empty(functions)
  && List.for_all(
       functions,
       ~f=((name, def, call)) => {
         let alone = see(let_(name, def, call));
         let together = see(let_(binder, calling, call));
         List.is_empty(alone.errors)
         && List.is_empty(together.errors)
         && Option.is_some(Int.of_string_opt(alone.result))
         && same_result(alone, together)
         || QCheck.Test.fail_reportf(
              "%s alone gives %s, in the group %s. Errors: %s",
              call,
              alone.result,
              together.result,
              String.concat(~sep=", ", alone.errors @ together.errors),
            );
       },
     );

/* What is seen of a program. An error counts once, as a `fix` repeats the binder
   of its `let`, and is known by the part of the binder it is on. That of an
   expression would show the definition. Of a result that waits for a match, only
   that it does: it has the definition in it, which the two programs write
   differently. */
let see = (src: string): seen => {
  let exp = Test_Statics_ParameterizedTypes.parse_menhir_exp(src);
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  let errors =
    Id.Map.fold(info_map, ~init=[], ~f=(~key as _, ~data as info, errors) =>
      switch (Info.marks_of(info)) {
      | [] => errors
      | marks =>
        open Haz3lcore.ErrorPrint;
        let on =
          switch (info) {
          | InfoExp(_) => "an expression"
          /* a part of the binder */
          | InfoPat(_)
          | InfoTyp(_)
          | InfoTPat(_)
          | InfoLabel(_)
          | InfoMod(_)
          | InfoSig(_)
          | InfoHyp(_)
          | InfoMPat(_)
          | InfoDrv(_)
          | Secondary(_) => term_string_of(info)
          };
        [string_of_marks(info, marks) ++ " in " ++ on, ...errors];
      }
    )
    |> List.dedup_and_sort(~compare=String.compare);
  let ty =
    switch (Statics.Map.lookup_exp(Exp.rep_id(exp), info_map)) {
    | Some({ elab_syn_ty, _ }) => elab_syn_ty
    | None => Test_Statics_ElabTypes.unknown
    };
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let has = (cls: Exp.cls): bool => {
    let found = ref(false);
    ignore(
      Exp.map_term(
        ~f_exp=
          (continue, e: Exp.t) => {
            if (Poly.equal(Exp.cls_of_term(e.term), cls)) {
              found := true;
            };
            continue(e);
          },
        result,
      ),
    );
    found^;
  };
  {
    ty,
    errors,
    result: has(Exp.Let) ? "waits" : Test_Statics_ElabTypes.text(result),
    stops: has(Exp.Fun),
  };
};

/* In a mixed group a closed entry stands anywhere among the functions.
   The comparison with single functions leaves off annotations. The laws
   about annotations need a written outer type, so they put `?` on it.
   Otherwise one to three names, each with a label or without, which may be another's too.
   One to three types on the whole, and up to two on each name. A type can be `?`,
   say more or less than the others or conflict with them, and have the labels
   of the binder, others, in another order, or none. */
let case = (~mixed, ~annotate=true, rs): case => {
  let names = List.take(["f", "g", "h"], 1 + below(3, rs));
  let plain = mixed ? Some(below(List.length(names) + 1, rs)) : None;
  let names =
    switch (plain) {
    | None => names
    | Some(i) =>
      let (left, right) = List.split_n(names, i);
      left @ ["v", ...right];
    };
  let label = () =>
    pick([Unwritten, Unwritten, Name("x"), Name("y"), Name("z")], rs);
  let labels =
    List.map(names, ~f=name =>
      mixed ? pick([Unwritten, Name(name)], rs) : label()
    );
  let results =
    List.map(names, ~f=name =>
      mixed && !String.equal(name, "v") ? Int : pick([Int, Bool], rs)
    );
  let fn = result =>
    switch (below(6, rs)) {
    | 0
    | 1 => Hole
    | 2 => Arrow(Hole, result)
    | 3 => Arrow(Int, Hole)
    | 4 => Arrow(Int, pick([Int, Bool], rs))
    | _ => Arrow(Int, result)
    };
  /* the type written last */
  let outermost = ref("");
  let typed = (~least, ~most, binder, ty: unit => typ) =>
    Fn.apply_n_times(
      ~n=least + below(most - least + 1, rs),
      binder => {
        let ty = print(ty());
        outermost := ty;
        Printf.sprintf("(%s : %s)", binder, ty);
      },
      binder,
    );
  let tuple = parts =>
    switch (parts) {
    | [part] => part
    | _ => "(" ++ String.concat(~sep=", ", parts) ++ ")"
    };
  let labeled = (label, part) => print_label(label) ++ part;
  let whole = () =>
    switch (results) {
    | [result] => fn(result)
    | _ when below(4, rs) == 0 => Hole
    | _ =>
      let entries =
        switch (below(4, rs)) {
        /* those of the binder */
        | 0 => List.zip_exn(labels, List.map(results, ~f=fn))
        /* in another order */
        | 1 => List.rev(List.zip_exn(labels, List.map(results, ~f=fn)))
        | 2 => List.map(results, ~f=result => (label(), fn(result)))
        | _ => List.map(results, ~f=result => (Unwritten, fn(result)))
        };
      Tuple(entries);
    };
  /* A single name with a label would be a tuple of one. */
  let labels = List.length(names) == 1 ? [Unwritten] : labels;
  /* Keep positions flat for the laws that project by position. */
  let nested = !annotate && below(2, rs) == 0;
  let plain_pattern = annotate ? "v" : pick(["_", "?", "v"], rs);
  let singleton = annotate ? 0 : below(3, rs);
  let wrap = (side, name) => singleton == side ? "(a=" ++ name ++ ")" : name;
  /* With only a definition label the variable holds the tuple. */
  let use = name => singleton == 2 ? name ++ ".a" : name;
  let group = (parts, extra) =>
    nested ? tuple([tuple(parts), extra]) : tuple(parts);
  let binder =
    mixed
      ? {
        let group =
          group(
            List.map2_exn(names, labels, ~f=(name, label) =>
              labeled(
                label,
                String.equal(name, "v") ? plain_pattern : wrap(1, name),
              )
            ),
            "_",
          );
        annotate ? "(" ++ group ++ " : ?)" : group;
      }
      : typed(
          ~least=1,
          ~most=3,
          List.map3_exn(names, labels, results, ~f=(name, label, result) =>
            labeled(label, typed(~least=0, ~most=2, name, () => fn(result)))
          )
          |> tuple,
          whole,
        );
  let whole = mixed ? "?" : outermost^;
  let has_labels = below(2, rs) == 0;
  let value = Test_Statics_Let.closed_leaf(rs);
  let define = (body: (string, string) => string) =>
    List.mapi(
      List.zip_exn(names, results),
      ~f=(i, (name, result)) => {
        /* Which function is which shows in what it gives. */
        let base =
          switch (result) {
          | Bool => i == 1 ? "false" : "true"
          /* Int: `results` are drawn from these two alone. */
          | _ => Int.to_string(i + 1)
          };
        String.equal(name, "v")
          ? value : Printf.sprintf("(fun n -> %s)", body(name, base));
      },
    );

  let together = defs =>
    List.map3_exn(names, labels, defs, ~f=(name, label, def) =>
      labeled(
        has_labels ? label : Unwritten,
        String.equal(name, "v") ? def : wrap(2, def),
      )
    )
    |> (parts => group(parts, "0"));
  let calling =
    define((name, base) =>
      Printf.sprintf(
        "if n < 1 then %s else %s%s(n - 1)",
        base,
        mixed ? "1 + " : "",
        use(name),
      )
    );
  let functions =
    List.filter_map(List.zip_exn(names, calling), ~f=((name, def)) =>
      String.equal(name, "v")
        ? None : Some((name, wrap(2, def), use(name) ++ "(1)"))
    );
  {
    binder,
    plain,
    functions,
    whole,
    labels:
      List.map(
        labels,
        ~f=
          fun
          | Name(label) => label
          | Unwritten
          | Explicit_none
          | Label_hole => "",
      ),
    calling: together(calling),
    unused: together(define((_, base) => base)),
    idle:
      define((_, base) =>
        Printf.sprintf(
          "let _ = (fun () -> (%s)) in %s",
          String.concat(
            ~sep=", ",
            List.filter(names, ~f=x => !String.equal(x, "v")),
          ),
          base,
        )
      )
      |> together,
    calls: tuple(List.map(functions, ~f=((_, _, call)) => call)),
  };
};

let shown = ({ binder, calling, unused, _ }: case) =>
  Printf.sprintf(
    "binder: %s\ncalling: %s\nunused: %s",
    binder,
    calling,
    unused,
  );

let law = (~quick=10, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count=1000,
    name,
    QCheck.make(rs => case(~mixed=below(6, rs) == 0, rs), ~print=shown),
    holds,
  );

/* An annotation with one label fixes that field's position. A fully
   named pattern further in can take fields by name only after this check. */
let order_at_each_annotation = () => {
  let check = (binder, value, result) => {
    let src = let_(binder, value, "(f,g)");
    Alcotest.(check(bool))(src, true, Test_Statics_ElabTypes.holds(src));
    Alcotest.(check(string))(src, result, see(src).result);
  };
  let x_second = check("((x=f,z=g):?):(?,x=?)");
  x_second("(x=1,z=2)", "(1, 2)");
  x_second("(z=2,x=1)", "(1, 2)");
  x_second("(2,x=1)", "waits");
  let z_first = check("((x=f,z=g):(z=Int,?)):(?,?)");
  z_first("(x=1,z=2)", "waits");
  z_first("(z=2,x=1)", "(1, 2)");
  let x_first = check("(((x=f,z=g):(z=Int,x=Int)):(x=Int,?)):?");
  x_first("(x=1,z=2)", "(1, 2)");
  x_first("(z=2,x=1)", "waits");
};

/* Require a tuple of integers so two computations stuck at the same
   unresolved name cannot satisfy either law. */
let group_result = src => {
  let (m, elab) = StandaloneProgram.statics_and_elab(Programs.parse(src));
  let (result, _) = Evaluator.evaluate(~env=Builtins.env_init, elab);
  let rec integers = e =>
    switch (Exp.strip_value_wrappers(e).term) {
    | Atom(Int(_)) => true
    | Tuple([_, _] as entries) =>
      List.for_all(entries, ~f=entry => integers(TupleEntry.value(entry)))
    | _ => false
    };
  if (!integers(result) || !List.is_empty(Test_Statics_Prelude.errors(m))) {
    QCheck.Test.fail_reportf(
      "Expected unmarked integers for %s, got %s",
      src,
      Test_Statics_ElabTypes.text(result),
    );
  };
  Test_Statics_ElabTypes.text(result);
};

/* Same-typed edits of a plain entry preserve every function call and mark. */
let plain_edit = ((mixed, _, replacement)) =>
  String.equal(group_result(mixed), group_result(replacement));

/* Each side of the tuple gives what it gives in its own scope. */
let separate_groups = ((_, (group, separate), _)) =>
  String.equal(group_result(group), group_result(separate));

/* The outer f is deliberately different. Both inner functions read outer x. */
let groups = rs => {
  let outer = "let sibling = 7 in let x = 7 in let f = fun n -> 42 in ";
  let step = Int.to_string(1 + below(5, rs));
  let f = "fun n -> if n < 1 then x + sibling else " ++ step ++ " + g(n - 1)";
  let g = "fun n -> if n < 1 then x + 1 else f(n - 1)";
  let plain = pick(["x + 1", "f(0)", "x + f(1)"], rs);
  let other = Programs.gen_int(rs);
  let pair = (a, b) => "(" ++ a ++ ", " ++ b ++ ")";
  let shape = below(4, rs);
  let wrap =
    pick(
      [Fn.id, x => "(outer=" ++ x ++ ")", x => "(outer=(inner=" ++ x ++ "))"],
      rs,
    );
  /* Only an unlabeled tuple can acquire an outer label implicitly.
     The reordered literal already has labels, so write its wrapper. */
  let (pattern, rhs) =
    switch (shape) {
    | 0 => (
        "(a=f, b=x, c=g)",
        (v => wrap("(b=" ++ v ++ ", c=" ++ g ++ ", a=" ++ f ++ ")")),
      )
    | 1 => ("((x, f), g)", (v => pair(pair(v, f), g)))
    | 2 => (
        "(f,x,g)",
        (
          v =>
            wrap(
              "((b="
              ++ v
              ++ ",c="
              ++ g
              ++ ",a="
              ++ f
              ++ ") : (a=Int -> Int,b=Int,c=Int -> Int))",
            )
        ),
      )
    | _ => ("(f, x, g)", (v => "( " ++ f ++ ", " ++ v ++ ", " ++ g ++ ")"))
    };
  let pattern = wrap(pattern);
  let calls = pair("f(2)", "g(1)");
  let all = pair(calls, "x");
  let mixed = (v, body) => outer ++ let_(pattern, rhs(v), body);
  let functions = "(" ++ let_("(f, g)", pair(f, g), "(f, g)") ++ ")";
  let separate =
    outer
    ++ let_(
         "(first, second)",
         functions,
         let_("x", plain, "((first(2), second(1)), x)"),
       );
  (
    mixed(plain, calls),
    (mixed(plain, all), separate),
    mixed(other, calls),
  );
};

let group_law = (name, holds) =>
  QuickAndSlow.law(
    ~quick=1,
    ~count=100,
    name,
    QCheck.make(groups, ~print=((a, (b, c), d)) =>
      String.concat(~sep="\n", [a, b, c, d])
    ),
    holds,
  );

let tests = (
  "Statics.Binders",
  List.concat([
    [
      Alcotest.test_case(
        "An alias supplies the recursive name in a source type",
        `Quick,
        () => {
          let seen = ref([]);
          let f_typ = (ctx, ty: Typ.t) => {
            switch (ty.term) {
            | Atom(Bool) =>
              seen :=
                [
                  List.filter(["f", "x"], ~f=name =>
                    Option.is_some(Ctx.lookup_var(ctx, name))
                  ),
                  ...seen^,
                ]
            /* Only the annotation in the function is Bool. */
            | _ => ()
            };
            ty;
          };
          let f_decl = (ctx, tp, def) => {
            let (head, params) = Typ.head_and_params(tp);
            let (_, below) = Typ.bind_alias(ctx, head, ~params);
            (below, tp, def);
          };
          let check_source = source => {
            seen := [];
            let program = AtOnce.exp(source);
            ignore(
              Typ.map_types_in_exp(
                {
                  f_typ,
                  f_decl,
                  f_binder: (ctx, _) => ctx,
                },
                Ctx.empty,
                program,
              ),
            );
            Alcotest.(
              check(
                list(list(string)),
                "only the function enters scope",
                [["f"]],
                seen^,
              )
            );
          };
          let use = t =>
            " in let (f,x) : "
            ++ t
            ++ " = (b=9,a=fun n -> if (true : Bool) then 1 else f(n)) in f";
          check_source("type T = (a=Int -> Int,b=Int)" ++ use("T"));
          check_source("type T(t) = (a=t -> t,b=t)" ++ use("T(Int)"));
        },
      ),
      Alcotest.test_case(
        "WrittenNames resolves aliases for recursive tuple bindings",
        `Quick,
        () => {
          let free_ref = name =>
            Exp.map_term(~f_exp=(go, e) =>
              switch (e.term) {
              | Var(x) when String.equal(x, name) => {
                  ...e,
                  term: BuiltinFun(x),
                }
              /* Only the marked outer reference becomes a free builtin. */
              | _ => go(e)
              }
            );
          let binders_after = (free_names, source) => {
            let exp =
              List.fold(free_names, ~init=AtOnce.exp(source), ~f=(e, name) =>
                free_ref(name, e)
              );
            switch (Any.written_apart(Exp(exp))) {
            | Exp({ term: TyAlias(_, _, { term: Let(p, _, _), _ }), _ }) =>
              Pat.bound_vars(p)
            /* The test always wraps a single let inside a type alias. */
            | _ => Alcotest.fail("expected type alias around let")
            };
          };
          List.iter(
            [
              ("type T = (a=Int -> Int,b=Int)", "T"),
              ("type T(t) = (a=t -> t,b=t)", "T(Int)"),
            ],
            ~f=((decl, use)) => {
              Alcotest.(
                check(
                  list(string),
                  decl ++ ": plain and outer uses keep written names",
                  ["f", "x"],
                  binders_after(
                    ["f", "x"],
                    decl
                    ++ " in let (f,x) : "
                    ++ use
                    ++ " = (b=f(0),a=fun n -> x(0)) in 0",
                  ),
                )
              );
              Alcotest.(
                check(
                  list(string),
                  decl ++ ": outer use inside function renames recursive f",
                  ["f'", "x"],
                  binders_after(
                    ["f"],
                    decl
                    ++ " in let (f,x) : "
                    ++ use
                    ++ " = (b=9,a=fun n -> f(0)) in 0",
                  ),
                )
              );
            },
          );
        },
      ),
    ],
    [
      Alcotest.test_case(
        "Definition annotations order recursive names",
        `Quick,
        () => {
          let check = (~expected="7", src) =>
            Alcotest.(check(string))(src, expected, group_result(src));
          check(
            "let x = 7 in let (f,x) = ((b=9,a=fun n -> x) : (a=Int -> Int,b=Int)) in f(0)",
          );
          check(
            "type T = (a=Int -> Int,b=Int) in let x = 7 in let ((f,x),z) = (((b=9,a=fun n -> x),0) : (T,Int)) in f(0)",
          );
          check(
            "let x = 7 in let (f,x) = (((b=9,a=fun n -> x) : (a=Int -> Int,b=Int)) : ?) in f(0)",
          );
          check(
            "let x = 7 in let (f,x) = (((b=9,a=fun n -> x) : (a=Int -> Int,b=Int)) : (?,?)) in f(0)",
          );
          check(
            "let x = 7 in let ((f,x),z) = ((((b=9,a=fun n -> x),0) : ((a=Int -> Int,b=Int),Int)) : (?,Int)) in f(0)",
          );
          check(
            "let x = 7 in let ((f,x) : ?) : (a=Int -> Int,b=Int) = (b=9,a=fun n -> x) in f(0)",
          );
          check(
            "let x = 7 in let ((f,x) : (?,?)) : (a=Int -> Int,b=Int) = (b=9,a=fun n -> x) in f(0)",
          );
          check(
            "let x = 7 in let (((f,x) : ?),z) : ((a=Int -> Int,b=Int),Int) = ((b=9,a=fun n -> x),0) in f(0)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let (f,x) = (((b=9,a=fun n -> if n < 1 then 1 else f(n - 1)) : (a=Int -> Int,b=Int)) : ?) in f(1)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let ((f,x) : ?) : (a=Int -> Int,b=Int) = (b=9,a=fun n -> if n < 1 then 1 else f(n - 1)) in f(1)",
          );
        },
      ),
      Alcotest.test_case(
        "Projecting from an annotated tuple preserves labels and recursion",
        `Quick,
        () => {
          let check = (~expected="7", src) =>
            Alcotest.(check(string))(src, expected, group_result(src));
          check(
            "let x = 7 in let (f,x) = ((m=(b=9,a=fun n -> x)) : (m=(a=Int -> Int,b=Int))).m in f(0)",
          );
          check(
            "type T = (m=(a=Int -> Int,b=Int)) in let x = 7 in let (f,x) = ((m=(b=9,a=fun n -> x)) : T).m in f(0)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let (f,x) = ((m=(b=9,a=fun n -> if n < 1 then 1 else f(n - 1))) : (m=(a=Int -> Int,b=Int))).m in f(1)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let f = ((fun n -> if n < 1 then 1 else f(n - 1),9) : (a=Int -> Int,b=Int)).a in f(1)",
          );
          check(
            ~expected="1",
            "type T = (a=Int -> Int,b=Int) in let f = fun _ -> 8 in let f = ((fun n -> if n < 1 then 1 else f(n - 1),9) : T).a in f(1)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let f = ((fun n -> if n < 1 then 1 else f(n - 1)) : (a=Int -> Int)).a in f(1)",
          );
          check(
            ~expected="1",
            "let f = fun _ -> 8 in let (f,x) = ((fun n -> if n < 1 then 1 else f(n - 1),9) : (m=(Int -> Int,Int))).m in f(1)",
          );
        },
      ),
      Alcotest.test_case(
        "Source grouping follows nested type labels", `Quick, () =>
        switch (
          AtOnce.exp(
            "let ((f,x),y) : ((a=Int -> Int,b=Int),Int) = ((b=9,a=fun n -> f(n)),0) in f",
          ).
            term
        ) {
        | Let(p, d, _) =>
          Alcotest.(
            check(
              list(string),
              "recursive names",
              ["f"],
              List.map(RecursiveBinding.group(p, d).functions, ~f=fst),
            )
          )
        /* Only the source let exposes both inputs to grouping. */
        | _ => Alcotest.fail("expected let")
        }
      ),
    ],
    group_law(
      "A plain edit preserves the functions and their marks",
      plain_edit,
    ),
    group_law(
      "Function and plain groups agree with separate scopes",
      separate_groups,
    ),
    law(
      ~quick=3,
      "a binder's types: the elaboration has the program's type",
      elaboration_keeps_types,
    ),
    law(
      "a binder's types: a fix that does not use its names is its body",
      unused_fix_is_its_body(see),
    ),
    law(
      "a binder's types: a fix is of the outermost",
      whole_is_of_the_outer_type(see),
    ),
    law(
      "a binder's types: a let whose recursion is idle is one without",
      idle_recursion_is_a_let(see),
    ),
    law(~quick=4, "a binder's types: a recursive let unrolls", unrolls(see)),
    [
      Alcotest.test_case(
        "each annotation reads labels in its own order",
        `Quick,
        order_at_each_annotation,
      ),
    ],
    QuickAndSlow.law(
      ~quick=2,
      ~count=200,
      "each recursive function beside a value gives what it gives alone",
      QCheck.make(case(~mixed=true, ~annotate=false), ~print=shown),
      same_as_alone(see),
    ),
  ]),
);
