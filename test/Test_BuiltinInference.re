open Alcotest;
open Language;
open Test_Statics_Prelude;
module I = Test_Inference;
module W = Test_ImplicitQuantificationLaws;
module E = Test_Evaluator_Prelude;

/* Register short cases without opening the golden. The runner also starts
   outside the repository to run unrelated suites. */
let builtins =
  List.map(Builtins.hazel_fns, ~f=(f: BuiltinsUtil.hazel_fn) => f.name)
  @ List.map(
      BuiltinsBase.pair_fns @ BuiltinsTupleOperations.builtins,
      ~f=(f: BuiltinsUtil.fn) =>
      f.name
    );
let examples =
  builtins @ List.init(25, ~f=i => "mix" ++ Int.to_string(i + 1));

let rows =
  lazy(
    In_channel.read_lines(Golden.path("builtins.tsv"))
    |> List.tl_exn
    |> List.map(~f=line =>
         switch (String.split(line, ~on='\t')) {
         | [name, signature, src, ty, value] => (
             name,
             (signature, src, ty, value),
           )
         | _ => fail(line)
         }
       )
  );

let check_rows = () =>
  check(
    list(string),
    "examples in builtins.tsv",
    List.sort(examples, ~compare=String.compare),
    Lazy.force(rows)
    |> List.map(~f=fst)
    |> List.sort(~compare=String.compare),
  );

let row = name =>
  List.Assoc.find_exn(Lazy.force(rows), name, ~equal=String.equal);

/* Remove applications even on functions passed as arguments and under
   partial application. Leave constructor arguments written. */
let program = src => {
  let written = AtOnce.exp(src);
  let instances = ref(Id.Map.empty);
  let left_out =
    Exp.map_term(written, ~f_exp=(continue, e) =>
      switch (e.term) {
      | TypAp({ term: Var(_), _ } as f, _) =>
        instances :=
          Id.Map.set(instances^, ~key=Exp.rep_id(f), ~data=Exp.rep_id(e));
        f;
      | _ => continue(e)
      }
    );
  I.{
    written,
    left_out,
    instances: instances^,
  };
};

let expect_type = (src, ty, actual) => {
  /* In the table ?= stands for the implicit, open label slot of a
     positional projection. The syntax in source would be a written hole. */
  let expected =
    Typ.resolve_vars(W.ctx, parse_typ(ty))
    |> Typ.map_term(~f_label=(continue, l) =>
         switch (l.term) {
         | EmptyHole => Label.positional()
         | _ => continue(l)
         }
       );
  if (!Typ.equal_up_to_aliases(W.ctx, expected, actual)) {
    fail(src ++ " expected " ++ ty ++ ", got " ++ Typ.pretty_print(actual));
  };
};

let example = name => {
  let (signature, src, ty, value) = row(name);
  let p = program(src);
  check(bool, src, true, I.agrees_as_written(p));
  let (m, el) = I.checked(p.left_out);
  check(list(string), src, [], messages(m));
  expect_type(src, ty, E.elaborated_type(m, p.left_out));
  check(
    E.testable_exp(~ignore_constructor_types=true, ()),
    src,
    W.result(snd(I.checked(AtOnce.exp(value)))),
    W.result(el),
  );
  if (!String.is_empty(signature)) {
    let e = AtOnce.exp(name);
    expect_type(name, signature, E.elaborated_type(fst(I.checked(e)), e));
  };
};

let comparison = () => {
  let p = program("hd_opt@<? -> ?>([fun x -> x]) == None");
  check(bool, "same comparison error", true, I.agrees_as_written(p));
  let (map, el) = I.checked(p.left_out);
  check(
    bool,
    "cannot compare functions",
    true,
    List.exists(
      I.marks_by_id(map),
      ~f=
        fun
        | (_, CompareFun(_)) => true
        | _ => false,
    ),
  );
  check(
    bool,
    "equality stays indeterminate",
    false,
    ValueChecker.is_value(W.result(el)),
  );
};

/* Generate from the independent signatures in the table. Make at least
   one element so the type argument is determined, and choose witnesses
   for the partial operations. Test empty lists separately above. */
module G = QCheck.Gen;
let generate_poly = ((name, signature), rs) => {
  let comma = String.concat(~sep=", ");
  let choose = () =>
    G.oneof_list(["Int", "Bool", "[Int]", "(Int, Bool)", "Option(Int)"], rs);
  let (ts, args) =
    switch (parse_typ(signature).term) {
    | Poly(tp, body) =>
      let vars = TPat.binders_of(tp);
      let ts = List.map(vars, ~f=_ => choose());
      (ts, Typ.subst_many(List.map(ts, ~f=parse_typ), vars, body));
    | _ => fail(signature)
    };
  let rec value = (ty: Typ.t) =>
    switch (Typ.strip_wrappers(ty).term) {
    | Atom(Int) => Int.to_string(G.int_bound(4, rs))
    | Atom(Bool) => Bool.to_string(G.bool(rs))
    | List(t) =>
      "["
      ++ comma(List.init(1 + G.int_bound(2, rs), ~f=_ => value(t)))
      ++ "]"
    | Prod(es) =>
      "(" ++ comma(List.map(es, ~f=e => value(TupleEntry.value(e)))) ++ ")"
    | Arrow(_, t) => "(fun _ -> " ++ value(t) ++ ")"
    | Var(_) => G.oneof_list(["Lt", "Gt", "Eq"], rs)
    | TypParamAp(_, { term: TypTuple([l, r]), _ }) =>
      let (ctr, t) = G.bool(rs) ? ("L", l) : ("R", r);
      ctr
      ++ "@<"
      ++ Typ.pretty_print(l)
      ++ ", "
      ++ Typ.pretty_print(r)
      ++ ">("
      ++ value(t)
      ++ ")";
    | TypParamAp(_, t) =>
      let at = "@<" ++ Typ.pretty_print(t) ++ ">";
      G.bool(rs) ? "None" ++ at : "Some" ++ at ++ "(" ++ value(t) ++ ")";
    | _ => fail(Typ.pretty_print(ty))
    };
  let arg =
    switch (args.term) {
    | Arrow(param, _) =>
      switch (name, Typ.strip_wrappers(param).term) {
      | ("assoc", Prod([_, key])) =>
        let key = value(TupleEntry.value(key));
        "([("
        ++ key
        ++ ","
        ++ value(parse_typ(List.last_exn(ts)))
        ++ ")],"
        ++ key
        ++ ")";
      | ("find", Prod([xs, _])) =>
        "(" ++ value(TupleEntry.value(xs)) ++ ", fun _ -> true)"
      | ("nth", Prod([xs, _])) =>
        "(" ++ value(TupleEntry.value(xs)) ++ ",0)"
      | _ => value(param)
      }
    | _ => fail(signature)
    };
  name ++ "@<" ++ comma(ts) ++ ">(" ++ arg ++ ")";
};

/* The primitive range and the gradual table operations have no
   type arguments to vary. Exercise their results on small rows. */
let generate = ((name, signature), rs) =>
  if (String.is_prefix(signature, ~prefix="poly ")) {
    generate_poly((name, signature), rs);
  } else {
    let n = Int.to_string(G.int_bound(8, rs));
    let b = Bool.to_string(G.bool(rs));
    let row = "(a=" ++ n ++ ", b=" ++ b ++ ")";
    name
    ++ (
      switch (name) {
      | "range" => "(0," ++ n ++ ")"
      | "pivot_table" =>
        "([" ++ n ++ "], fun _ -> \"k\", fun x -> x, fun xs -> xs)"
      | "group_by_label" =>
        "([(key=\"k\",a=" ++ n ++ ",b=" ++ b ++ ")], `key`)"
      | "to_lvs" => "(a=" ++ n ++ ")"
      | "from_lvs" => "([(label=\"a\",value=" ++ n ++ ")])"
      | "omit_all_labels" => "(" ++ row ++ ")"
      | "project_labels"
      | "select_labels"
      | "omit_labels" =>
        "(" ++ row ++ ", " ++ (G.bool(rs) ? "`a`" : "`b`") ++ ")"
      | _ => fail(name)
      }
    );
  };

let preserves = src => {
  let p = program(src);
  let (map, el) = I.checked(p.left_out);
  let ty = E.elaborated_type(map, p.left_out);
  let v = W.result(el);
  let (checked, _) = I.checked(v);
  let actual = E.elaborated_type(checked, v);
  I.agrees_as_written(p)
  && I.none("errors", messages(map) @ messages(checked))
  && (
    ValueChecker.is_value(v)
    || QCheck.Test.fail_reportf("stuck at %s", E.printed_with_ascriptions(v))
  )
  && (
    Typ.is_more_precise(W.ctx, actual, ty)
    || QCheck.Test.fail_reportf(
         "%s has type %s, expected %s",
         E.printed_with_ascriptions(v),
         Typ.pretty_print(actual),
         Typ.pretty_print(ty),
       )
  );
};

let laws =
  List.concat_map(builtins, ~f=name =>
    QuickAndSlow.law(
      ~quick=1,
      ~count=20,
      name ++ " agrees with the written call and preserves its type",
      QCheck.make(
        ~print=Fn.id,
        rs => {
          let (signature, _, _, _) = row(name);
          generate((name, signature), rs);
        },
      ),
      preserves,
    )
  );

/* A list literal supplies the labels and the arguments of a polymorphic
   callback. Sometimes the callback reads a field instead. */
let mapped_pair = rs => {
  let x = Int.to_string(G.int_bound(99, rs));
  let y = Bool.to_string(G.bool(rs));
  let first = G.bool(rs);
  let result = first ? "Int" : "Bool";
  let read =
    switch (G.int_bound(2, rs)) {
    | 0 => (first ? "fst" : "snd") ++ "@<Int,Bool>"
    | 1 => "fun p -> p." ++ (first ? "x" : "y")
    | _ => "fun (x=a,y=b) -> " ++ (first ? "a" : "b")
    };
  let map = "map@<(x=Int,y=Bool)," ++ result ++ ">";
  let xs = "[(x=" ++ x ++ ",y=" ++ y ++ ")]";
  G.bool(rs)
    ? xs ++ " |> " ++ map ++ "(_, " ++ read ++ ")"
    : map ++ "(" ++ xs ++ ", " ++ read ++ ")";
};
let mapped =
  QuickAndSlow.law(
    ~quick=4,
    ~count=80,
    "map a projection over labeled pairs",
    QCheck.make(~print=Fn.id, mapped_pair),
    preserves,
  );

/* When the first callback supplies labels and the data leave the
   projected field gradual, the result is a known ?. */
let lookup = rs => {
  let n = Int.to_string(G.int_bound(99, rs));
  let field = G.oneof_list(["a", "b"], rs);
  let row = "(label=String,value=?)";
  "let r : ? = (a="
  ++ n
  ++ ",b=true) in to_lvs(r) |> find_opt@<"
  ++ row
  ++ ">(_,fun (label=l,value=v) -> l == \""
  ++ field
  ++ "\") |> option_map@<"
  ++ row
  ++ ",?>(_, fun e -> e.value)";
};

/* A cast from ? checks both payloads but does not demand labels for
   positional projections. */
let hidden_pair = rs => {
  let x = Int.to_string(G.int_bound(99, rs));
  let y = Bool.to_string(G.bool(rs));
  let pick = G.bool(rs) ? "fst" : "snd";
  let pair =
    G.bool(rs)
      ? "(a=" ++ x ++ ",b=" ++ y ++ ")" : "(" ++ x ++ "," ++ y ++ ")";
  "let p : ? = " ++ pair ++ " in " ++ pick ++ "@<?,?>(p)";
};

/* The source of the callback can be a gradual parameter, a partial
   application, or a pair whose fields are read by position. */
let calls = [
  ("let apply = fun f -> f([1,2]) in apply(length)", "2"),
  ("let apply = fun (f,xs) -> f(xs) in apply(head,[1,2])", "1"),
  ("let apply = fun f -> f([1,2]) in length |> apply", "2"),
  (
    "let compose = fun (f,g) -> fun x -> f(g(x)) in compose(length,reverse)([1,2])",
    "2",
  ),
  ("let twice = fun f -> fun x -> f(f(x)) in twice(tail)([1,2,3])", "[3]"),
  (
    "let flip = fun f -> fun (x,y) -> f(y,x) in flip(append)([1],[2])",
    "[2,1]",
  ),
  (
    "let mymap = fun (f,xs) -> case xs | [] => [] | x :: ys => f(x) :: mymap(f,ys) end in mymap(length,[[1],[]])",
    "[1,0]",
  ),
  (
    "let myfold = fun (f,z,xs) -> case xs | [] => z | x :: ys => myfold(f,f(z,x),ys) end in myfold(append,[],[[1],[2]])",
    "[1,2]",
  ),
  (
    "let count = fun (xs,p) -> length(filter(xs,p)) in count([[],[1],[]],is_empty)",
    "2",
  ),
  ("let f : ? = reverse in f([1,2])", "[2,1]"),
  ("type T = + H(?) in case H(length) | H(f) => f([1]) end", "1"),
  ("case Some(length) | Some(f) => f([1]) | None => 0 end", "1"),
  (
    "let fs : [?] = [length] in case fs | f :: _ => f([1]) | [] => 0 end",
    "1",
  ),
  ("let (f,xs) : (?,?) = (length,[1]) in f(xs)", "1"),
  ("module M = { let run = fun f -> f([1]) } in M.run(length)", "1"),
  ("let first3 = take(_,3) in first3([1,2,3,4])", "[1,2,3]"),
  ("let first3 : [a] -> [a] = take(_,3) in first3([1,2,3,4])", "[1,2,3]"),
  ("let first3 = take(_,3) in 1", "1"),
  ("let f = drop(_,1) in f([1,2])", "[2]"),
  ("let f = nth(_,1) in f([1,2])", "2"),
  ("let f = zip(_,[1,2]) in f([true,false])", "[(true,1),(false,2)]"),
  ("let f = map(_,fun xs -> length(xs)) in f([[1],[]])", "[1,0]"),
  ("let f = fun n -> take(_,n) in f(1)([2,3])", "[2]"),
  ("let f = map(_,length) in f([[1],[]])", "[1,0]"),
  ("let f = map(_,fst) in f([(1,true)])", "[1]"),
  ("let on12 = map([1,2],_) in on12(fun x -> x + 1)", "[2,3]"),
  ("let f = map(_,_) in f([1],fun x -> x + 1)", "[2]"),
  ("let sizes = fun xss -> map(xss,length) in sizes([[1],[]])", "[1,0]"),
  ("let f = fun ps -> map(ps,fst) in f([(1,true)])", "[1]"),
  ("let f = fun xss -> filter(xss,is_empty) in f([[1],[]])", "[[]]"),
  ("let f = fun xss -> flat_map(xss,reverse) in f([[1,2],[]])", "[2,1]"),
  ("let xs : ? = [[1]] in map(xs,length)", "[1]"),
  ("map([],length)", "[]"),
  ("map([],fst)", "[]"),
  ("let apply = fun (f : ? -> ?) -> f([1,2]) in apply(length)", "2"),
  ("let f : ? -> ? = reverse in f([1,2])", "[2,1]"),
  ("let table = [(key=\"a\",value=1)] in assoc(table,\"a\")", "1"),
  ("assoc_opt(to_lvs(a=1,b=2),\"a\")", "Some@<Int>(1)"),
  ("mem_assoc([(key=\"a\",value=1)],\"a\")", "true"),
  ("let rows = [(x=1,y=true)] in unzip(rows)", "([1],[true])"),
  (
    "type Row = (name=String,age=Int) in let rows : [Row] = [(\"A\",3)] in split(rows)",
    "([\"A\"],[3])",
  ),
];

let call = ((src, expected)) =>
  test_case(
    src,
    `Quick,
    () => {
      let (m, el) = I.checked(AtOnce.exp(src));
      check(list(string), src, [], messages(m));
      check(
        E.testable_exp(~ignore_constructor_types=true, ()),
        src,
        W.result(snd(I.checked(AtOnce.exp(expected)))),
        W.result(el),
      );
    },
  );

let bad_calls = [
  "map@<?,?>(fun x -> x + 1,[1,2])",
  "fold_left@<?,?>([1,2],fun (a,b) -> a + b)",
  "map@<?,?>([1],fun x -> x,3)",
  "length@<?>(3)",
  "head@<?>((1,2))",
  "fst@<?,?>(1,2,3)",
];

let nested =
  Test_TypWalk.at_once(
    ~count=IdTagged.built,
    ~n=5,
    ~growth=6,
    "let in each map callback",
    depth => {
      let src =
        List.fold_right(List.init(depth, ~f=Fn.id), ~init="x", ~f=(i, body) =>
          "map(["
          ++ (i == 0 ? "(a=1)" : "x")
          ++ "], fun x -> let y = "
          ++ body
          ++ " in y)"
        );
      check(
        list(string),
        src,
        [],
        messages(fst(I.checked(AtOnce.exp(src)))),
      );
    },
  );

/* Generate two closed programs. The reference functions have no type
   annotations. The other program passes the corresponding library value
   through the same context, with no type applications to erase. */
let gradual = rs => {
  let n = Int.to_string(G.int_bound(99, rs));
  let xs = "[" ++ n ++ ",1]";
  let pair = "(x=" ++ n ++ ",y=true)";
  let (name, fn, arg) =
    G.oneof_list(
      [
        (
          "length",
          "fun xs -> case xs | [] => 0 | _ :: ys => 1 + local(ys) end",
          xs,
        ),
        ("is_empty", "fun xs -> case xs | [] => true | _ => false end", xs),
        ("fst", "fun (x,_) -> x", pair),
        ("snd", "fun (_,y) -> y", pair),
        ("take(_,1)", "fun xs -> case xs | x :: _ => [x] | [] => [] end", xs),
        (
          "unzip",
          "fun ps -> case ps | (x,y) :: _ => ([x],[y]) end",
          "[" ++ pair ++ "]",
        ),
      ],
      rs,
    );
  let context =
    G.oneof_list(
      [
        "let apply = fun f -> f(" ++ arg ++ ") in apply",
        "let apply = fun (f : ?) -> f(" ++ arg ++ ") in apply",
        "let apply = fun f -> case [f] | g :: _ => "
        ++ arg
        ++ " |> g | [] => ? end in apply",
        "let apply = fun f -> map([" ++ arg ++ "],f) in apply",
      ],
      rs,
    );
  let use =
    G.oneof_list(
      [
        f => context ++ "(" ++ f ++ ")",
        f => "let run = fun xs -> map(xs," ++ f ++ ") in run([" ++ arg ++ "])",
        f => "let run = map(_," ++ f ++ ") in run([" ++ arg ++ "])",
        f => "map([" ++ arg ++ "]," ++ f ++ ")",
      ],
      rs,
    );
  ("let local = " ++ fn ++ " in " ++ use("local"), use(name));
};

let same_value = ((own, builtin)) => {
  let run = src => {
    let (m, e) = I.checked(AtOnce.exp(src));
    let v = W.result(e);
    if (!I.none("errors", messages(m)) || !ValueChecker.is_value(v)) {
      QCheck.Test.fail_reportf(
        "%s stopped at %s",
        src,
        E.printed_with_ascriptions(v),
      );
    };
    v;
  };
  I.same_result(run(own), run(builtin));
};

/* Before and after specialization the value itself can be inspected
   and checked again, even if it is never applied. */
let primitive = rs => {
  let pick = G.oneof_list(["fst", "snd"], rs);
  let arg = () =>
    G.oneof_list(["Int", "Bool", "[Int]", "(x=Int,y=Bool)"], rs);
  G.bool(rs) ? pick : pick ++ "@<" ++ arg() ++ "," ++ arg() ++ ">";
};

let stays_typed = src => {
  let exp = AtOnce.exp(src);
  let (m, e) = I.checked(exp);
  let v = W.result(e);
  let (m', _) = I.checked(v);
  let expected = E.elaborated_type(m, exp);
  let actual = E.elaborated_type(m', v);
  I.none("errors", messages(m) @ messages(m'))
  && (
    switch (v.term) {
    | TypFun(_)
    | BuiltinFun(_) => true
    | _ =>
      QCheck.Test.fail_reportf("stuck at %s", E.printed_with_ascriptions(v))
    }
  )
  && (
    Typ.equal_up_to_aliases(W.ctx, expected, actual)
    || QCheck.Test.fail_reportf(
         "expected %s, got %s",
         Typ.pretty_print(expected),
         Typ.pretty_print(actual),
       )
  );
};

let inspector = ((src, shown)) =>
  test_case(
    src ++ " in the inspector",
    `Quick,
    () => {
      let exp = AtOnce.exp(src);
      let (m, _) = I.checked(exp);
      check(list(string), src, [], messages(m));
      let head =
        switch (exp.term) {
        | Ap(_, fn, _)
        | DeferredAp(fn, _) => fn
        | _ => fail(src)
        };
      let info =
        Option.value_exn(Statics.Map.lookup_exp(Exp.rep_id(head), m));
      let syn =
        switch (info.message) {
        | Exp(Common(Ana(Consistent({ syn, _ }))))
        | Exp(Common(Syn(syn))) => syn
        | Exp(Default) => info.syn_ty
        | _ => fail(src)
        };
      check(
        testable_typ,
        src ++ " gives " ++ Typ.pretty_print(syn),
        parse_typ(shown),
        syn,
      );
    },
  );
let tests = (
  "BuiltinInference",
  [
    test_case("function in option", `Quick, comparison),
    test_case("builtin table", `Quick, check_rows),
  ]
  @ List.map(examples, ~f=name =>
      test_case(name, `Quick, () => example(name))
    )
  @ mapped
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=40,
      "project a gradual field after a labeled predicate",
      QCheck.make(~print=Fn.id, lookup),
      preserves,
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=40,
      "positional projections through ?",
      QCheck.make(~print=Fn.id, hidden_pair),
      preserves,
    )
  @ laws
  @ List.map(calls, ~f=call)
  @ [nested]
  @ List.map(
      [
        ("take(_,3)", "([a],Int) -> [a]"),
        ("take(?,3)", "([?],Int) -> [?]"),
        ("map([1],_)", "([Int],Int -> b) -> [b]"),
      ],
      ~f=inspector,
    )
  @ List.map(
      ["to_lvs(row)", "select_labels(row, `a`)", "omit_all_labels(row)"],
      ~f=op =>
      test_case(
        op ++ " at a type parameter",
        `Quick,
        () => {
          let src =
            "let f : [r] -> [r] = fun t -> filter(t, fun row -> let fields = "
            ++ op
            ++ " in true) in f([(a=1,b=2)])";
          check(
            list(string),
            src,
            ["No labels are known for type r"],
            messages(fst(I.checked(AtOnce.exp(src)))),
          );
        },
      )
    )
  @ List.map(bad_calls, ~f=src =>
      test_case(src, `Quick, () =>
        check(bool, src, true, I.bad_argument(src))
      )
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=160,
      "unannotated functions agree with builtin values",
      QCheck.make(~print=((a, b)) => a ++ "\n" ++ b, gradual),
      same_value,
    )
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=40,
      "pair primitives keep their type as values",
      QCheck.make(~print=Fn.id, primitive),
      stays_typed,
    )
  @ List.map(["map", "mem"], ~f=name =>
      test_case(
        name ++ " hides implicit type arguments",
        `Quick,
        () => {
          let v = W.result(snd(I.checked(AtOnce.exp(name))));
          let shown = ImplicitQuantification.strip_exp(v);
          ignore(
            Exp.map_term(shown, ~f_exp=(continue, e) =>
              switch (e.term) {
              | TypFun(_)
              | TypAp(_) => fail(E.printed_with_ascriptions(shown))
              | _ => continue(e)
              }
            ),
          );
        },
      )
    )
  @ [
    test_case(
      "positional slots do not print as holes",
      `Quick,
      () => {
        let e = AtOnce.exp("map(_,fst@<Int,Bool>)");
        let (m, _) = I.checked(e);
        check(list(string), "map", [], messages(m));
        let shown = Typ.as_displayed(E.elaborated_type(m, e));
        expect_type("map", "[(Int,Bool)] -> [Int]", shown);
      },
    ),
    test_case(
      "remove_assoc returns unlabeled pairs",
      `Quick,
      () => {
        let e = AtOnce.exp("remove_assoc([(x=1,y=true)],2)");
        check(
          bool,
          "requires unlabeled pairs",
          false,
          List.is_empty(messages(fst(I.checked(e)))),
        );
      },
    ),
    test_case(
      "a list with incompatible pairs has one error",
      `Quick,
      () => {
        let e = AtOnce.exp("map([(x=1,y=true),(y=false,x=2)],fst)");
        check(
          int,
          "one list error",
          1,
          List.length(messages(fst(I.checked(e)))),
        );
      },
    ),
    test_case(
      "a label slot does not give different rows a common type",
      `Quick,
      () => {
        let e =
          AtOnce.exp(
            "let rows : [(?=Int,?=Bool)] = [(x=1,y=true),(u=1,v=true)] in rows",
          );
        check(
          int,
          "one list error",
          1,
          List.length(messages(fst(I.checked(e)))),
        );
      },
    ),
    test_case(
      "filter_map requires Option",
      `Quick,
      () => {
        let e =
          AtOnce.exp(
            "type Maybe = + Just(Int) + Nothing in filter_map([1],fun x -> Just(x))",
          );
        let errors = messages(fst(I.checked(e)));
        check(
          bool,
          String.concat(errors),
          true,
          List.exists(
            errors,
            ~f=String.is_substring(_, ~substring="Option"),
          ),
        );
      },
    ),
  ],
);
