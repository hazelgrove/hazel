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
    Or_error.try_with(() =>
      In_channel.read_lines(Golden.path("builtins.tsv"))
      |> List.tl_exn
      |> List.map(~f=line =>
           switch (String.split(line, ~on='\t')) {
           | [name, _, signature, src, ty, value] => (
               name,
               (signature, src, ty, value),
             )
           | _ => fail(line)
           }
         )
    )
  );

/* Report a missing or unreadable table once, and skip its dependent cases. */
let check_rows = () =>
  check(
    list(string),
    "examples in builtins.tsv",
    List.sort(examples, ~compare=String.compare),
    Lazy.force(rows)
    |> Or_error.ok_exn
    |> List.map(~f=fst)
    |> List.sort(~compare=String.compare),
  );

let row = name =>
  List.Assoc.find_exn(
    Lazy.force(rows) |> Or_error.ok_exn,
    name,
    ~equal=String.equal,
  );

/* Skip before entering QCheck. A skip inside a generator is a failure. */
let needs_table = ((name, speed, run)) => (
  name,
  speed,
  () =>
    switch (Lazy.force(rows)) {
    | Error(_) => skip()
    | Ok(_) => run()
    },
);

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

let tests = (
  "BuiltinInference",
  [
    test_case("function in option", `Quick, comparison),
    test_case("builtin table", `Quick, check_rows),
  ]
  @ List.map(examples, ~f=name =>
      needs_table(test_case(name, `Quick, () => example(name)))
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
  @ List.map(laws, ~f=needs_table),
);
