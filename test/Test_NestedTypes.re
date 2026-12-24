open Alcotest;
open Haz3lcore;
open Language;

/* Non-regular / nested parameterized types (Nest, Stuff, and mutual A/B):
   correctness and work-count scaling tests across statics, evaluation, and
   editor operations (printing, cursor inspector, error formatting, completion,
   coverage, and dynamic probe type inference/comparison). */

let nest_def = "type Nest(T) = + End(T) + More(Nest((T, T))) in ";
let stuff_def = "type Stuff(T) = + Value(T) + Nested(Stuff(Stuff(T))) in ";
let mutual_def =
  "type A(T) = + A1((rec B -> abs U -> + B1(U) + B2(A(B(U))))(T)) "
  ++ "+ A2((rec B -> abs U -> + B1(U) + B2(A(B(U))))(Option(T))) in "
  ++ "type B(T) = + B1(T) + B2(A(B(T))) in ";

let repeat = (n, s) => String.concat(List.init(n, ~f=_ => s));

let nest_hole = d => repeat(d, "More(") ++ "?" ++ repeat(d, ")");
let nest_wrong = d =>
  repeat(d - 1, "More(") ++ "End(true)" ++ repeat(d - 1, ")");
let rec nest_leaf = k =>
  if (k <= 0) {
    "1";
  } else {
    let sub = nest_leaf(k - 1);
    "(" ++ sub ++ ", " ++ sub ++ ")";
  };
let nest_val = d =>
  repeat(d - 1, "More(")
  ++ "End("
  ++ nest_leaf(d - 1)
  ++ ")"
  ++ repeat(d - 1, ")");

let stuff_hole = d => repeat(d, "Nested(") ++ "?" ++ repeat(d, ")");
let stuff_wrong = d =>
  repeat(d - 1, "Nested(") ++ "Value(true)" ++ repeat(d - 1, ")");
let stuff_val = d =>
  repeat(d - 1, "Nested(")
  ++ repeat(d, "Value(")
  ++ "1"
  ++ repeat(d, ")")
  ++ repeat(d - 1, ")");

let mutual_hole = d => repeat(d, "A1(B2(") ++ "?" ++ repeat(d, "))");
let mutual_wrong = d =>
  repeat(d - 1, "A1(B2(") ++ "A1(B1(true))" ++ repeat(d - 1, "))");

let parse_exp = Test_Statics_ParameterizedTypes.parse_menhir_exp;

let run_statics_and_eval = (code: string) => {
  let exp = parse_exp(code);
  let w0 = TypWalk.work^;
  let b0 = IdTagged.built^;
  let (info_map, elab) = StandaloneProgram.statics_and_elab(exp);
  let st_work = TypWalk.work^ - w0;
  let st_built = IdTagged.built^ - b0;
  let n_err = List.length(Test_Statics_Prelude.errors(info_map));
  let (evaluated, steps) =
    switch (
      Evaluator.evaluate_counting_work_limited(
        ~step_limit=200_000,
        ~env=Builtins.env_init,
        elab,
      )
    ) {
    | Some(((v, _st), steps)) => (v, steps)
    | None => fail("evaluator exceeded 200,000 steps on: " ++ code)
    };
  (info_map, evaluated, n_err, st_work, st_built, steps);
};

let find_hole_info = (info_map: Statics.Map.t): Info.exp =>
  Id.Map.data(info_map)
  |> List.find_map(
       ~f=
         fun
         | Info.InfoExp({ user_term: { term: EmptyHole, _ }, _ } as info) =>
           Some(info)
         | _ => None,
     )
  |> Option.value_exn;

/* Assert work does not double with depth: going from [n] to [2 * n] grows by
   at most [factor]x (exponential 2^n would grow by 2^n, e.g. 256x for n=8). */
let check_scaling = (~factor=6, ~n=8, name, measure: int => int) =>
  test_case(
    name,
    `Quick,
    () => {
      let once = measure(n);
      let twice = measure(2 * n);
      check(
        bool,
        Printf.sprintf(
          "%s: work %d at n=%d, %d at n=%d (limit %dx)",
          name,
          once,
          n,
          twice,
          2 * n,
          factor,
        ),
        true,
        twice <= factor * max(once, 1),
      );
    },
  );

let check_program = (~errors=0, ~max_work=60_000, name, code) =>
  test_case(
    name,
    `Quick,
    () => {
      let (_, _, n_err, st_work, _, _) = run_statics_and_eval(code);
      check(int, name ++ " static errors", errors, n_err);
      check(
        bool,
        Printf.sprintf("%s statics work %d <= %d", name, st_work, max_work),
        true,
        st_work <= max_work,
      );
    },
  );

let seg_settings = ProjectorInfo.seg_settings(~inline=true);

let exp_print_settings: ExpToSegment.Settings.t = {
  secondary: AutoFormat,
  parenthesization: Defensive,
  label_format: QuoteWhenNecessary,
  inline: false,
  fold_case_clauses: false,
  fold_fn_bodies: `NoFold,
  hide_fixpoints: false,
  show_ascriptions: true,
  show_filters: true,
  show_unknown_as_hole: true,
  use_literal_lexemes: false,
  hole_tiles: false,
  project_tables: false,
};

let nest_case = (~exhaustive, d) => {
  let arms =
    List.init(d, ~f=k =>
      Printf.sprintf(
        "| %sEnd(_)%s => %d ",
        repeat(k, "More("),
        repeat(k, ")"),
        k,
      )
    )
    |> String.concat;
  let tail =
    exhaustive
      ? Printf.sprintf(
          "| %s_%s => %d ",
          repeat(d, "More("),
          repeat(d, ")"),
          d,
        )
      : "";
  nest_def
  ++ "let f : Nest(Int) -> Int = fun x -> case x "
  ++ arms
  ++ tail
  ++ "end in f(End(1))";
};

let category_1_and_2 = [
  /* 1. Declarations, values of depth 1..3, wrong shape at depth 2 */
  check_program("1.Nest decl alone", nest_def ++ "0"),
  check_program(
    "1.Nest val d=1",
    nest_def ++ "let x : Nest(Int) = " ++ nest_val(1) ++ " in x",
  ),
  check_program(
    "1.Nest val d=2",
    nest_def ++ "let x : Nest(Int) = " ++ nest_val(2) ++ " in x",
  ),
  check_program(
    "1.Nest val d=3",
    nest_def ++ "let x : Nest(Int) = " ++ nest_val(3) ++ " in x",
  ),
  check_program(
    ~errors=1,
    "1.Nest wrong d=2",
    nest_def ++ "let x : Nest(Int) = " ++ nest_wrong(2) ++ " in x",
  ),
  check_program("1.Stuff decl alone", stuff_def ++ "0"),
  check_program(
    "1.Stuff val d=1",
    stuff_def ++ "let x : Stuff(Int) = " ++ stuff_val(1) ++ " in x",
  ),
  check_program(
    "1.Stuff val d=2",
    stuff_def ++ "let x : Stuff(Int) = " ++ stuff_val(2) ++ " in x",
  ),
  check_program(
    "1.Stuff val d=3",
    stuff_def ++ "let x : Stuff(Int) = " ++ stuff_val(3) ++ " in x",
  ),
  check_program(
    ~errors=1,
    "1.Stuff wrong d=2",
    stuff_def ++ "let x : Stuff(Int) = " ++ stuff_wrong(2) ++ " in x",
  ),
  check_program("1.Mutual decl alone", mutual_def ++ "0"),
  check_program(
    "1.Mutual val d=1",
    mutual_def ++ "let x : A(Int) = A1(B1(1)) in x",
  ),
  check_program(
    "1.Mutual val d=2",
    mutual_def ++ "let x : A(Int) = A1(B2(A1(B1(B1(1))))) in x",
  ),
  check_program(
    "1.Mutual val d=3",
    mutual_def ++ "let x : A(Int) = A2(B2(A1(B1(B1(Some(1)))))) in x",
  ),
  check_program(
    ~errors=1,
    "1.Mutual wrong d=2",
    mutual_def ++ "let x : A(Int) = " ++ mutual_wrong(2) ++ " in x",
  ),
  /* 2. Two instances compared */
  check_program(
    ~errors=1,
    "2.Nest Int vs Bool",
    nest_def ++ "let x : Nest(Int) = End(1) in let y : Nest(Bool) = x in y",
  ),
  check_program(
    ~errors=1,
    "2.Nest Int vs (Int,Int)",
    nest_def
    ++ "let x : Nest(Int) = End(1) in let y : Nest((Int, Int)) = x in y",
  ),
  check_program(
    "2.Nest vs alias",
    nest_def
    ++ "type N2 = Nest in let x : Nest(Int) = End(1) in let y : N2(Int) = x in y",
  ),
  check_program(
    "2.Nest vs dup def",
    nest_def
    ++ "type Nest2(T) = + End(T) + More(Nest2((T, T))) in let x : Nest(Int) = End(1) in let y : Nest2(Int) = x in y",
  ),
  check_program(
    ~errors=1,
    "2.Nest vs unrolled def",
    nest_def
    ++ "type Nest2(T) = + End(T) + More(+ End((T, T)) + More(Nest2(((T, T), (T, T))))) in let x : Nest(Int) = End(1) in let y : Nest2(Int) = x in y",
  ),
  check_program(
    "2.Nest vs ?",
    nest_def
    ++ "let x : Nest(Int) = End(1) in let y : Nest(?) = x in let z : Nest(Int) = y in z",
  ),
  check_program(
    ~errors=1,
    "2.Stuff Int vs Bool",
    stuff_def
    ++ "let x : Stuff(Int) = Value(1) in let y : Stuff(Bool) = x in y",
  ),
  check_program(
    ~errors=1,
    "2.Stuff Int vs Stuff(Int)",
    stuff_def
    ++ "let x : Stuff(Int) = Value(1) in let y : Stuff(Stuff(Int)) = x in y",
  ),
  check_program(
    "2.Stuff vs dup def",
    stuff_def
    ++ "type Stuff2(T) = + Value(T) + Nested(Stuff2(Stuff2(T))) in let x : Stuff(Int) = Value(1) in let y : Stuff2(Int) = x in y",
  ),
  check_program(
    "2.Stuff vs ?",
    stuff_def
    ++ "let x : Stuff(Int) = Value(1) in let y : Stuff(?) = x in let z : Stuff(Int) = y in z",
  ),
  check_program(
    ~errors=1,
    "2.Mutual A Int vs Bool",
    mutual_def ++ "let x : A(Int) = A1(B1(1)) in let y : A(Bool) = x in y",
  ),
  check_program(
    ~errors=1,
    "2.Mutual A Int vs Option",
    mutual_def
    ++ "let x : A(Int) = A1(B1(1)) in let y : A(Option(Int)) = x in y",
  ),
  check_program(
    "2.Mutual A vs dup def",
    mutual_def
    ++ "type Adup(T) = + A1((rec B -> abs U -> + B1(U) + B2(Adup(B(U))))(T)) + A2((rec B -> abs U -> + B1(U) + B2(Adup(B(U))))(Option(T))) in let x : A(Int) = A1(B1(1)) in let y : Adup(Int) = x in y",
  ),
  check_program(
    ~errors=1,
    "2.Mutual A vs diff B2 (bounded by max_growing_work)",
    mutual_def
    ++ "type Adup(T) = + A1((rec B -> abs U -> + B1(U) + B2(Adup(B(Option(U)))))(T)) + A2((rec B -> abs U -> + B1(U) + B2(Adup(B(U))))(Option(T))) in let x : A(Int) = A1(B1(1)) in let y : Adup(Int) = x in y",
  ),
  check_program(
    "2.Mutual B passed into A1",
    mutual_def ++ "let y : B(Int) = B1(1) in let x : A(Int) = A1(y) in x",
  ),
  check_program(
    "2.Mutual A vs ?",
    mutual_def
    ++ "let x : A(Int) = A1(B1(1)) in let y : A(?) = x in let z : A(Int) = y in z",
  ),
];

let category_3_4_5 = [
  /* 3. Recursive functions by case (full, partly unknown, unannotated) */
  check_program(
    "3.Nest fn full ann",
    nest_def
    ++ "let depth : poly T -> Nest(T) -> Int = typfun T -> fun x -> case x | End(_) => 0 | More(m) => 1 + depth@<(T, T)>(m) end in depth@<Int>(More(More(End(((1, 2), (3, 4))))))",
  ),
  check_program(
    "3.Nest fn partly unknown",
    nest_def
    ++ "let depth : poly T -> Nest(T) -> ? = typfun T -> fun x -> case x | End(_) => 0 | More(m) => 1 + depth@<(T, T)>(m) end in depth@<Int>(More(End((1, 2))))",
  ),
  check_program(
    "3.Nest fn unannotated",
    nest_def
    ++ "let depth = typfun T -> fun x -> case x | End(_) => 0 | More(m) => 1 + depth@<(T, T)>(m) end in depth@<Int>(More(End((1, 2))))",
  ),
  check_program(
    "3.Stuff fn full ann",
    stuff_def
    ++ "let depth : poly T -> Stuff(T) -> Int = typfun T -> fun x -> case x | Value(_) => 0 | Nested(s) => 1 + depth@<Stuff(T)>(s) end in depth@<Int>(Nested(Nested(Value(Value(Value(1))))))",
  ),
  check_program(
    "3.Stuff fn partly unknown",
    stuff_def
    ++ "let depth : poly T -> Stuff(T) -> ? = typfun T -> fun x -> case x | Value(_) => 0 | Nested(s) => 1 + depth@<Stuff(T)>(s) end in depth@<Int>(Nested(Value(Value(1))))",
  ),
  check_program(
    "3.Stuff fn unannotated",
    stuff_def
    ++ "let depth = typfun T -> fun x -> case x | Value(_) => 0 | Nested(s) => 1 + depth@<Stuff(T)>(s) end in depth@<Int>(Nested(Value(Value(1))))",
  ),
  check_program(
    "3.Mutual fn full ann",
    mutual_def
    ++ "let fa : poly T -> A(T) -> Int = typfun T -> fun a -> let fb : poly U -> B(U) -> Int = typfun U -> fun b -> case b | B1(_) => 0 | B2(a2) => 1 + fa@<B(U)>(a2) end in case a | A1(b) => 1 + fb@<T>(b) | A2(b) => 1 + fb@<Option(T)>(b) end in fa@<Int>(A1(B2(A1(B1(B1(1))))))",
  ),
  /* 4. Containers, function arguments, casts through ? and back, equality */
  check_program(
    "4.Nest containers and casts",
    nest_def
    ++ "let x : Nest(Int) = More(End((1, 2))) in let tup : (Nest(Int), Int) = (x, 1) in let lst : [Nest(Int)] = [x] in let opt : Option(Nest(Int)) = Some(x) in let ltup : (n=Nest(Int), k=Int) = (n=x, k=1) in let f : Nest(Int) -> Int = fun n -> case n | End(v) => v | More(_) => 0 end in let h : ? = x in let y : Nest(Int) = h in let hf : ? = f in let g : Nest(Int) -> Int = hf in (tup, lst, opt, ltup, g(y), x == y)",
  ),
  check_program(
    "4.Stuff containers and casts",
    stuff_def
    ++ "let x : Stuff(Int) = Nested(Value(Value(1))) in let tup : (Stuff(Int), Int) = (x, 1) in let lst : [Stuff(Int)] = [x] in let opt : Option(Stuff(Int)) = Some(x) in let ltup : (s=Stuff(Int), k=Int) = (s=x, k=1) in let f : Stuff(Int) -> Int = fun s -> case s | Value(v) => v | Nested(_) => 0 end in let h : ? = x in let y : Stuff(Int) = h in let hf : ? = f in let g : Stuff(Int) -> Int = hf in (tup, lst, opt, ltup, g(y), x == y)",
  ),
  check_program(
    "4.Mutual containers and casts",
    mutual_def
    ++ "let x : A(Int) = A1(B2(A1(B1(B1(1))))) in let tup : (A(Int), Int) = (x, 1) in let lst : [A(Int)] = [x] in let opt : Option(A(Int)) = Some(x) in let ltup : (a=A(Int), k=Int) = (a=x, k=1) in let f : A(Int) -> Int = fun a -> case a | A1(_) => 1 | A2(_) => 2 end in let h : ? = x in let y : A(Int) = h in let hf : ? = f in let g : A(Int) -> Int = hf in (tup, lst, opt, ltup, g(y), x == y)",
  ),
  /* 5. Edits */
  check_program(
    "5.Nest arg -> ?",
    "type Nest(T) = + End(T) + More(Nest(?)) in let x : Nest(Int) = More(End(1)) in x",
  ),
  check_program(
    "5.Nest arg -> (T, ?)",
    "type Nest(T) = + End(T) + More(Nest((T, ?))) in let x : Nest(Int) = More(End((1, 2))) in x",
  ),
  check_program(
    "5.Nest arg -> larger",
    "type Nest(T) = + End(T) + More(Nest(((T, T), (T, T)))) in let x : Nest(Int) = More(End(((1, 2), (3, 4)))) in x",
  ),
  check_program(
    "5.Nest non-contractive loop",
    "type Nest(T) = Nest((T, T)) in let x : Nest(Int) = ? in x",
  ),
  check_program(
    "5.Stuff arg -> ?",
    "type Stuff(T) = + Value(T) + Nested(Stuff(?)) in let x : Stuff(Int) = Nested(Value(1)) in x",
  ),
  check_program(
    "5.Stuff non-contractive loop",
    "type Stuff(T) = Stuff(Stuff(T)) in let x : Stuff(Int) = ? in x",
  ),
  check_program(
    "5.Mutual non-contractive loop",
    "type A(T) = (rec B -> abs U -> A(B(U)))(T) in let x : A(Int) = ? in x",
  ),
];

let scaling_tests = [
  /* Statics + eval scaling: must not double with depth */
  check_scaling("Nest hole statics work", d => {
    let (_, _, n_err, st_work, _, _) =
      run_statics_and_eval(
        nest_def
        ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
      );
    check(int, "no errors", 0, n_err);
    st_work;
  }),
  check_scaling("Stuff hole statics work", d => {
    let (_, _, n_err, st_work, _, _) =
      run_statics_and_eval(
        stuff_def
        ++ Printf.sprintf("let x : Stuff(Int) = %s in x", stuff_hole(d)),
      );
    check(int, "no errors", 0, n_err);
    st_work;
  }),
  check_scaling("Mutual hole statics work", d => {
    let (_, _, n_err, st_work, _, _) =
      run_statics_and_eval(
        mutual_def
        ++ Printf.sprintf("let x : A(Int) = %s in x", mutual_hole(d)),
      );
    check(int, "no errors", 0, n_err);
    st_work;
  }),
  check_scaling("Nest recursive fn eval steps", d => {
    let (_, _, n_err, _, _, steps) =
      run_statics_and_eval(
        nest_def
        ++ "let depth : poly T -> Nest(T) -> Int = typfun T -> fun x -> case x | End(_) => 0 | More(m) => 1 + depth@<(T, T)>(m) end in depth@<Int>("
        ++ nest_hole(d)
        ++ ")",
      );
    check(int, "no errors", 0, n_err);
    steps;
  }),
  check_scaling("Nest cast through ? and back eval steps", d => {
    let (_, _, n_err, _, _, steps) =
      run_statics_and_eval(
        nest_def
        ++ Printf.sprintf(
             "let x : Nest(Int) = %s in let h : ? = x in let y : Nest(Int) = h in 0",
             nest_hole(d),
           ),
      );
    check(int, "no errors", 0, n_err);
    steps;
  }),
  check_scaling(
    "Nest coverage nested patterns (exhaustive)",
    ~n=6,
    d => {
      let (_, _, n_err, st_work, _, _) =
        run_statics_and_eval(nest_case(~exhaustive=true, d));
      check(int, "no errors", 0, n_err);
      st_work;
    },
  ),
  check_scaling(
    "Nest coverage nested patterns (non-exhaustive)",
    ~n=6,
    d => {
      let (_, _, n_err, st_work, _, _) =
        run_statics_and_eval(nest_case(~exhaustive=false, d));
      check(int, "one error", 1, n_err);
      st_work;
    },
  ),
  /* Editor operations on Nest's 2^d-tree DAG type: all bounded / linear! */
  check_scaling("Nest Typ.pretty_print nodes built", d => {
    let (info_map, _) =
      StandaloneProgram.statics_and_elab(
        parse_exp(
          nest_def
          ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
        ),
      );
    let ty = find_hole_info(info_map).ana;
    let b0 = IdTagged.built^;
    let s = Typ.pretty_print(ty);
    check(bool, "non-empty", true, String.length(s) > 0);
    IdTagged.built^ - b0;
  }),
  check_scaling("Nest TypToSegment nodes built", d => {
    let (info_map, _) =
      StandaloneProgram.statics_and_elab(
        parse_exp(
          nest_def
          ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
        ),
      );
    let ty = find_hole_info(info_map).ana;
    let b0 = IdTagged.built^;
    ignore(TypToSegment.typ_to_segment(~settings=seg_settings, ty));
    IdTagged.built^ - b0;
  }),
  check_scaling("Nest CursorInspector (show_vars_in + segment) built", d => {
    let (info_map, _) =
      StandaloneProgram.statics_and_elab(
        parse_exp(
          nest_def
          ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
        ),
      );
    let hole = find_hole_info(info_map);
    let b0 = IdTagged.built^;
    ignore(
      TypToSegment.typ_to_segment_shown(
        ~settings=seg_settings,
        ~show=Typ.show_vars_in(~ctx=hole.ctx, [hole.ana]),
        hole.ana,
      ),
    );
    IdTagged.built^ - b0;
  }),
  check_scaling("Nest ErrorPrint.all on wrong shape built", d => {
    let (info_map, _) =
      StandaloneProgram.statics_and_elab(
        parse_exp(
          nest_def
          ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_wrong(d)),
        ),
      );
    let b0 = IdTagged.built^;
    let errs = ErrorPrint.all(info_map);
    check(int, "one error", 1, List.length(errs));
    IdTagged.built^ - b0;
  }),
  check_scaling("Nest ExpToSegment on evaluated hole built", d => {
    let (_, evaluated, n_err, _, _, _) =
      run_statics_and_eval(
        nest_def
        ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
      );
    check(int, "no errors", 0, n_err);
    let b0 = IdTagged.built^;
    ignore(
      ExpToSegment.exp_to_segment(~settings=exp_print_settings, evaluated),
    );
    IdTagged.built^ - b0;
  }),
  check_scaling("Nest Typ.diff work", d => {
    let (info_map, _) =
      StandaloneProgram.statics_and_elab(
        parse_exp(
          nest_def
          ++ Printf.sprintf("let x : Nest(Int) = %s in x", nest_hole(d)),
        ),
      );
    let hole = find_hole_info(info_map);
    let ty2 = Typ.all_ids_temp(hole.ana);
    let w0 = TypWalk.work^;
    let ids = Typ.diff(~ctx=hole.ctx, hole.ana, ty2);
    check(int, "no diff ids", 0, List.length(ids));
    TypWalk.work^ - w0;
  }),
  check_scaling("Nest probe DynamicTypInfer (Statics.mk on sample) work", d => {
    let code =
      nest_def
      ++ Printf.sprintf(
           "let x : Nest(Int) = %s in (^^probe(x), ^^probe(x))",
           nest_hole(d),
         );
    let (probes, info_map) = Test_DynamicTypInfer.evaluate_probes(code);
    let w0 = TypWalk.work^;
    let b0 = IdTagged.built^;
    let tys =
      Id.Map.to_alist(probes)
      |> List.filter_map(~f=((pid, samples)) =>
           Option.bind(Statics.Map.lookup(pid, info_map), ~f=info =>
             DynamicTypInfer.dynamic_typ_of_samples(
               ~ctx=Info.ctx_of(info),
               samples,
             )
           )
         );
    let work = TypWalk.work^ - w0 + (IdTagged.built^ - b0);
    switch (tys) {
    | [t1, t2] =>
      check(bool, "probes fast_equal", true, Typ.fast_equal(t1, t2));
      let ctx =
        Id.Map.to_alist(probes)
        |> List.hd_exn
        |> fst
        |> Statics.Map.lookup(_, info_map)
        |> Option.value_exn
        |> Info.ctx_of;
      check(
        bool,
        "probes equal_up_to_aliases",
        true,
        Typ.equal_up_to_aliases(ctx, t1, t2),
      );
    | _ => fail("expected two probe types")
    };
    work;
  }),
  check_scaling(
    "Nest TyDi constructor completion work",
    ~n=5,
    d => {
      let tydi_code =
        nest_def
        ++ Printf.sprintf(
             "let x : Nest(Int) = %sMo¦%s in x",
             repeat(d, "More("),
             repeat(d, ")"),
           );
      let w0 = TypWalk.work^;
      let actions = Test_Editing.mk(tydi_code);
      let z = Test_Editing.perform(Zipper.init(), actions);
      let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
      let (imap, _) =
        Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
      let ci = Indicated.ci_for_completion(z, imap);
      let suggestion =
        Option.bind(TyDi.set_buffer(~ci, z), ~f=TyDi.get_unparsed_buffer);
      check(option(string), "suggests More(", Some("re("), suggestion);
      TypWalk.work^ - w0;
    },
  ),
  test_case(
    "truncate_shared leaves non-shared types untouched",
    `Quick,
    () => {
      let big_flat =
        Typ.temp(Prod(List.init(250, ~f=_ => Typ.temp(Atom(Int)))));
      check(
        bool,
        "non-shared preserved",
        true,
        phys_equal(big_flat, Typ.truncate_shared(big_flat)),
      );
    },
  ),
  check_scaling("simple non-nested List(Int) statics + printing", d => {
    let code =
      "type MyList(T) = + MNil + MCons(T, MyList(T)) in let x : MyList(Int) = "
      ++ repeat(d, "MCons(1, ")
      ++ "?"
      ++ repeat(d, ")")
      ++ " in x";
    let (info_map, _, n_err, st_work, _, _) = run_statics_and_eval(code);
    check(int, "no errors", 0, n_err);
    let ty = find_hole_info(info_map).ana;
    let printed = Typ.pretty_print(ty);
    check(string, "non-nested type stays compact", "MyList(Int)", printed);
    st_work;
  }),
];

let tests = (
  "NestedTypes",
  category_1_and_2 @ category_3_4_5 @ scaling_tests,
);
