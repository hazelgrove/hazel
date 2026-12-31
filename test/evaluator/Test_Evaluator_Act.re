open Alcotest;
open Language;
open Test_Evaluator_Prelude;

/* run_act(m) in these programs is the livelit runner's run (as_runner) */
let parse_exp = (s: string): Exp.t =>
  as_runner(Test_Evaluator_Prelude.parse_exp(s));
let parse_and_evaluate = (s: string) => evaluate(elaborate(parse_exp(s)));

/* Mutable arrays, cells, objects and actions (BuiltinsAct), and the syntax for actions (ActSugar, made by MakeTerm):
     let p <- m in e    bind(m, fun p -> e)
     m; e               bind(m, fun _ -> e), when m is an action by its type (JS(T) or ST(s, T))
     a[i]               get(cell(a, i))
     c := v             set(c, v), and a[i] := v is set(cell(a, i), v)
   Each program is run by the interpreter and its answer compared with the one expected. */

/* A program with the syntax, read as text is read (FastParse, then MakeTerm): typing let in the editor gives let = in,
   so let <- in comes only from text. */
let parse_text = (s: string): Exp.t =>
  switch (Haz3lcore.FastParse.of_text(~root=Exp, s)) {
  | Some(seg) => as_runner(Haz3lcore.MakeTerm.go(seg).term)
  | None =>
    fail(
      "the fast parser bails on "
      ++ s
      ++ ": "
      ++ Option.value(Haz3lcore.FastParse.bail_note^, ~default="no note"),
    )
  };
let run_text = (s: string): Exp.t => evaluate(elaborate(parse_text(s)));

let evaluates_to = (name: string, program: string, answer: string) =>
  test_case(name, `Quick, () =>
    check(
      dhexp_typ,
      program,
      parse_and_evaluate(answer),
      parse_and_evaluate(program),
    )
  );

/* the same answer with the syntax as with the calls written out (or as the answer itself) */
let desugars = (name: string, sugar: string, plain: string) =>
  test_case(name, `Quick, () =>
    check(
      dhexp_typ,
      sugar ++ "\n  against\n" ++ plain,
      run_text(plain),
      run_text(sugar),
    )
  );

/* (Cyrus's review of #2873, bug 1; Matthew: "Yes, by type") m; e is a bind
   when m is an action by its type, whatever its form */
let seq_by_type = [
  desugars(
    "a local get before ; is ordinary",
    "let get = fun x -> x + 1 in (get(1); 2)",
    "2",
  ),
  desugars(
    "an action in an if, before ;",
    "let a = floats32(1) in run_act((if true then a[0] := 1. else pure(())); a[0])",
    "1.",
  ),
  desugars(
    "an action from a helper, before ;",
    "let a = floats32(1) in let w = fun v -> a[0] := v in run_act(w(1.); a[0])",
    "1.",
  ),
  desugars("a value before ; is still a sequence", "(1; 2)", "2"),
  evaluates_to(
    "a scoped action, ST(s, T), before ;",
    "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(1), fun a -> set_in@<s>(cell_in@<s>(a, 0), 5.); get_in@<s>(cell_in@<s>(a, 0))))",
    "5.",
  ),
];

let arrays = [
  test_case(
    "oversized indices and lengths do not throw",
    `Quick,
    () => {
      ignore(
        parse_and_evaluate("peek(bytes(1), 1000000000000000000000000000000)"),
      );
      ignore(parse_and_evaluate("bytes(1000000000000000000000000000000)"));
    },
  ),
  evaluates_to(
    "wrap before narrowing a large byte",
    "let a = bytes(1) in run_act(set(cell(a, 0), 18446744073709551619); get(cell(a, 0)))",
    "3",
  ),
  evaluates_to(
    "wrap a large signed word",
    "let a = ints32(1) in run_act(set(cell(a, 0), 18446744073709551615); get(cell(a, 0)))",
    "-1",
  ),
  evaluates_to(
    "an array written, then read",
    "let a = floats32(2) in run_act(bind(set(cell(a, 0), 2.5), fun _ -> get(cell(a, 0))))",
    "2.5",
  ),
  evaluates_to(
    "a new array holds zeros",
    "let a = ints32(3) in run_act(get(cell(a, 2)))",
    "0",
  ),
  evaluates_to("an array's size", "size(ints32(5))", "5"),
  evaluates_to(
    "a byte keeps its value mod 256",
    "let b = bytes(2) in run_act(bind(set(cell(b, 1), 300), fun _ -> get(cell(b, 1))))",
    "44",
  ),
  evaluates_to(
    "peek reads an array outside an action",
    "let a = floats32(2) in let u = run_act(set(cell(a, 1), 4.)) in peek(a, 1)",
    "4.",
  ),
  evaluates_to(
    "an action is a value: made once, run twice",
    "let a = ints32(1) in let inc = bind(get(cell(a, 0)), fun v -> set(cell(a, 0), v + 1)) in let u = run_act(inc) in let w = run_act(inc) in peek(a, 0)",
    "2",
  ),
  evaluates_to(
    "each runs an action for each index",
    "let a = ints32(4) in run_act(bind(each(0, 4, fun i -> set(cell(a, i), i * i)), fun _ -> get(cell(a, 3))))",
    "9",
  ),
  evaluates_to(
    "pure: an action that only answers",
    "run_act(bind(pure(20), fun x -> pure(x + 1)))",
    "21",
  ),
];

let syntax = [
  desugars(
    "the action syntax is the calls written out",
    "let a = floats32(2) in run_act(a[0] := 2.5; let x <- a[0] in a[1] := x +. 1.; a[1])",
    "let a = floats32(2) in run_act(bind(set(cell(a, 0), 2.5), fun _ -> bind(get(cell(a, 0)), fun x -> bind(set(cell(a, 1), x +. 1.), fun _ -> get(cell(a, 1))))))",
  ),
  desugars(
    "the action syntax: the answer",
    "let a = floats32(2) in run_act(a[0] := 2.5; let x <- a[0] in a[1] := x +. 1.; a[1])",
    "3.5",
  ),
  desugars(
    "the action syntax: each by :=",
    "let a = ints32(4) in run_act(each(0, 4, fun i -> a[i] := i * 3); let s <- a[3] in pure(s))",
    "9",
  ),
  desugars(
    "the action syntax: actions as values",
    "let a = floats32(3) in let inc = fun k -> (let v <- a[k] in a[k] := v +. 1.) in run_act(let _ <- inc(0) in let _ <- inc(0) in let _ <- inc(2) in let x <- a[0] in let y <- a[2] in pure(x +. y))",
    "3.",
  ),
  desugars(
    "the action syntax: a pattern at <-",
    "run_act(let (p, q) <- pure((1, 2)) in pure(p + q))",
    "3",
  ),
  desugars(
    "the action syntax: c := v, c a cell",
    "let b = bytes(2) in let c = cell(b, 1) in run_act(c := 300; get(c))",
    "44",
  ),
  /* m; e binds when m is an action: by its form (a set, a get, a bind, a :=, ...) as MakeTerm builds it, and by its
     type, JS(T), as Statics elaborates it; let _ <- m in e runs it too */
  /* (since Cyrus's review of #2873, bug 1, and Matthew's "Yes, by type": an
     action before ; runs, whatever its form, as its type says it is one) */
  desugars(
    "the action syntax: a call of the program's own before ; runs (an action by its type)",
    "let a = ints32(1) in let w = fun v -> a[0] := v in run_act(w(5); a[0])",
    "5",
  ),
  desugars(
    "the action syntax: a call of the program's own, run by let _ <-",
    "let a = ints32(1) in let w = fun v -> a[0] := v in run_act(let _ <- w(5) in a[0])",
    "5",
  ),
  desugars(
    "the action syntax: a set of the program's own does not change what := means",
    "let set = fun (c, v) -> pure(0) in let a = ints32(1) in run_act(a[0] := 7; a[0])",
    "7",
  ),
  desugars(
    "the action syntax, typed with Cell and JS",
    "let f : (Cell(Float), Float) -> JS(()) = fun (c, v) -> c := v in let a = floats32(1) in run_act(let _ <- f(cell(a, 0), 1.5) in a[0])",
    "1.5",
  ),
];

/* records that can be written: obj copies a record into the store, field(o, "x") is the cell of its field x, fields(o)
   reads them all back */
let objects = [
  evaluates_to(
    "an object: a field written, then the whole record read",
    {|let o = obj((x = 1, y = 2.5)) in run_act(bind(set(field(o, "x"), 5), fun _ -> fields(o)))|},
    "(x = 5, y = 2.5)",
  ),
  evaluates_to(
    "an object: a field read, then written from it",
    {|let o = obj((n = 3, s = "a")) in run_act(bind(get(field(o, "n")), fun v -> bind(set(field(o, "n"), v * 2), fun _ -> get(field(o, "n")))))|},
    "6",
  ),
  evaluates_to(
    "an object: the record it was made from stays a value",
    {|let r = (x = 1, y = 2) in let o = obj(r) in let u = run_act(set(field(o, "x"), 9)) in (r.x, run_act(get(field(o, "x"))))|},
    "(1, 9)",
  ),
  evaluates_to(
    "an object: a field's cell as a value, each adding to it",
    {|let o = obj((sum = 0, k = 1)) in let c = field(o, "sum") in run_act(bind(each(0, 5, fun i -> bind(get(c), fun s -> set(c, s + i))), fun _ -> fields(o)))|},
    "(sum = 10, k = 1)",
  ),
  evaluates_to(
    "an object: its field named by a string made at run time",
    {|let o = obj((ab = 1, b = 2)) in let k = "a" ++ "b" in run_act(bind(set(field(o, k), 7), fun _ -> fields(o)))|},
    "(ab = 7, b = 2)",
  ),
  evaluates_to(
    "an object typed: Obj((x = Int, y = Float)), its answer JS((x = Int, y = Float))",
    {|let o : Obj((x = Int, y = Float)) = obj((x = 1, y = 2.)) in let m : JS((x = Int, y = Float)) = bind(set(field(o, "y"), 0.5), fun _ -> fields(o)) in run_act(m)|},
    "(x = 1, y = 0.5)",
  ),
  desugars(
    "an object, with the action syntax",
    {|let o = obj((x = 1, y = 2)) in run_act(field(o, "x") := 5; let y <- get(field(o, "y")) in field(o, "y") := y + 10; fields(o))|},
    "(x = 5, y = 12)",
  ),
];

/* a run with a scope: run_in : forall a -> (forall s -> ST(s, a)) -> a, the scope's actions applied to types; the
   types are erased when it runs */
let scoped = [
  test_case(
    "a suspended run keeps only its own writes across previews",
    `Quick,
    () => {
      module F = IdTagged.FreshGrammar.Exp;
      let call = name => {
        let fn =
          List.find_exn(BuiltinsAct.fns, ~f=f => String.equal(f.name, name));
        arg => Option.value_exn(fn.imp(arg));
      };
      let pair = (a, b) => F.tuple([a, b]);
      let step = call("%run_scoped");
      let continuation = (e: Exp.t) =>
        switch (e.term) {
        | Grammar.Ap(_, _, { term: Tuple([action, state]), _ }) => (
            TupleEntry.value(action),
            TupleEntry.value(state),
          )
        /* Every suspended action is %run_scoped((next, state)).
           A terminal answer cannot supply the next step's state. */
        | _ => fail("expected a scoped continuation")
        };
      let continuation_state = e => snd(continuation(e));
      let initial = continuation_state(call("run_in", F.int(0)));
      let before = BuiltinsAct.suspended_scopes();
      let cells =
        List.init(
          256,
          ~f=_ => {
            let (_, a) = BuiltinsAct.adopt(I32, [|0.|]);
            call("cell", pair(a, F.int(0)));
          },
        );
      let set = call("set");
      let bind = call("bind");
      let get = call("get");
      let write = (state, c, n) =>
        continuation_state(
          step(
            pair(bind(pair(set(pair(c, F.int(n))), F.int(0))), state),
          ),
        );
      /* Replay the exact bound read, including the token from before
         the write. Its argument to the continuation must not change. */
      let replay = (cell, state, old) => {
        let input = pair(bind(pair(get(cell), F.int(0))), state);
        let read = () => {
          let (action, token) = continuation(step(input));
          switch (action.term) {
          | Grammar.Ap(_, _, arg) =>
            check(dhexp_typ, "saved read", F.int(old), arg)
          /* Bind must apply its continuation to the value just read. */
          | _ => fail("expected an application to the value read")
          };
          token;
        };
        let next = write(read(), cell, 42);
        ignore(read());
        check(
          dhexp_typ,
          "later read",
          F.int(42),
          step(pair(get(cell), next)),
        );
        ignore(read());
      };
      let cell = List.hd_exn(cells);
      replay(cell, initial, 0);
      replay(cell, write(initial, cell, 7), 7);
      let obj =
        call(
          "obj",
          F.tuple_entries([
            F.labeled("x", F.int(3)),
            F.labeled("y", F.int(4)),
          ]),
        );
      let field = call("field", pair(obj, F.string("x")));
      replay(field, initial, 3);
      replay(field, write(initial, field, 8), 8);
      let root = F.int(0);
      let (c, kept, branch) =
        BuiltinsAct.with_stepper_store(
          root,
          () => {
            let (_, a) = BuiltinsAct.adopt(I32, [|0.|]);
            let c = call("cell", pair(a, F.int(0)));
            let start = continuation_state(call("run_in", F.int(0)));
            /* Back up across a write, discard its continuation and repeat it.
               Keep two different versions for the next stepper click. */
            ignore(write(start, c, 7));
            let kept = write(start, c, 7) |> Exp.replace_all_ids;
            let branch = write(kept, c, 9);
            (c, kept, branch);
          },
        );
      BuiltinsAct.with_stepper_store(
        root,
        () => {
          check(
            dhexp_typ,
            "later write",
            F.int(9),
            step(pair(get(c), branch)),
          );
          check(
            dhexp_typ,
            "saved write",
            F.int(7),
            step(pair(get(c), kept)),
          );
          check(int, "no abandoned scope", 0, BuiltinsAct.suspended_scopes());
        },
      );
      let saved =
        List.foldi(cells, ~init=initial, ~f=(i, state, c) =>
          write(state, c, i + 1)
        );
      check(
        int,
        "one suspended run",
        before + 1,
        BuiltinsAct.suspended_scopes(),
      );
      let first = List.hd_exn(cells);
      BuiltinsAct.dry_run(() => {
        let next = write(saved, first, 999);
        check(
          dhexp_typ,
          "preview",
          F.int(999),
          step(pair(get(first), next)),
        );
      });
      check(
        int,
        "preview restored the scope",
        before + 1,
        BuiltinsAct.suspended_scopes(),
      );
      check(
        dhexp_typ,
        "first write survived",
        F.int(1),
        step(pair(get(first), saved)),
      );
      check(int, "scope released", before, BuiltinsAct.suspended_scopes());
      let seventh = List.nth_exn(cells, 6);
      let final_read = pair(get(seventh), saved);
      check(dhexp_typ, "replay the saved read", F.int(7), step(final_read));
      BuiltinsAct.dry_run(() => {
        let resumed = write(saved, seventh, 99);
        check(
          dhexp_typ,
          "preview of a completed run",
          F.int(99),
          step(pair(get(seventh), resumed)),
        );
      });
      check(
        int,
        "preview left no active scope",
        before,
        BuiltinsAct.suspended_scopes(),
      );
      check(dhexp_typ, "repeat the saved read", F.int(7), step(final_read));
    },
  ),
  test_case(
    "completed runs release their private arrays and objects",
    `Quick,
    () => {
      let before = BuiltinsAct.suspended_scopes();
      let arrays = Stdlib.Hashtbl.length(BuiltinsAct.arrays);
      let objects = Stdlib.Hashtbl.length(BuiltinsAct.objects);
      let run = "run_in@<Int>(typfun s -> lift_in@<s>@<()>(set(cell(a, 0), 7)); lift_in@<s>@<()>(set(field(o, \"x\"), 9)); lift_in@<s>@<Int>(get(cell(a, 0))))";
      let program =
        "let a = ints32(4096) in let o = obj((x = 1, y = 2)) in "
        ++ String.concat(List.init(8, ~f=_ => "let _ = " ++ run ++ " in "))
        ++ "("
        ++ run
        ++ ", peek(a, 0), run_act(get(field(o, \"x\"))))";
      check(
        dhexp_typ,
        "private reads and original values",
        parse_and_evaluate("(7, 0, 1)"),
        parse_and_evaluate(program),
      );
      check(
        int,
        "only the original array",
        arrays + 1,
        Stdlib.Hashtbl.length(BuiltinsAct.arrays),
      );
      check(
        int,
        "only the original object",
        objects + 1,
        Stdlib.Hashtbl.length(BuiltinsAct.objects),
      );
      check(
        int,
        "all scopes released",
        before,
        BuiltinsAct.suspended_scopes(),
      );
    },
  ),
  test_case("interleaved writes through private aliases", `Quick, () => {
    List.iter(
      [0, 1, 2, 3],
      ~f=seed => {
        let names = [|"a", "b", "c", "d"|];
        let expected = [|0, 0|];
        List.iter(List.range(0, 8), ~f=i =>
          expected[(seed + i) mod 2] = i + 1
        );
        let writes =
          List.init(
            8,
            ~f=i => {
              let j = (seed + i * 3) mod 4;
              "lift_in@<s>@<()>(set(cell("
              ++ names[j]
              ++ ", 0), "
              ++ Int.to_string(i + 1)
              ++ ")); ";
            },
          )
          |> String.concat(~sep="");
        let program =
          "let a = ints32(1) in let b = ints32(1) in let c = a in let d = b in let r = run_in@<Int>(typfun s -> "
          ++ writes
          ++ "bind_in@<s>@<Int>@<Int>(lift_in@<s>@<Int>(get(cell(c, 0))), fun x -> bind_in@<s>@<Int>@<Int>(lift_in@<s>@<Int>(get(cell(b, 0))), fun y -> pure_in@<s>@<Int>(10 * x + y)))) in (r, peek(a, 0), peek(b, 0))";
        check(
          dhexp_typ,
          program,
          parse_and_evaluate(
            "(" ++ Int.to_string(expected[0] * 10 + expected[1]) ++ ", 0, 0)",
          ),
          parse_and_evaluate(program),
        );
      },
    )
  }),
  test_case("host-only names have no interpreter implementation", `Quick, () =>
    List.iter(
      [
        "call",
        "callback",
        "try_act",
        "try_catch",
        "try_finally",
        "host",
        "construct",
        "defined",
        "field_or",
        "obj_with",
        "js_string",
        "js_number",
      ],
      ~f=name => {
        let fn =
          List.find_exn(BuiltinsAct.fns, ~f=f => String.equal(f.name, name));
        check(
          bool,
          name,
          true,
          Option.is_none(fn.imp(parse_and_evaluate("1"))),
        );
      },
    )
  ),
  evaluates_to(
    "fields sees the scoped object while the caller sees the original",
    {|let o = obj((x = 1, y = 2)) in let r = run_in@<(x = Int, y = Int)>(typfun s -> bind_in@<s>@<()>@<(x = Int, y = Int)>(lift_in@<s>@<()>(set(field(o, "x"), 9)), fun _ -> lift_in@<s>@<(x = Int, y = Int)>(fields(o)))) in (r.x, run_act(get(field(o, "x"))))|},
    "(9, 1)",
  ),
  evaluates_to(
    "run_in leaves an outside array unchanged",
    "let a = ints32(1) in let _ = run_in@<()>(typfun s -> lift_in@<s>@<()>(set(cell(a, 0), 7))) in peek(a, 0)",
    "0",
  ),
  evaluates_to(
    "a scoped write through an alias is private",
    "let a = ints32(1) in let b = a in let x = run_in@<Int>(typfun s -> bind_in@<s>@<()>@<Int>(lift_in@<s>@<()>(set(cell(a, 0), 7)), fun _ -> lift_in@<s>@<Int>(get(cell(b, 0))))) in (x, peek(a, 0))",
    "(7, 0)",
  ),
  evaluates_to(
    "a run with a scope: an array made, written and read in it",
    "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(2), fun a -> bind_in@<s>@<()>@<Float>(lift_in@<s>@<()>(set(cell(a, 1), 2.5)), fun _ -> lift_in@<s>@<Float>(get(cell(a, 1))))))",
    "2.5",
  ),
  evaluates_to(
    "a run with a scope: an action of no scope, lifted, on an array made outside it",
    "let b = ints32(2) in run_in@<Int>(typfun s -> bind_in@<s>@<()>@<Int>(lift_in@<s>@<()>(set(cell(b, 0), 7)), fun _ -> lift_in@<s>@<Int>(get(cell(b, 0)))))",
    "7",
  ),
  evaluates_to(
    "a run with a scope: pure_in, its answer used",
    "run_in@<Int>(typfun s -> pure_in@<s>@<Int>(3)) + 1",
    "4",
  ),
  evaluates_to(
    "a run with a scope: a cell of the scope written and read",
    "run_in@<Float>(typfun s -> bind_in@<s>@<Floats32In(s)>@<Float>(floats32_in@<s>(3), fun a -> bind_in@<s>@<()>@<Float>(set_in@<s>(cell_in@<s>(a, 2), 1.25), fun _ -> get_in@<s>(cell_in@<s>(a, 2)))))",
    "1.25",
  ),
];

/* (Cyrus's review of #2873, bugs 5 and 6) */
let no_errors = (program: string) => {
  let (map, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(program),
    );
  Id.Map.fold(map, ~init=0, ~f=(~key as _, ~data as info: Info.t, n) =>
    List.is_empty(Info.marks_of(info)) ? n : n + 1
  );
};
let review_5_6 = [
  /* bug 5: a sum's constructor named like a builtin type of two parameters, with a tuple payload, as on dev */
  test_case(
    "a sum's constructor named ST, of two",
    `Quick,
    () => {
      let p = "type T = + ST(Int, Int) + B in let x : T = ST(1, 2) in case x | ST(a, b) => a + b | B => 0 end";
      check(int, "errors in " ++ p, 0, no_errors(p));
      check(dhexp_typ, p, parse_and_evaluate("3"), parse_and_evaluate(p));
    },
  ),
  test_case(
    "a sum's constructor named CellIn, of two",
    `Quick,
    () => {
      let p = "type T = + A + CellIn(Bool, Int) in case (CellIn(true, 4) : T) | CellIn(b, n) => if b then n else 0 | A => 1 end";
      check(int, "errors in " ++ p, 0, no_errors(p));
      check(dhexp_typ, p, parse_and_evaluate("4"), parse_and_evaluate(p));
    },
  ),
  /* bug 6: a cast to a Named type checks which one; a cell is a Cell, not an action */
  evaluates_to(
    "a cell through ? to Cell(Float), read",
    "let x : ? = cell(floats32(1), 0) in let c : Cell(Float) = x in run_act(get(c))",
    "0.",
  ),
  test_case(
    "a cell through ? to JS(Float) is a failed cast",
    `Quick,
    () => {
      let p = "let x : ? = cell(floats32(1), 0) in let m : JS(Float) = x in run_act(m)";
      let shown = Exp.show(parse_and_evaluate(p));
      check(
        bool,
        p ++ " keeps its cast: " ++ shown,
        true,
        String.is_substring(shown, ~substring="Asc"),
      );
    },
  ),
];

/* (Matthew and Cyrus, 12-24) A JS(T) runs only in a livelit's init and
   update: a program cannot run one itself, and one it answers is a value */
let errors_in = (program: string): int => {
  let (map, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      Test_Evaluator_Prelude.parse_exp(program),
    );
  Id.Map.fold(map, ~init=0, ~f=(~key as _, ~data as info: Info.t, n) =>
    List.is_empty(Info.marks_of(info)) ? n : n + 1
  );
};
let js_runs_only_in_a_livelit = [
  test_case(
    "a private run cannot allocate an editor reference",
    `Quick,
    () => {
      let p = "run_in@<ForeignRef>(typfun s -> lift_in@<s>@<ForeignRef>(foreign_new(1)))";
      check(int, "accepted through JS consistency", 0, errors_in(p));
      let before = BuiltinsAct.suspended_scopes();
      let shown = Exp.show(parse_and_evaluate(p));
      check(
        bool,
        "editor request remains pending",
        true,
        String.is_substring(shown, ~substring="NewForeign"),
      );
      check(
        int,
        "no private scope retained",
        before,
        BuiltinsAct.suspended_scopes(),
      );
    },
  ),
  test_case(
    "js_number needs a JavaScript host",
    `Quick,
    () => {
      let p = {|js_number("42")|};
      check(int, "available signature", 0, errors_in(p));
      check(
        bool,
        "interpreter leaves the call pending",
        true,
        String.is_substring(
          Exp.show(parse_and_evaluate(p)),
          ~substring="js_number",
        ),
      );
    },
  ),
  test_case(
    "run_act is not a builtin a program can call",
    `Quick,
    () => {
      check(
        bool,
        "run_act is unbound",
        true,
        Option.is_none(
          Ctx.lookup_var(Builtins.ctx_init(Some(Int)), "run_act"),
        ),
      );
      check(
        bool,
        "a program calling run_act has an error",
        true,
        errors_in("run_act(pure(1))") > 0,
      );
    },
  ),
  test_case(
    "the runner's builtin is not a name a program can write", `Quick, () =>
    check(
      bool,
      "%run_js does not lex as a name",
      false,
      String.for_all(BuiltinsAct.run_js_name, ~f=c =>
        Char.is_alphanum(c) || Char.equal(c, '_')
      ),
    )
  ),
  test_case(
    "a JS value at the top level is a value, not run",
    `Quick,
    () => {
      let p = "let a = floats32(1) in let m = set(cell(a, 0), 2.) in (m, peek(a, 0))";
      let shown =
        Exp.show(evaluate(elaborate(Test_Evaluator_Prelude.parse_exp(p))));
      check(
        bool,
        p ++ " answers the action, unrun: " ++ shown,
        true,
        String.is_substring(shown, ~substring="%Set"),
      );
      check(
        dhexp_typ,
        "the array is as it was",
        parse_and_evaluate("0."),
        Test_Evaluator_Prelude.parse_and_evaluate(
          "let a = floats32(1) in let m = set(cell(a, 0), 2.) in peek(a, 0)",
        ),
      );
    },
  ),
];

let tests = (
  "Evaluator: arrays, cells, objects and actions",
  arrays
  @ syntax
  @ objects
  @ scoped
  @ seq_by_type
  @ review_5_6
  @ js_runs_only_in_a_livelit,
);
