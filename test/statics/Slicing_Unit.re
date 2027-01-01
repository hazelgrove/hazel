/* Unit tests: programs with golden Min slices of the root's synthesised type, taken from the approved slicing decisions. */
open Language;
open Test_Slicing_Prelude;
module P = Slicing_Harness;

type golden = {
  name: string,
  program: string,
  query: string,
  slice: string,
};

let goldens = [
  {
    name: "D5 head of a cons pattern",
    program: "let x::xs = [1, 2] in x",
    query: "Int",
    slice: "let x::? = [1, ?] in x",
  },
  {
    name: "D5 tail of a cons pattern",
    program: "let x::xs = [1, 2] in xs",
    query: "[?]",
    slice: "let ?::xs = ? in xs",
  },
  {
    name: "D8 folded parameterised alias",
    program: "type Opt(A) = Nope + Just(A) in Nope",
    query: "Nope + Just(?)",
    slice: "type Opt(?) = Nope + Just(?) in Nope",
  },
  {
    name: "recursive let cut",
    program: "let f = fun n -> if n == 0 then 1 else f(n - 1) in f",
    query: "? -> Int",
    slice: "let f = fun ? -> if ? then 1 else ? in f",
  },
  {
    name: "annotated recursive let cut",
    program: "let f : Int -> Int = fun n -> if n == 0 then 1 else f(n - 1) in f",
    query: "Int -> Int",
    slice: "let f : (Int -> Int) = ? in f",
  },
  {
    name: "D11 module member",
    program: "module M = { let x = 1 } in M.x",
    query: "Int",
    slice: "module M = { let x = 1 } in M.x",
  },
  {
    name: "type application",
    program: "(typfun A -> fun (x : A) -> (x, 1))@<Int>",
    query: "? -> (?, Int)",
    slice: "(typfun ? -> fun ? -> (?, 1))@<?>",
  },
  {
    name: "type application with two occurrences",
    program: "(typfun A -> fun (x : A) -> (x, x))@<Int>",
    query: "Int -> ?",
    slice: "(typfun A -> fun (?:A) -> ?)@<Int>",
  },
  {
    name: "labelled tuple against its annotation",
    program: "(b = true, a = 1) : (a = Int, b = Bool)",
    query: "(a = Int, b = Bool)",
    slice: "? : (a = Int, b = Bool)",
  },
  {
    name: "case over a recursive type",
    program: "type L = rec T -> Nil + Cons(Int, T) in case Cons(1, Nil) | Cons(h, t) => h | Nil => 0 end",
    query: "Int",
    slice: "type L = rec ? -> (? + Cons(Int, ?)) in case ? | Cons(h, ?) => h | ? => ? end",
  },
];

let squash = s =>
  String.filter(s, ~f=c => !Char.is_whitespace(c) && !Char.equal(c, '_'));

let prog_of = (e, sm: SliceMap.t): P.prog => {
  e,
  sm,
  root: Exp.rep_id(e),
  full: Option.value(P.syn(sm, Exp.rep_id(e)), ~default=TypGap.gap),
  case_free: true,
  unit_test: true,
  truth: None,
};

let check = (g: golden) =>
  Alcotest.test_case(
    g.name,
    `Quick,
    () => {
      let e = parse_exp(g.program);
      let sm = SliceMap.trace(base_ctx(), e);
      let probe =
        P.probe_of(
          Exp.rep_id(e),
          Syn,
          TypSlice.of_typ(TypGap.known(parse_typ(g.query))),
        );
      let p = prog_of(e, sm);
      let s = P.slice_at(p, Minimal(Min), probe);
      let got = show_exp_src(SliceReconstruct.reconstruct(s.omitted, e));
      if (!String.equal(squash(got), squash(g.slice))) {
        Alcotest.failf(
          "query %s on %s\n  expected %s\n  got      %s",
          g.query,
          g.program,
          g.slice,
          got,
        );
      };
    },
  );

let small_programs = [
  (
    "a type named only inside the expression",
    "let y : (String, Int) = (type A = Int in let x = (1 : A) in case ? | ? => ? | ? => (\"s\", x) end) in y",
  ),
  (
    "a family named only inside the expression",
    "let y : (String, [Int]) = (type L(A) = [A] in let x = ([1] : L(Int)) in case ? | ? => ? | ? => (\"s\", x) end) in y",
  ),
  (
    "a type named only inside the module",
    "module N : { let b : (String, Int) } = { type T = Int; let b = (let x = (1 : T) in case ? | ? => ? | ? => (\"s\", x) end) } in N.b",
  ),
  (
    "a label beside the same label in another item",
    "case ? | [(a=(x:[Bool]), b=0), (a=[y], b=3)] => y | ? => ? end",
  ),
  (
    "nested labels beside the same labels in another item",
    "case ? | [(a=(x:Bool), b=(c=?, d=2)), (a=y, b=(c=z, d=w))] => (y, z, w) | ? => ? end",
  ),
  ("a theorem around an expression", "theorem t = true in (1, \"s\")"),
];

let slow_programs = [
  (
    "an html value",
    "let greeting : Html(()) = Div([], [Text(\"hi\")]) in greeting",
  ),
];

let valid_everywhere = (~speed, (name, program)) =>
  Alcotest.test_case(
    name,
    speed,
    () => {
      let e = parse_exp(program);
      let p = prog_of(e, SliceMap.trace(base_ctx(), e));
      List.iter(P.checks(p), ~f=(c: P.check) =>
        List.iter(
          P.effort_modes,
          ~f=mode => {
            let s = P.slice_at(p, mode, c.probe);
            if (!JointMinimise.satisfied(p.sm, [c.probe], s.omitted)) {
              Alcotest.failf(
                "invalid slice for %s: %s",
                P.show_slice(c.probe.query),
                show_exp_src(SliceReconstruct.reconstruct(s.omitted, e)),
              );
            };
          },
        )
      );
    },
  );

let tests = (
  "Slicing.Unit",
  List.map(goldens, ~f=check)
  @ List.map(small_programs, ~f=valid_everywhere(~speed=`Quick))
  @ List.map(slow_programs, ~f=valid_everywhere(~speed=`Slow)),
);
