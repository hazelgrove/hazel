open Alcotest;
open Haz3lcore;
open Language;

/* What one key's edit costs grows with the program as the number of its items,
   not as the square: counted in what is walked of the bindings in scope and of
   the uses below (Work), which is the same on every machine */

let settings = CoreSettings.on;

let lines = (n, line: int => string, last): string =>
  String.concat(~sep="\n", List.init(n, ~f=line) @ [last]);

type edit = {
  program: int => string,
  at: [
    | `All
    | `First
    | `Last
  ],
  needle: string,
  repl: string,
  /* items checked again, whatever the size */
  analyzed: int,
  /* with a probe on every part of the program */
  probed: bool,
};

let edits = [
  (
    "another type for the first definition, over uses of builtins",
    {
      program: n =>
        lines(
          n,
          i =>
            i == 0
              ? "let x0 = 0 in"
              : Printf.sprintf("let x%d = abs_int(%d) in", i, i),
          "0",
        ),
      at: `First,
      needle: "0",
      repl: "true",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another type for a member of the first module",
    {
      program: n =>
        lines(
          n,
          i =>
            Printf.sprintf(
              "module M%d = { type T = Int; let v : T = 0; let n = 7 } in",
              i,
            ),
          "0",
        ),
      at: `First,
      needle: "7",
      repl: "true",
      analyzed: 2,
      probed: false,
    },
  ),
  (
    "another value at the end, over definitions used halfway down",
    {
      program: n =>
        lines(
          n,
          i =>
            i < n / 2
              ? Printf.sprintf("let x%d = %d in", i, i)
              : Printf.sprintf("let x%d = x%d + 1 in", i, i - n / 2),
          "0",
        ),
      at: `Last,
      needle: "1",
      repl: "2",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value at the end, of a type with a name",
    {
      program: n =>
        lines(
          n,
          i =>
            i == 0
              ? "type T = Int in" : Printf.sprintf("let x%d = %d in", i, i),
          "(7 : T)",
        ),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value for the last member of a module",
    {
      program: n =>
        "module M = {\n"
        ++ lines(
             n,
             i =>
               i < n / 2
                 ? Printf.sprintf("let x%d = %d;", i, i)
                 : Printf.sprintf("let x%d = x%d + 1;", i, i - n / 2),
             "let y = 7 } in 0",
           ),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 2,
      probed: false,
    },
  ),
  (
    "another type for the first member of a module",
    {
      program: n =>
        "module M = {\n"
        ++ lines(
             n,
             i =>
               i == 0
                 ? "let x0 = 7;" : Printf.sprintf("let x%d = %d;", i, i + 7),
             "let y = 0 } in 0",
           ),
      at: `First,
      needle: "7",
      repl: "true",
      analyzed: 2,
      probed: false,
    },
  ),
  (
    "another value at the end, over one name bound again and again",
    {
      program: n =>
        lines(n, i => i == 0 ? "let x = 0 in" : "let x = x in", "7"),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value at the end, of the last of many types with names",
    {
      program: n =>
        lines(
          n,
          i => Printf.sprintf("type T%d = (Int, Bool) in", i),
          Printf.sprintf("((7, true) : T%d)", n - 1),
        ),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another type at the end, below many types with names",
    {
      program: n =>
        lines(n, i => Printf.sprintf("type T%d = (Int, Bool) in", i), "7"),
      at: `Last,
      needle: "7",
      repl: "true",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value at the end, of a type whose name none above can read",
    {
      program: n =>
        lines(
          n,
          i =>
            i == 0
              ? "type B = Int in"
              : Printf.sprintf("type T%d = (B, Bool) in", i),
          Printf.sprintf("((7, true) : T%d)", n - 1),
        ),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value at the end, of a type whose name is bound again",
    {
      program: n =>
        "type B = Int in let b : B = 0 in type B = Bool in\n"
        ++ lines(
             n,
             i => Printf.sprintf("type T%d = (B, Bool) in", i),
             "(7, b)",
           ),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: false,
    },
  ),
  (
    "another value at the end, with a probe everywhere",
    {
      program: n =>
        lines(n, i => Printf.sprintf("let x%d = %d in", i, i), "7"),
      at: `Last,
      needle: "7",
      repl: "8",
      analyzed: 1,
      probed: true,
    },
  ),
];

let sizes = [100, 400, 1600];

let growth = ({ program, at, needle, repl, analyzed, probed }, ()) => {
  let work =
    List.map(
      sizes,
      ~f=n => {
        let seg = CorpusUtil.seg_of(program(n));
        let whole = MakeTerm.Incr.term_of(seg);
        let probe_ids =
          probed
            ? Id.Map.map(DefStatics.calc(~settings, whole).merged, ~f=_ =>
                ()
              )
            : Id.Map.empty;
        let before = DefStatics.calc(~settings, ~probe_ids, whole);
        let (edited, changed) =
          CorpusUtil.edit_token(~at, ~needle, ~repl, seg);
        check(bool, "edited", true, changed);
        let term = MakeTerm.Incr.term_of(edited);
        Util.Work.steps := 0;
        let t0 = Stdlib.Sys.time();
        ignore(DefStatics.calc(~settings, ~prev=before, ~probe_ids, term));
        let ms = (Stdlib.Sys.time() -. t0) *. 1000.;
        let steps = Util.Work.steps^;
        Printf.printf(
          "%d items: %d checked, %d summed, %d steps, %.1f ms\n",
          n,
          DefStatics.last_analyzed^,
          DefStatics.summed^,
          steps,
          ms,
        );
        check(int, "items checked", analyzed, DefStatics.last_analyzed^);
        steps;
      },
    );
  let rec each =
    fun
    | [small, large, ...more] => {
        check(
          bool,
          Printf.sprintf("%d steps, then %d: as the items", small, large),
          true,
          large <= 5 * small,
        );
        each([large, ...more]);
      }
    | [_]
    | [] => ();
  each(work);
};

let tests = (
  "DefStaticsGrowth",
  List.map(edits, ~f=((what, edit)) =>
    test_case(what, `Quick, growth(edit))
  ),
);
