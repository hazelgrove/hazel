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
    },
  ),
];

let sizes = [100, 400, 1600];

let growth = ({ program, at, needle, repl, analyzed }, ()) => {
  let work =
    List.map(
      sizes,
      ~f=n => {
        let seg = CorpusUtil.seg_of(program(n));
        let before = DefStatics.calc(~settings, MakeTerm.Incr.term_of(seg));
        let (edited, changed) =
          CorpusUtil.edit_token(~at, ~needle, ~repl, seg);
        check(bool, "edited", true, changed);
        let term = MakeTerm.Incr.term_of(edited);
        Util.Work.steps := 0;
        let t0 = Stdlib.Sys.time();
        ignore(DefStatics.calc(~settings, ~prev=before, term));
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
