open Alcotest;
open Language;
open Haz3lcore;
open Poly;

module Fixture = Test_StepperView.Fixture;
module Picker = Web.StepperPicker;
module Search = Web.StepSearch;

let first = Test_StepperView.first;
let body = Test_StepperView.body;
let written = Test_StepperView.written;

/* The goal of the theorem's first row, or of its first row inside the
 * first row's body. */
let goal = (~settings=Test_StepperView.settings, ~inside=false, src) => {
  let f = Fixture.mk(~settings, src);
  let row = first(f.rows);
  Fixture.goal(f, inside ? first(body(row)) : row);
};

/* `text` typed into the row's write box: elaborated in the goal's scope,
 * as the box does. */
let typed = (goal: Picker.Goal.t, text: string): Exp.t =>
  switch (Parser.to_zipper(~root=Exp, text)) {
  | Some(z) =>
    Web.CodeEditable.Model.mk(Editor.Model.mk(z, ~root=Exp))
    |> Web.StepperView.Update.calculate_box(
         ~settings=Test_StepperView.settings,
         goal,
       )
    |> Web.CodeEditable.Model.get_statics
    |> (statics => statics.elaborated)
  | None => Alcotest.fail("can't parse " ++ text)
  };

let no_algebra = (_, _) => false;

let search = (~algebra=no_algebra, goal, text) =>
  Search.run(
    ~continue_=() => true,
    ~algebra,
    goal,
    Search.start(goal, ~selected=None, ~wanted=typed(goal, text)),
  );

/* The steps found, each as written, or None if there are none. */
let found = (s: Search.t): option(list(string)) =>
  switch (s.status) {
  | Found(steps) => Some(List.map(~f=written, steps))
  | NotFound => None
  | Searching => Alcotest.fail("still searching")
  };

let steps = option(list(string));

let arithmetic = "theorem t = (1 + 1) * 2 == 4 proof ? in t";

let tests = (
  "StepSearch",
  [
    test_case(
      "writing out steps, a goal one step away is found and two steps away isn't",
      `Quick,
      () => {
        let src = "theorem t = 1 + 2 + 3 == 6 proof ? in t";
        let g = goal(~settings=Test_StepperView.Writing_out.write_out, src);
        check(
          steps,
          "one step",
          Some(["at 1 + 2 do step end"]),
          found(search(g, "3 + 3 == 6")),
        );
        check(steps, "two steps", None, found(search(g, "6 == 6")));
        check(
          steps,
          "two steps, not writing out",
          Some(["at 1 + 2 do step end", "at 3 + 3 do step end"]),
          found(search(goal(src), "6 == 6")),
        );
      },
    ),
    test_case(
      "a step on either operand is found",
      `Quick,
      () => {
        let g = goal("theorem t = (1 + 2) * (3 + 4) == 21 proof ? in t");
        check(
          steps,
          "left",
          Some(["at (1 + 2) do step end"]),
          found(search(g, "3 * (3 + 4) == 21")),
        );
        check(
          steps,
          "right",
          Some(["at (3 + 4) do step end"]),
          found(search(g, "(1 + 2) * 7 == 21")),
        );
      },
    ),
    test_case(
      "under `use Nat`, the box's text is read as the program's is",
      `Quick,
      () => {
        /* A `+` typed in the box is a Nat's, as the goal's is, so the goal
         * one step on is the goal typed. */
        let g =
          goal(
            "use Nat in theorem t = forall n: Nat -> n + (1 + 1) == n + 2 proof ? in 0",
          );
        check(
          steps,
          "a step",
          Some(["at (1 + 1) do step end"]),
          found(search(g, "n + 2 == n + 2")),
        );
      },
    ),
    test_case(
      "a refuted theorem isn't offered as a rule, an unfinished one is",
      `Quick,
      () => {
        let g =
          goal(
            "theorem refuted = 1 + 1 == 3 proof at 1 + 1 do step end; step in "
            ++ "theorem unfinished = 2 * 2 == 5 proof ? in "
            ++ "theorem t = (1 + 1) * (2 * 2) == 4 proof ? in t",
          );
        let names = List.map(~f=fst, Search.names(g));
        check(
          bool,
          "refuted named",
          false,
          List.mem(names, "refuted", ~equal=String.equal),
        );
        check(
          bool,
          "unfinished named",
          true,
          List.mem(names, "unfinished", ~equal=String.equal),
        );
        check(
          steps,
          "refuted used",
          None,
          found(search(g, "3 * (2 * 2) == 4")),
        );
        check(
          bool,
          "unfinished used",
          true,
          found(search(g, "(1 + 1) * 5 == 4")) != None,
        );
      },
    ),
    test_case("a typed negative number is the number a step gives", `Quick, () =>
      check(
        steps,
        "steps",
        Some(["at 0 - 5 do step end"]),
        found(
          search(
            goal("theorem t = 0 - 5 + 2 == 0 - 3 proof ? in t"),
            "-5 + 2 == 0 - 3",
          ),
        ),
      )
    ),
    test_case(
      "the steps found are written with their selectors generalized",
      `Quick,
      () => {
        let g = goal(arithmetic);
        switch (search(g, "4 == 4").status) {
        | Found(steps) =>
          check(
            list(string),
            "steps",
            ["at ($e + $e) do step end", "at $e * $e do step end"],
            List.map(~f=written, Search.generalized(g, steps)),
          )
        | Searching
        | NotFound => Alcotest.fail("no steps found")
        };
      },
    ),
    test_case(
      "at a hole with a step after it, a write keeps the hole unless that step still checks",
      `Quick,
      () => {
        /* `at 1 + 4 do step end`, written in the hole. */
        let step =
          Proof.fresh(
            Picker.Terms.focus(
              ~selector=Test_Evaluator_Prelude.parse_exp("1 + 4"),
              ~index=0,
              Proof.fresh(EvalStep),
            ),
          );
        let bridged = src => {
          let f = Fixture.mk(src);
          let row = first(f.rows);
          Search.Bridge.steps(
            ~algebra=no_algebra,
            ~proof=f.theorem.proof,
            Fixture.goal(f, row),
            row,
            [step],
          )
          |> List.map(~f=written);
        };
        check(
          list(string),
          "the step after still checks",
          ["at 1 + 4 do step end"],
          bridged("theorem t = 1 + 4 == 5 proof ?; step in t"),
        );
        check(
          list(string),
          "it doesn't, and nothing leads back",
          ["at 1 + 4 do step end", "?"],
          bridged(
            "theorem t = 1 + 4 == 5 proof ?; at 1 + 4 do step end in t",
          ),
        );
      },
    ),
    test_case(
      "at a hole, a write keeps the hole when any later step of its chain stops checking",
      `Quick,
      () => {
        let f =
          Fixture.mk(
            "theorem t = 1 + 4 == 5 && 2 + 3 == 5 proof ?; at 1 + 4 do step end; at 2 + 3 do step end in t",
          );
        let row = first(f.rows);
        let step =
          Proof.fresh(
            Picker.Terms.focus(
              ~selector=Test_Evaluator_Prelude.parse_exp("2 + 3"),
              ~index=0,
              Proof.fresh(EvalStep),
            ),
          );
        check(
          list(string),
          "the step after the next is left without its part",
          ["at 2 + 3 do step end", "?"],
          Search.Bridge.steps(
            ~algebra=no_algebra,
            ~proof=f.theorem.proof,
            Fixture.goal(f, row),
            row,
            [step],
          )
          |> List.map(~f=written),
        );
      },
    ),
    test_case("a part with a call is left to other steps", `Quick, () =>
      check(
        bool,
        "a part with a call isn't arithmetic",
        false,
        Search.arithmetic(Test_Evaluator_Prelude.parse_exp("0 + len(ys)")),
      )
    ),
    test_case(
      "one eval step reaches the typed goal, written where the checker takes it",
      `Quick,
      () => {
        let g = goal(arithmetic);
        check(
          steps,
          "steps",
          Some(["at (1 + 1) do step end"]),
          found(search(g, "2 * 2 == 4")),
        );
      },
    ),
    test_case(
      "the fewest steps reaching it, one row each",
      `Quick,
      () => {
        let g = goal(arithmetic);
        check(
          steps,
          "two",
          Some(["at (1 + 1) do step end", "at 2 * 2 do step end"]),
          found(search(g, "4 == 4")),
        );
        check(
          steps,
          "to true",
          Some(["at (1 + 1) do step end", "at 2 * 2 do step end", "step"]),
          found(search(g, "true")),
        );
      },
    ),
    test_case(
      "a goal no step reaches is not found, and the goal itself takes no steps",
      `Quick,
      () => {
        let g = goal(arithmetic);
        check(steps, "unreachable", None, found(search(g, "5 == 5")));
        check(
          steps,
          "itself",
          Some([]),
          found(search(g, "(1 + 1) * 2 == 4")),
        );
      },
    ),
    test_case(
      "a fact rewrites where it applies, in either direction",
      `Quick,
      () => {
        let g =
          goal(
            ~inside=true,
            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume h = x == 1 => ? in t",
          );
        check(
          steps,
          "forward",
          Some(["at x do rewrite h end end"]),
          found(search(g, "1 + 0 == 1")),
        );
        check(
          steps,
          "backward",
          Some(["at 1 do rewriteleft h end end"]),
          found(search(g, "x + 0 == x")),
        );
      },
    ),
    test_case(
      "a rule that only wraps a part, as `rewriteleft not_not` turns b into !(!b), isn't tried",
      `Quick,
      () =>
      check(
        steps,
        "steps",
        None,
        found(search(goal(arithmetic), "!(!((1 + 1) * 2 == 4))")),
      )
    ),
    test_case(
      "a theorem in scope rewrites to the typed goal, whose definitions inline with binders renamed",
      `Quick,
      () => {
        let f =
          Fixture.mk(
            "let rev = fun xs -> case xs | [] => [] | y :: ys => rev(ys) @ [y] end in theorem rev_app = forall (xs : [Int]) -> forall (ys : [Int]) -> rev(xs @ ys) == rev(ys) @ rev(xs) proof ? in theorem t = forall (xs : [Int]) -> forall (ys : [Int]) -> rev(xs @ ys) == rev(ys) @ rev(xs) proof ? in t",
          );
        check(
          steps,
          "steps",
          Some(["at rev(xs @ ys) do rewrite rev_app end end"]),
          found(
            search(
              Fixture.goal(f, first(f.rows)),
              "rev(ys) @ rev(xs) == rev(ys) @ rev(xs)",
            ),
          ),
        );
      },
    ),
    test_case(
      "reflexivity closes an equation of equals",
      `Quick,
      () => {
        let g =
          goal(
            "let f = fun x -> x in theorem t = forall (xs : [Int]) -> f(xs) == f(xs) proof ? in t",
          );
        check(
          steps,
          "steps",
          Some(["rewrite refl end"]),
          found(search(g, "true")),
        );
      },
    ),
    test_case(
      "an arithmetic part the algebra check equates is rewritten to what was typed",
      `Quick,
      () => {
        let g =
          goal("theorem t = forall (x : Int) -> x + x == 2 * x proof ? in t");
        let algebra = (a, b) =>
          Test_ProofMap.print_exp(a) == "x + x"
          && Test_ProofMap.print_exp(b) == "2 * x";
        check(
          steps,
          "steps",
          Some(["at x + x do algebra 2 * x end end"]),
          found(search(~algebra, g, "2 * x == 2 * x")),
        );
        check(
          steps,
          "not without it",
          None,
          found(search(g, "2 * x == 2 * x")),
        );
      },
    ),
    test_case(
      "with part of the goal selected, the step acts on that part, though it works on a smaller one",
      `Quick,
      () => {
        let g =
          goal(
            "theorem t = forall (x : Int) -> (x + 0) + (x + 0) == x + (x + 0) proof ? in t",
          );
        let algebra = (_, _) => true;
        check(
          steps,
          "nothing selected",
          Some(["at (x + 0) do algebra x end end"]),
          found(search(~algebra, g, "x + (x + 0) == x + (x + 0)")),
        );
        let left =
          switch (
            List.find(Occurrence.children(g.written), ~f=e =>
              Test_ProofMap.print_exp(e) == "(x + 0) + (x + 0)"
            )
          ) {
          | Some(left) => left
          | None => Alcotest.fail("no left side")
          };
        check(
          steps,
          "the left side selected",
          Some(["at (x + 0) + (x + 0) do algebra x + (x + 0) end end"]),
          found(
            Search.run(
              ~continue_=() => true,
              ~algebra,
              g,
              Search.start(
                g,
                ~selected=Some((Exp.rep_id(left), typed(g, "x + (x + 0)"))),
                ~wanted=typed(g, "x + (x + 0) == x + (x + 0)"),
              ),
            ),
          ),
        );
      },
    ),
    test_case(
      "arithmetic with a type ascription in it is still arithmetic the algebra check rewrites",
      `Quick,
      () => {
        /* Stepping a call leaves ascriptions on what it substitutes, as
         * `total((d + n, j))` gives `d + n + 10 * j:Int`, which prints
         * without them. */
        let g =
          goal(
            "theorem t = forall (d : Int) -> forall (j : Int) -> d + 10 * (j : Int) == 10 * j + d proof ? in t",
          );
        check(
          steps,
          "steps",
          Some(["at d + 10 * (j:Int) do algebra 10 * j + d end end"]),
          found(
            search(~algebra=(_, _) => true, g, "10 * j + d == 10 * j + d"),
          ),
        );
      },
    ),
    test_case(
      "Nat sums, products and powers are arithmetic the algebra check rewrites",
      `Quick,
      () => {
        let g =
          goal(
            "use Nat in theorem t = forall a: Nat -> forall s: Nat -> 2 * (a + s) == 2 * a + 2 * s proof ? in 0",
          );
        let algebra = (a, b) =>
          Test_ProofMap.print_exp(a) == "2 * (a + s)"
          && Test_ProofMap.print_exp(b) == "2 * a + 2 * s";
        check(
          steps,
          "steps",
          Some(["at 2 * (a + s) do algebra 2 * a + 2 * s end end"]),
          found(search(~algebra, g, "2 * a + 2 * s == 2 * a + 2 * s")),
        );
        let arithmetic = text =>
          Search.arithmetic(DHExp.strip_ascriptions(typed(g, text)));
        check(bool, "a power", true, arithmetic("(a + 1) ** 2"));
        /* Nat subtraction truncates and Nat division rounds down, which
         * the algebra check knows nothing of. */
        check(bool, "not a difference", false, arithmetic("a - s"));
        check(bool, "not a quotient", false, arithmetic("a / 2"));
      },
    ),
    test_case(
      "arithmetic with no variables the algebra check equates is rewritten, though no steps get there",
      `Quick,
      () => {
        let g = goal("theorem t = 1 + 2 + 3 + 4 == 10 proof ? in t");
        let algebra = (a, b) =>
          Test_ProofMap.print_exp(a) == "1 + 2 + 3"
          && Test_ProofMap.print_exp(b) == "1 + 5";
        check(
          steps,
          "algebra",
          Some(["at 1 + 2 + 3 do algebra 1 + 5 end end"]),
          found(search(~algebra, g, "1 + 5 + 4 == 10")),
        );
        check(
          steps,
          "steps alone don't",
          None,
          found(search(g, "1 + 5 + 4 == 10")),
        );
      },
    ),
    test_case(
      "where steps reach the typed goal as soon as algebra does, the steps are found",
      `Quick,
      () => {
        let g = goal("theorem t = 1 + 2 + 3 == 6 proof ? in t");
        check(
          steps,
          "step",
          Some(["at 1 + 2 do step end"]),
          found(search(~algebra=(_, _) => true, g, "3 + 3 == 6")),
        );
      },
    ),
    test_case(
      "`true` typed for an arithmetic equation is algebra of one side to the other, then reflexivity",
      `Quick,
      () => {
        let src = "theorem t = forall (a : Int) -> forall (b : Int) -> a + b == b + a proof ? in t";
        let algebra = (x, y) =>
          List.mem(
            ~equal=String.equal,
            ["a + b", "b + a"],
            Test_ProofMap.print_exp(x),
          )
          && List.mem(
               ~equal=String.equal,
               ["a + b", "b + a"],
               Test_ProofMap.print_exp(y),
             );
        check(
          steps,
          "two steps",
          Some(["at a + b do algebra b + a end end", "rewrite refl end"]),
          found(search(~algebra, goal(src), "true")),
        );
        check(
          steps,
          "not without the algebra check",
          None,
          found(search(goal(src), "true")),
        );
        /* Writing out steps, the box writes one step: `true` is two away,
         * and the equation with its sides the same is one. */
        let g = goal(~settings=Test_StepperView.Writing_out.write_out, src);
        check(
          steps,
          "writing out steps, not `true`",
          None,
          found(search(~algebra, g, "true")),
        );
        check(
          steps,
          "writing out steps, the sides made the same",
          Some(["at a + b do algebra b + a end end"]),
          found(search(~algebra, g, "b + a == b + a")),
        );
        /* With the whole equation selected, the first step acts inside
         * it, whichever setting. */
        let selected = (g: Picker.Goal.t, text) =>
          found(
            Search.run(
              ~continue_=() => true,
              ~algebra,
              g,
              Search.start(
                g,
                ~selected=Some((Exp.rep_id(g.written), typed(g, text))),
                ~wanted=typed(g, text),
              ),
            ),
          );
        check(
          steps,
          "the equation selected",
          Some(["at a + b do algebra b + a end end", "rewrite refl end"]),
          selected(goal(src), "true"),
        );
        check(
          steps,
          "the equation selected, writing out steps",
          Some(["at a + b do algebra b + a end end"]),
          selected(g, "b + a == b + a"),
        );
      },
    ),
    test_case(
      "typing into a row's box starts a search, its slices find the steps, and they are written one row each",
      `Quick,
      () => {
        /* The part that differs is a list, not arithmetic, so `algebra`
         * can't take it in one step. */
        let f =
          Fixture.mk("theorem t = [1 + 1, 2 * 3] == [2, 6] proof ? in t");
        let row = first(f.rows);
        let f =
          Fixture.act(
            f,
            (row.key, BoxEditor(Perform(Paste("[2, 6] == [2, 6]")))),
          );
        let box = (f: Fixture.t) =>
          switch (Fixture.local(f, row).box) {
          | Some(box) => box
          | None => Alcotest.fail("no box")
          };
        let rec slices = (n, f: Fixture.t) =>
          switch (box(f).search) {
          | Some({status: Searching, _}) when n < 100 =>
            slices(
              n + 1,
              Fixture.act(f, (row.key, SearchSlice(box(f).generation))),
            )
          | Some(search) => search
          | None => Alcotest.fail("no search started")
          };
        let search = slices(0, f);
        check(
          steps,
          "found",
          Some(["at 2 * 3 do step end", "at 1 + 1 do step end"]),
          found(search),
        );
        switch (search.status) {
        | Found(found) =>
          switch (Picker.write_steps(row, found)) {
          | Some(ProofPatch({replacement, _})) =>
            check(
              string,
              "in place of the hole",
              "at 2 * 3 do step end; at 1 + 1 do step end",
              written(replacement),
            )
          | _ => Alcotest.fail("not a proof patch")
          }
        | Searching
        | NotFound => ()
        };
      },
    ),
    test_case(
      "a rule named in full lists each of its uses, in each direction, with the goal it gives",
      `Quick,
      () => {
        let g =
          goal(
            ~inside=true,
            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume h = x == 1 => ? in t",
          );
        let suggestions =
          Search.Suggestions.run(
            ~continue_=() => true,
            g,
            Search.Suggestions.start(~rule=Some("h"), ~at=None),
          );
        check(
          list(pair(string, string)),
          "uses",
          [
            ("at x do rewrite h end end", "1 + 0 == 1"),
            ("at 1 do rewriteleft h end end", "x + 0 == x"),
          ],
          List.map(
            ~f=
              (use: Search.Suggestions.suggestion) =>
                (written(use.step), Test_ProofMap.print_exp(use.result)),
            suggestions.found,
          ),
        );
        check(
          bool,
          "listed",
          true,
          List.length(
            Search.items(g, ~typed_name=Some("h"), Some(suggestions)),
          )
          == 2,
        );
      },
    ),
    test_case(
      "typing the start of a name lists the names in scope it completes to",
      `Quick,
      () => {
        let g =
          goal(
            ~inside=true,
            "theorem t = forall x -> x == 1 ==> x + 0 == 1 proof assume hone = x == 1 => ? in t",
          );
        let completions = start =>
          Search.items(g, ~typed_name=Some(start), None)
          |> List.filter_map(~f=(item: Search.item) =>
               switch (item) {
               | Complete(name) => Some(name)
               | Use(_)
               | Reach(_) => None
               }
             );
        check(list(string), "ho", ["hone"], completions("ho"));
        check(
          list(string),
          "the axioms too",
          ["nonzero_of_neg", "nonzero_of_pos", "nonzero_mul", "not_not"],
          completions("no"),
        );
      },
    ),
    test_case(
      "with part of the goal selected, the box's text is that part's replacement, and the uses listed are inside it",
      `Quick,
      () => {
        let f = Fixture.mk("theorem t = 2 * (1 + 1) == 4 proof ? in t");
        let row = first(f.rows);
        let part =
          Test_StepperView.Picking.node(Fixture.goal(f, row), "(1 + 1)");
        let f =
          Fixture.act(
            f,
            (row.key, Goal(Select(Term(Id(Exp.rep_id(part), Right))))),
          );
        let f = Fixture.act(f, (row.key, BoxEditor(Perform(Paste("2")))));
        let box = (f: Fixture.t) =>
          switch (Fixture.local(f, row).box) {
          | Some(box) => box
          | None => Alcotest.fail("no box")
          };
        let rec slices = (n, f: Fixture.t) =>
          Web.StepperView.Model.running(box(f)) && n < 100
            ? slices(
                n + 1,
                Fixture.act(f, (row.key, SearchSlice(box(f).generation))),
              )
            : box(f);
        let box = slices(0, f);
        check(
          steps,
          "found",
          Some(["at (1 + 1) do step end"]),
          Option.bind(box.search, ~f=s => found(s)),
        );
        check(
          bool,
          "the uses are looked for inside the part",
          true,
          Option.bind(box.suggestions, ~f=(s: Search.Suggestions.t) => s.at)
          != None,
        );
      },
    ),
    test_case(
      "with a run selected, the steps found go in a focus on the run",
      `Quick,
      () => {
        let f = Fixture.mk("theorem t = 1 + 2 + 3 == 6 proof ? in t");
        let row = first(f.rows);
        let f = Test_StepperView.Runs.select(f, row, ~from="2", ~to_="3");
        let f = Fixture.act(f, (row.key, BoxEditor(Perform(Paste("5")))));
        let box = (f: Fixture.t) =>
          switch (Fixture.local(f, row).box) {
          | Some(box) => box
          | None => Alcotest.fail("no box")
          };
        let rec slices = (n, f: Fixture.t) =>
          Web.StepperView.Model.running(box(f)) && n < 100
            ? slices(
                n + 1,
                Fixture.act(f, (row.key, SearchSlice(box(f).generation))),
              )
            : box(f);
        check(
          steps,
          "found",
          Some(["at 2 + $e do step end"]),
          Option.bind(slices(0, f).search, ~f=s => found(s)),
        );
      },
    ),
    test_case(
      "run in slices, the search finds what it finds in one go",
      `Quick,
      () => {
        let g = goal(arithmetic);
        let wanted = typed(g, "true");
        /* One candidate per slice. */
        let rec slices = (n, s: Search.t) =>
          switch (s.status) {
          | Searching =>
            let budget = ref(1);
            slices(
              n + 1,
              Search.run(
                ~continue_=
                  () => {
                    budget := budget^ - 1;
                    budget^ >= 0;
                  },
                ~algebra=no_algebra,
                g,
                s,
              ),
            );
          | Found(_)
          | NotFound => (n, s)
          };
        let (n, s) = slices(0, Search.start(g, ~selected=None, ~wanted));
        check(bool, "several slices", true, n > 1);
        check(steps, "steps", found(search(g, "true")), found(s));
      },
    ),
    test_case(
      "typing stand completes to the rule closing !! goals",
      `Quick,
      () => {
        let g =
          goal("theorem t = forall (x : Int) -> !!(x + 1) proof ? in t");
        check(
          bool,
          "standard is offered",
          true,
          Search.items(g, ~typed_name=Some("stand"), None)
          |> List.exists(~f=(item: Search.item) =>
               switch (item) {
               | Complete(name) => String.equal(name, "standard")
               | Use(_)
               | Reach(_) => false
               }
             ),
        );
      },
    ),
    test_case(
      "typing nat_ completes to the Nat rules",
      `Quick,
      () => {
        let g =
          goal(
            "use Nat in theorem t = forall (m : Nat) -> (m + 1 == 0) == false proof ? in t",
          );
        check(
          list(string),
          "completions",
          [
            "nat_mod_standard",
            "nat_div_standard",
            "nat_add_sub",
            "nat_succ_ne_zero",
          ],
          Search.items(g, ~typed_name=Some("nat_"), None)
          |> List.filter_map(~f=(item: Search.item) =>
               switch (item) {
               | Complete(name) => Some(name)
               | Use(_)
               | Reach(_) => None
               }
             ),
        );
      },
    ),
    test_case(
      "a call β unfolds at an unfinished argument is found for its result",
      `Quick,
      () => {
        let g =
          goal(
            Test_FullBeta.crops
            ++ {|let harvest = fun (cs: [Crop]) -> case cs | [] => [] | c :: t => grow(c) :: harvest(t) end in
theorem t = forall us: [Crop] -> size(Seed :: harvest(us)) == 1 + size(harvest(us)) proof ? in t|},
          );
        check(
          steps,
          "steps",
          Some(["at size(Seed:: harvest(us)) do step end"]),
          found(search(g, "1 + size(harvest(us)) == 1 + size(harvest(us))")),
        );
      },
    ),
    test_case(
      "the algebra check that the stepper asks Z3",
      `Quick,
      () => {
        let g =
          goal("theorem t = forall (x : Int) -> x + x == 2 * x proof ? in t");
        let equal = (a, b) =>
          Web.RewriteChecker.check_rewrite(typed(g, a), typed(g, b));
        check(
          bool,
          "a polynomial identity",
          true,
          equal("x * (x + 1)", "x * x + x"),
        );
        check(bool, "unequal polynomials", false, equal("x + 1", "x"));
        check(
          bool,
          "where the divisor is nonzero",
          true,
          equal("x / x", "1"),
        );
        check(
          steps,
          "its step is found",
          Some(["at x + x do algebra 2 * x end end"]),
          found(
            search(
              ~algebra=Web.RewriteChecker.check_rewrite,
              g,
              "2 * x == 2 * x",
            ),
          ),
        );
      },
    ),
  ],
);
