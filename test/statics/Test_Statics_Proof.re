open Alcotest;
open Test_Statics_Prelude;
open Language;

/* Helpers to check that the statics result for a given program
   contains a mark matching a supplied predicate, or that it contains
   no errors of interest. */
let has_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
  Id.Map.exists(map, ~f=(info: Info.t) =>
    List.exists(~f=pred, Info.marks_of(info))
  );

let no_mark = (pred: Mark.t => bool, map: Statics.Map.t): bool =>
  !has_mark(pred, map);

let expects_mark = (name: string, source: string, pred: Mark.t => bool) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      let s = statics(exp);
      Alcotest.check(bool, name, true, has_mark(pred, s));
    },
  );

let expects_no_mark = (name: string, source: string, pred: Mark.t => bool) =>
  test_case(
    name,
    `Quick,
    () => {
      let exp = parse_exp(source);
      let s = statics(exp);
      Alcotest.check(bool, name, true, no_mark(pred, s));
    },
  );

let is_free_var =
  fun
  | Mark.Free(_) => true
  | _ => false;

let tests = (
  "Statics.Proof",
  [
    /* --- Proofs are not values --------------------------------------- */
    /* (a) A theorem name is not a value, so naming it in expression
       position is a free variable. */
    expects_mark(
      "a theorem name in expression position is free",
      {|theorem t = true in t|},
      is_free_var,
    ),
    /* (b) ...so a `let` and a `theorem` of the same name don't collide:
       `t` in the body is the value 5, not the theorem. */
    expects_no_mark(
      "let-bound name and theorem name do not collide",
      {|let t = 5 in theorem t = true in t|},
      is_free_var,
    ),
    test_case("what is no name has one error, a hole has none", `Quick, () =>
      List.iter(
        ~f=
          ((name, expected)) => {
            let source = "theorem " ++ name ++ " = true in 1 + 1";
            check(
              list(string),
              source,
              expected,
              Id.Map.data(statics(parse_exp(source)))
              |> List.filter_map(~f=(info: Info.t) =>
                   switch (info) {
                   | InfoHyp({ marks: [_, ..._] as marks, _ }) =>
                     Some(Haz3lcore.ErrorPrint.string_of_marks(info, marks))
                   /* Only the error on the name is sought. */
                   | _ => None
                   }
                 )
              |> List.dedup_and_sort(~compare=String.compare),
            );
          },
        [
          ("3", ["Not a valid theorem name"]),
          ("Foo", ["Not a valid theorem name"]),
          ("(a, b)", ["Not a valid theorem name"]),
          ("(t)", ["Not a valid theorem name"]),
          ("t : Int", ["Not a valid theorem name"]),
          ("_", ["Not a valid theorem name"]),
          ("t", []),
          ("?", []),
          ("(?)", []),
        ],
      )
    ),
    test_case(
      "an invalid name is marked",
      `Quick,
      () => {
        let name = Hyp.fresh(Invalid("1x"));
        module E = IdTagged.FreshGrammar.Exp;
        let e = Exp.fresh(Theorem(name, E.bool(true), E.int(0)));
        check(
          list(bool),
          "marks",
          [true],
          Statics.Map.lookup(Hyp.rep_id(name), statics(e))
          |> Option.value_exn
          |> Info.marks_of
          |> List.map(
               ~f=
                 fun
                 | Mark.BadToken("1x") => true
                 | _ => false,
             ),
        );
      },
    ),
    test_case(
      "the variables in a malformed name are free in the theorem", `Quick, () =>
      List.iter(
        [
          ("theorem (t : (fun y -> x, 1)) = true in 0", ["x"]),
          ("fun x -> theorem (t : (fun y -> x, 1)) = true in 0", []),
          ("theorem (t : M.T) = true in 0", ["M"]),
          ("module M = {type T=Int} in theorem (t : M.T) = true in 0", []),
          ("theorem (t : {module M : {}; let x : M.T}) = true in 0", []),
          ("theorem t = t in t", ["t"]),
          ("module m = { type f = Int } in import m.(f) in f", ["f"]),
          (
            "{ module m = { type f = Int }; import m.(f); let g = f }",
            ["f"],
          ),
        ],
        ~f=((source, free)) =>
        check(list(string), source, free, Exp.free_vars(parse_exp(source)))
      )
    ),
  ],
);
