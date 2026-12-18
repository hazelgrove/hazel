/* Language.DefForm, the one classifier of definition forms, and the places
 * that have to agree with it: the piece-level Select.is_def_header (read off
 * the mold) and EditorUtil.append_exp (threads through any DefForm body). */
open Alcotest;
open Haz3lcore;
open Language;

let term_of_string = (program: string): Exp.t =>
  switch (Parser.to_zipper(~root=Exp, program)) {
  | Some(z) => MakeTerm.go(Zipper.unselect_and_zip(z)).term
  | None => fail("parse: " ++ program)
  };

/* The surface families of the definition forms, with a sample program for
   each. A new Exp- or Drv(Exp)-sorted `P.let_` prefix form makes the first
   test fail: add it here, and decide in DefForm.parts whether it is a
   definition form. */
let def_families: list((Form.family, string)) = [
  (Let, "let x = 1 in x"),
  (Theorem, "theorem t = true in 1"),
  (TypeAlias, "type T = Int in 1"),
  (Use, "use Float in 1"),
  (ModuleExp, "module M = {let a = 1} in 1"),
  (FilterHide, "hide 1 in 2"),
  (FilterEval, "eval 1 in 2"),
  (FilterPause, "pause 1 in 2"),
  (FilterDebug, "debug 1 in 2"),
];

let is_def_header_family = (fam: Form.family): bool =>
  List.exists(Form.rows_of(fam), ~f=((_, mold)) =>
    Select.is_def_header_mold(mold)
  );

let cross_check_tests = [
  test_case(
    "is_def_header selects exactly the definition-form families", `Quick, () =>
    check(
      list(string),
      "families",
      List.map(~f=((fam, _)) => Form.show_family(fam), def_families)
      |> List.sort(~compare=String.compare),
      Form.all_of_family
      |> List.filter(~f=is_def_header_family)
      |> List.map(~f=Form.show_family)
      |> List.sort(~compare=String.compare),
    )
  ),
  test_case("each definition-form family parses to a DefForm", `Quick, () =>
    List.iter(def_families, ~f=((fam, program)) =>
      check(
        bool,
        Form.show_family(fam),
        true,
        DefForm.is_def_form(term_of_string(program)),
      )
    )
  ),
];

/* A prelude ending in a definition form has the next part threaded into its
   body, so its bindings scope over that part; it used to be sequenced after
   a module (Seq), leaving the module out of scope. */
let append_exp_tests = {
  let appended_is_def = (~name, prelude, next) =>
    test_case(
      name,
      `Quick,
      () => {
        let result =
          Web.EditorUtil.append_exp(
            term_of_string(prelude),
            term_of_string(next),
          );
        check(
          bool,
          "result is still a definition form",
          true,
          DefForm.is_def_form(result),
        );
        /* and the next part is in scope: it type checks without errors */
        let (info_map, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), result);
        check(
          int,
          "terms in error",
          0,
          Id.Map.fold(info_map, ~init=0, ~f=(~key as _, ~data as info, n) =>
            Info.is_error(info) ? n + 1 : n
          ),
        );
      },
    );
  [
    appended_is_def(
      ~name="module prelude scopes over the next part",
      "module M = {let a = 1} in ?",
      "M.a",
    ),
    appended_is_def(
      ~name="let prelude scopes over the next part",
      "let a = 1 in ?",
      "a",
    ),
    appended_is_def(
      ~name="theorem prelude scopes over the next part",
      "theorem t = true in ?",
      "t",
    ),
  ];
};

let tests = [
  ("DefForm.CrossCheck", cross_check_tests),
  ("DefForm.AppendExp", append_exp_tests),
];
