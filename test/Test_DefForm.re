/* Language.DefForm, the one classifier of definition forms, and the places
 * that have to agree with it: the piece-level Tile.ends_with_in and EditorUtil.append_exp (threads through any DefForm body). */
open Alcotest;
open Haz3lcore;
open Language;

let term_of_string = (program: string): Exp.t =>
  switch (Parser.to_zipper(~root=Exp, program)) {
  | Some(z) => MakeTerm.go(Zipper.unselect_and_zip(z)).term
  | None => fail("parse: " ++ program)
  };

/* The surface families of the definition forms, with a sample program for
   each. A new form ending in `in` makes the first
   test fail: add it here, and decide in DefForm.parts whether it is a
   definition form. */
let def_families: list((Form.family, string)) = [
  (Let, "let y = 1 in "),
  (Theorem, "theorem t = true in "),
  (TypeAlias, "type T = Int in "),
  (Use, "use Float in "),
  (ModuleExp, "module M = {let a = 1} in "),
  (FilterHide, "hide 1 in "),
  (FilterEval, "eval 1 in "),
  (FilterPause, "pause 1 in "),
  (FilterDebug, "debug 1 in "),
];

let is_def_header_family = (fam: Form.family): bool =>
  List.exists(Form.defs_of(fam), ~f=def =>
    switch (
      Piece.mk_tile(
        (Compound(fam), def.mold.out),
        List.map(def.mold.in_, ~f=_ => []),
      )
    ) {
    | Tile(t) => Tile.ends_with_in(t)
    | _ => fail("expected tile")
    }
  );

/* Appending a cell puts the next expression inside every continuation. */
let appends_next = ((family, header)) => {
  let next = term_of_string("42");
  let result =
    Web.EditorUtil.append_exp(
      ~modules=true,
      term_of_string(header ++ "1"),
      next,
    );
  switch (DefForm.body(result)) {
  | Some({ term: Seq(_, last), _ }) =>
    check(
      bool,
      Form.show_family(family),
      true,
      Id.equal(Exp.rep_id(next), Exp.rep_id(last)),
    )
  | _ => fail("missing appended cell under " ++ Form.show_family(family))
  };
};

/* A named header can supply a value pattern exactly when its definition
   is evaluated. Only evaluated headers get a definition probe. */
let check_header = ((family, header)) => {
  let e = term_of_string(header ++ "1");
  let label = Form.show_family(family);
  let named =
    List.mem(
      [Form.Let, Theorem, TypeAlias, ModuleExp],
      family,
      ~equal=Form.equal_family,
    );
  let evaluated =
    List.mem([Form.Let, ModuleExp], family, ~equal=Form.equal_family);
  check(
    bool,
    label ++ " binding",
    named,
    Option.is_some(DefForm.binding_ids(e)),
  );
  Option.iter(DefForm.binding(e), ~f=b =>
    check(
      bool,
      label ++ " value pattern",
      evaluated,
      Option.is_some(DefForm.value_pattern(b.binder)),
    )
  );
  let (info, _) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), e);
  check(
    bool,
    label ++ " multi-probe",
    evaluated,
    ProbePerform.is_definition_form(Exp.rep_id(e), info),
  );
};

let cross_check_tests = [
  test_case(
    "only value bindings have value patterns and definition probes", `Quick, () =>
    List.iter(def_families, ~f=check_header)
  ),
  test_case("each definition retains the appended cell", `Quick, () =>
    List.iter(def_families, ~f=appends_next)
  ),
  test_case(
    "Tile.ends_with_in selects exactly the definition-form families",
    `Quick,
    () =>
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
        Option.is_some(DefForm.parts(term_of_string(program ++ "1"))),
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
            ~modules=true,
            term_of_string(prelude),
            term_of_string(next),
          );
        check(
          bool,
          "result is still a definition form",
          true,
          Option.is_some(DefForm.parts(result)),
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
    test_case(
      "a module stays in the first cell when module scope is off",
      `Quick,
      () => {
        let first = term_of_string("module M = {} in 1");
        let next = term_of_string("42");
        switch (Web.EditorUtil.append_exp(first, next).term) {
        | Seq(left, right) =>
          check(bool, "first module intact", true, Exp.equal(first, left));
          check(bool, "next cell intact", true, Exp.equal(next, right));
        /* Only Seq places the next cell beside the intact module.
           Any other constructor fails this scope check. */
        | _ => fail("expected a sequence of the two cells")
        };
      },
    ),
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
      ~name="a theorem leaves the value namespace intact",
      "let t = 5 in theorem t = true in ?",
      "t + 1",
    ),
  ];
};

let tests = [
  ("DefForm.CrossCheck", cross_check_tests),
  ("DefForm.AppendExp", append_exp_tests),
];
