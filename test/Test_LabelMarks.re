/* Where the error on a tuple's label is marked. An error whose cause is the
   label itself is one mark, on the label: the problems panel lists it once,
   jumping to the next problem goes there, and the inspector explains it there.
   The editor draws it on the label alone for an entry, and around `.label` as
   one postfix operator for a projection. */

open Alcotest;
open Language;
module H = Virtual_dom_test_helpers.Node_helpers;

/* A program with each place an error is drawn written between ⟦ and ⟧: the
   program, and those places as columns of its one line, in order. */
let parse_places = (written: string): (string, list((int, int))) => {
  let split = (~on, s) => Util.StringUtil.plain_split(s, on);
  /* A fold is drawn as one column. */
  let width = text =>
    String.is_prefix(text, ~prefix="^^fold(")
      ? 1 : Util.Unicode.length(text);
  switch (split(~on="⟦", written)) {
  | [] => (written, [])
  | [before, ...rest] =>
    let (program, places) =
      List.fold(rest, ~init=(before, []), ~f=((program, places), part) =>
        switch (split(~on="⟧", part)) {
        | [place, after] =>
          let start = width(program);
          (
            program ++ place ++ after,
            [(start, start + width(place)), ...places],
          );
        | _ => failf("unbalanced places in %s", written)
        }
      );
    (program, List.rev(places));
  };
};

/* The columns of the shards the editor draws the marks on [ids] at, in order */
let drawn_at =
    (editor: Haz3lcore.Editor.Model.t, ~info_map, ids): list((int, int)) => {
  let { measured, term_data, terms, _ }: Haz3lcore.CachedSyntax.t =
    editor.syntax;
  Haz3lcore.ErrorSites.drawn(~info_map, ~measured, ids)
  |> List.concat_map(~f=id =>
       switch (Haz3lcore.TermData.root_tile(id, term_data)) {
       | Some(tile) =>
         Web.Arms.tiles_data(~term_data, ~terms, ~measured, tile)
         |> List.concat_map(~f=((_, _, shards)) =>
              List.map(
                shards,
                ~f=((_, { origin, last }: Haz3lcore.Measured.measurement)) =>
                (origin.col, last.col)
              )
            )
       | None =>
         switch (Haz3lcore.Measured.find_opt_by_id(id, measured)) {
         | Some({ origin, last }) => [(origin.col, last.col)]
         | None => fail("a mark is drawn where nothing is measured")
         }
       }
     )
  |> List.sort(~compare=((a, _), (b, _)) => Int.compare(a, b));
};

let message = (info: Info.t): string =>
  Haz3lcore.ErrorPrint.string_of_marks(info, Info.marks_of(info));

/* The ids of the `=` tiles in a tuple or tuple type */
let eq_ids = (info: Info.t): list(Id.t) =>
  switch (info) {
  | InfoExp({ user_term: { term: Tuple(entries), _ }, _ }) =>
    TupleEntry.eq_ids(entries)
  | InfoPat({ user_term: { term: Tuple(entries), _ }, _ }) =>
    TupleEntry.eq_ids(entries)
  | InfoTyp({ user_term: { term: Prod(entries), _ }, _ }) =>
    TupleEntry.eq_ids(entries)
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoDrv(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };

/* Where jumping from problem to problem stops, going round once from the start
   of the program: the id of what the inspector shows each time */
let stops = (editor: Haz3lcore.Editor.Model.t): list(Id.t) => {
  let next = Haz3lcore.Action.Move(Goal(NextProblem(Right)));
  let info_map = Test_ProblemCollection.statics_of_editor(editor).info_map;
  let start =
    Test_Editing.perform(
      editor.state.zipper,
      [Haz3lcore.Action.Move(Start)],
    );
  let rec go = (z, seen) => {
    let z = Test_Editing.perform(z, [next]);
    let ci = Haz3lcore.Indicated.presented_ci(z, info_map);
    switch (Option.map(ci, ~f=Info.id_of)) {
    | Some(id) when !List.mem(seen, id, ~equal=Id.equal) =>
      go(z, [id, ...seen])
    | Some(_)
    | None => List.rev(seen)
    };
  };
  go(start, []);
};

/* [written] has an error at each place that it says, all with this message. */
let marked = (name: string, written: string, expected: string) =>
  test_case(
    name,
    `Quick,
    () => {
      let (program, places) = parse_places(written);
      let editor = Test_ProblemCollection.editor_of_src(program);
      let statics = Test_ProblemCollection.statics_of_editor(editor);
      let info_map = statics.info_map;
      let errors =
        List.filter_map(statics.error_ids, ~f=id =>
          Statics.Map.lookup(id, info_map)
        );
      check(
        list(string),
        "messages",
        List.map(places, ~f=_ => expected),
        List.map(errors, ~f=message),
      );
      check(
        list(pair(int, int)),
        "drawn at",
        places,
        drawn_at(editor, ~info_map, statics.error_ids),
      );
      let (_, problems) = Test_ProblemCollection.from_string_exn(program);
      check(
        int,
        "errors the problems panel lists",
        List.length(places),
        List.count(problems, ~f=(p: Haz3lcore.ProblemCollection.problem) =>
          switch (p.category) {
          | Syntax
          | Static => true
          | Hole
          | Warning
          | Projector => false
          }
        ),
      );
      let shown_at =
        List.filter_map(
          statics.error_ids,
          ~f=
            Haz3lcore.ErrorSites.located(
              ~info_map,
              ~measured=editor.syntax.measured,
            ),
        );
      check(
        int,
        "stops at the errors when jumping to the next problem",
        List.length(places),
        List.count(stops(editor), ~f=stop =>
          List.mem(shown_at, stop, ~equal=Id.equal)
        ),
      );
      check(
        int,
        "`=` tiles with an error",
        0,
        Id.Map.data(info_map)
        |> List.concat_map(~f=eq_ids)
        |> List.count(~f=eq =>
             Option.exists(
               Statics.Map.lookup(eq, info_map),
               ~f=Info.is_error,
             )
           ),
      );
      /* The message says what the label should have been. */
      List.iter(errors, ~f=info =>
        switch (info) {
        | InfoLabel(label) =>
          let shown =
            Web.CursorInspector.label_info_view(
              ~globals=
                Web.Globals.Model.init(~settings=Web.Settings.Model.init, ()),
              label,
            )
            |> H.unsafe_convert_exn
            |> H.inner_text;
          List.iter(label.marks, ~f=mark =>
            switch (mark) {
            | InvalidLabel(_, labels)
            | LabelNotFound(_, labels) =>
              check(
                bool,
                "the inspector shows the expected labels in: " ++ shown,
                true,
                List.for_all(labels, ~f=label =>
                  String.is_substring(shown, ~substring=label)
                ),
              )
            /* no labels to show */
            | _ => ()
            }
          );
        | InfoExp(_)
        | InfoPat(_)
        | InfoTyp(_)
        | InfoDrv(_)
        | InfoTPat(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoHyp(_)
        | InfoMPat(_)
        | Secondary(_) => ()
        }
      );
    },
  );

/* [program] has no error. */
let unmarked = (name: string, program: string) =>
  test_case(name, `Quick, () =>
    check(
      list(string),
      "messages",
      [],
      Test_Statics_Prelude.(messages(statics(parse_exp(program)))),
    )
  );

let none_expected = "Unexpected label a; no labels were expected";

let tests = [
  (
    "Label Marks: Expressions",
    [
      /* 2782/F86: an entry of type A has no label, whatever A stands for */
      marked(
        "A label on an entry whose type was a variable",
        "let f = typfun A -> fun (x : (A, Int)) -> x in f@<?>((⟦a⟧=1, 2))",
        none_expected,
      ),
      marked(
        "a label where none is expected",
        "let p : (Int, Int) = (⟦a⟧=1, 2) in p",
        none_expected,
      ),
      marked(
        "a label that is not among the expected ones",
        "let p : (b=Int, Int) = (b=1, ⟦a⟧=2) in p",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "the label of a single entry where no tuple is expected",
        "let p : Int = (⟦a⟧=1) in p",
        none_expected,
      ),
      marked(
        "the label of a single entry where another is expected",
        "let p : (b=Int) = (⟦a⟧=1) in p",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "a call's label where none is expected",
        "let f = fun (x : Int, y : Int) -> x + y in f(⟦a⟧=1, 2)",
        none_expected,
      ),
      marked(
        "a call's only label where none is expected",
        "let f = fun (x : Int) -> x in f(⟦a⟧=1)",
        none_expected,
      ),
      marked(
        "a partial application's label",
        "let f = fun (a=x : Int, b=y : Int) -> x in f(⟦c⟧=_, b=2)",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a label in the rest of a partial application's arguments",
        "let f = fun (a=x : Int, b=y : Int, z : Int) -> x in f(_, 2, _)(1, ⟦b⟧=3)",
        "Unexpected label b; expecting label a",
      ),
      marked(
        "a partial application's only label",
        "let f = fun (x : Int) -> x in f(⟦a⟧=_)",
        none_expected,
      ),
      marked(
        "a repeated label, at each of its entries",
        "(⟦a⟧=1, b=2, ⟦a⟧=3)",
        "Duplicate label",
      ),
      marked(
        "a token that is no label",
        "(⟦1⟧=1, b=2)",
        "\"1\" isn't a valid token",
      ),
      marked(
        "a token that is no label, on a single entry",
        "let p : Int = (⟦1⟧=1) in p",
        "\"1\" isn't a valid token",
      ),
      marked("a term that is no label", "(1 ⟦+⟧ 2=1, b=2)", "Invalid label"),
      marked(
        "a label a projection does not find",
        "let t = (a=1, b=2) in t⟦.c⟧",
        "Label c not found; the tuple's labels are a, b",
      ),
      marked(
        "a label a module projection does not find",
        "module M = { let x = 1 } in M⟦.y⟧",
        "Module has no member y; its members are x",
      ),
      marked(
        "a label a chained projection does not find",
        "let t = (a=(b=1)) in t.a⟦.c⟧",
        "Label c not found; the tuple's labels are b",
      ),
      marked(
        "a label a projection from a list does not find",
        "let t = [(a=1, b=2)] in t⟦.c⟧",
        "Label c not found; the tuple's labels are a, b",
      ),
      marked(
        "a token that is no label in a projection",
        "let t = (a=1, b=2) in t⟦.1⟧",
        "\"1\" isn't a valid token",
      ),
      marked(
        "a projection of no label",
        "let t = (a=1, b=2) in t⟦._⟧",
        "Invalid label",
      ),
      marked(
        "a label project_labels does not find",
        "project_labels((a=1, b=2), ⟦`c`⟧)",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a label select_labels does not find",
        "select_labels((a=1, b=2), ⟦`c`⟧)",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a label select_labels repeats",
        "select_labels((a=1, b=2), ⟦`a`⟧, ⟦`a`⟧)",
        "Duplicate label",
      ),
      marked(
        "a label omit_labels does not find",
        "omit_labels((a=1, b=2), ⟦`c`⟧)",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a label group_by_label does not find",
        {|group_by_label([(a="x", b=2)], ⟦`c`⟧)|},
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a value where a label builtin takes a label",
        "project_labels((a=1, b=2), ⟦3⟧)",
        "Invalid label",
      ),
      marked(
        "a label on a label builtin's argument",
        "project_labels(⟦a⟧=(a=1, b=2), `a`)",
        none_expected,
      ),
      marked(
        "a label in a fold, at the fold",
        "let p : (Int, Int) = ⟦^^fold((a=1, 2))⟧ in p",
        none_expected,
      ),
      marked(
        "a label beside a fold",
        "let p : (Int, Int) = (⟦a⟧=^^fold(1), 2) in p",
        none_expected,
      ),
    ],
  ),
  (
    "Label Marks: Patterns",
    [
      marked(
        "a label where none is expected",
        "let (⟦a⟧=x, y) : (Int, Int) = (1, 2) in x + y",
        none_expected,
      ),
      marked(
        "a label beside a variable that is not used",
        "let (⟦a⟧=x, y) : (Int, Int) = (1, 2) in y",
        none_expected,
      ),
      marked(
        "a label that is not among the expected ones",
        "let (b=x, ⟦a⟧=y) : (b=Int, Int) = (b=1, 2) in x + y",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "the label of a single entry where no tuple is expected",
        "let (⟦a⟧=x) : Int = 1 in x",
        none_expected,
      ),
      marked(
        "the label of a single entry where another is expected",
        "let (⟦a⟧=x) : (b=Int) = (b=1) in x",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "a function's label where none is expected",
        "let f : (Int, Int) -> Int = fun (⟦a⟧=x, y) -> x + y in f",
        none_expected,
      ),
      marked(
        "a case's label where none is expected",
        "case (1, 2) | (⟦a⟧=x, y) => x + y end",
        none_expected,
      ),
      marked(
        "a fix's label where none is expected",
        "let p : (Int, Int) = fix (⟦a⟧=x, y) -> (1, 2) in p",
        none_expected,
      ),
      marked(
        "a repeated label, at each of its entries",
        "fun (⟦a⟧=x, ⟦a⟧=y) -> 1",
        "Duplicate label",
      ),
      marked(
        "a token that is no label",
        "fun (⟦1⟧=x, y) -> 1",
        "\"1\" isn't a valid token",
      ),
      marked(
        "a term that is no label",
        "fun (x⟦::⟧z=u, y) -> 1",
        "Invalid label",
      ),
    ],
  ),
  (
    "Label Marks: Types",
    [
      marked(
        "a label where none is expected",
        "let p : (Int, Int) = (? : (⟦a⟧=Int, Int)) in p",
        none_expected,
      ),
      marked(
        "a label that is not among the expected ones",
        "let p : (b=Int, Int) = (? : (b=Int, ⟦a⟧=Int)) in p",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "the label of a single entry where no tuple is expected",
        "let p : Int = (? : (⟦a⟧=Int)) in p",
        none_expected,
      ),
      marked(
        "the label of a single entry where another is expected",
        "let p : (b=Int) = (? : (⟦a⟧=Int)) in p",
        "Unexpected label a; expecting label b",
      ),
      marked(
        "a label in a pattern's type",
        "let (p : (⟦a⟧=Int, Int)) : (Int, Int) = (1, 2) in p",
        none_expected,
      ),
      marked(
        "a label within a list type",
        "let p : [(Int, Int)] = (? : [(⟦a⟧=Int, Int)]) in p",
        none_expected,
      ),
      marked(
        "a label within an arrow type",
        "let f : (Int, Int) -> Int = (? : (⟦a⟧=Int, Int) -> Int) in f",
        none_expected,
      ),
      marked(
        "a repeated label, at each of its entries",
        "let p : (⟦a⟧=Int, ⟦a⟧=Int) = ? in p",
        "Duplicate label",
      ),
      marked(
        "a repeated label where another is expected",
        "let p : (a=Int, b=Int) = (? : (⟦a⟧=Int, ⟦a⟧=Int)) in p",
        "Duplicate label",
      ),
      marked(
        "a token that is no label",
        "let p : (⟦1⟧=Int, b=Int) = ? in p",
        "\"1\" isn't a valid token",
      ),
      marked(
        "a term that is no label",
        "let p : (Int ⟦->⟧ Int=Int, b=Int) = ? in p",
        "Invalid label",
      ),
      marked(
        "a label a projection does not find",
        "type T = (a=Int, b=Int) in let x : T⟦..c⟧ = ? in x",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a type member at the end of a module path",
        "module M = { type T = Int } in let x : M⟦.U⟧ = ? in x",
        "Module has no type member U; its type members are T",
      ),
      marked(
        "a submodule within a type path",
        "module M = { type T = Int } in let x : M⟦.B⟧.T = ? in x",
        "Module has no sub-module B",
      ),
      marked(
        "a label selected from the type at a module path",
        "module M = { type T = (a=Int, b=Int) } in let x : M.T⟦..c⟧ = ? in x",
        "Unexpected label c; expecting labels a, b",
      ),
      marked(
        "a type member selected from a signature",
        "type S = { type T = Int } in let x : S⟦..U⟧ = ? in x",
        "Module has no type member U; its type members are T",
      ),
      marked(
        "a token that is no label in a projection",
        "type T = (a=Int, b=Int) in let x : T⟦..1⟧ = ? in x",
        "\"1\" isn't a valid token",
      ),
      marked(
        "a projection of no label",
        "type T = (a=Int, b=Int) in let x : T⟦.._⟧ = ? in x",
        "Invalid label",
      ),
      marked(
        "a label in a fold, at the fold",
        "let p : (Int, Int) = (? : ⟦^^fold((a=Int, Int))⟧) in p",
        none_expected,
      ),
    ],
  ),
  (
    "Label Marks: Beside Other Errors",
    [
      marked(
        "a value's error is on the value",
        {|let p : (a=Int, b=Int) = (a=⟦"s"⟧, b=2) in p|},
        "Expecting type Int but got inconsistent type String",
      ),
      marked(
        "a labeled entry's value in a pattern",
        {|case (a=1, b=2) | (a=⟦"s"⟧, b=y) => y | _ => 0 end|},
        "Expecting type Int but got inconsistent type String",
      ),
      marked(
        "a labeled entry's value in a type",
        "let p : (a=Int, b=Int) = (? : (a=⟦String⟧, b=Int)) in p",
        "Expecting type Int but got inconsistent type String",
      ),
      /* It has no label written where it is used, so all of it is marked. */
      marked(
        "a variable whose tuple has another label",
        "let t = (a=1) in let p : (b=Int) = ⟦t⟧ in p",
        "Missing label b; expecting label b",
      ),
      marked(
        "an inconsistent expression lifted into a singleton label",
        "let x : (a=Int) = ⟦true⟧ in x",
        "Expecting type Int but got inconsistent type Bool",
      ),
      marked(
        "an undefined constructor lifted into a singleton label",
        "let x : (a=Int) = ⟦Foo⟧ in x",
        "Constructor is not defined",
      ),
      marked(
        "an inconsistent argument lifted into a parameterized singleton label",
        "let x : Option(a=Int) = Some(⟦true⟧) in x",
        "Expecting type Int but got inconsistent type Bool",
      ),
      /* A label left out is the one its place has, so is never wrong. */
      unmarked(
        "labels a tuple leaves out",
        "let x = 1 in let y = 2 in let p : (x=Int, y=Int) = (y, x) in p",
      ),
      unmarked(
        "labels a pattern leaves out",
        "let (x, y) : (y=Int, x=Int) = (y=1, x=2) in x + y",
      ),
      unmarked(
        "a label left out beside a written one of the same name as its variable",
        "let (x, x=y) : (x=Int, y=Int) = (x=1, y=2) in x + y",
      ),
      unmarked(
        "a single label left out around a variable's tuple",
        "let t = (a=1) in let p : (b=(a=Int)) = t in p",
      ),
      unmarked(
        "a label where an unknown entry may take it",
        "let p : (?, Int) = (a=1, 2) in p",
      ),
    ],
  ),
  (
    "Label Marks: Properties",
    {
      open QCheck;
      let ( let* ) = Gen.(>>=);
      let pick = Gen.oneof_list;
      let statics_of = src =>
        StandaloneProgram.statics_and_elab(
          Test_Statics_ParameterizedTypes.parse_menhir_exp(src),
        )
        |> fst;
      /* An extra entry with an unexpected label does not hide a type mismatch
         on a sibling entry that still matches the expected tuple type. */
      let unexpected_label_keeps_sibling_error = {
        let gen = {
          let* labels =
            pick([
              (["a", "b"], "c"),
              (["a", "b", "c"], "d"),
              (["x", "y"], "z"),
            ]);
          let (expected, bad) = labels;
          let* expected = Gen.shuffle_list(expected);
          let* written_order = Gen.shuffle_list(expected);
          let* bad_idx = Gen.int_bound(List.length(expected));
          let* err_idx = Gen.int_bound(List.length(expected) - 1);
          let* use_inferred = Gen.bool;
          let expected_ty =
            "("
            ++ String.concat(
                 ~sep=", ",
                 List.map(expected, ~f=l => l ++ "=Int"),
               )
            ++ ")";
          let valid_entries =
            List.mapi(written_order, ~f=(i, l) =>
              (use_inferred && i != err_idx ? "" : l ++ "=")
              ++ (i == err_idx ? "\"s\"" : "1")
            );
          let (before, after) = List.split_n(valid_entries, bad_idx);
          let tuple =
            "("
            ++ String.concat(~sep=", ", before @ [bad ++ "=0", ...after])
            ++ ")";
          Gen.return(
            Printf.sprintf("let p : %s = %s in p", expected_ty, tuple),
          );
        };
        let holds = src => {
          let info_map = statics_of(src);
          let errors =
            Id.Map.data(info_map) |> List.filter(~f=Info.is_error);
          let has_label_error =
            List.exists(
              errors,
              ~f=
                fun
                | Info.InfoLabel(_) => true
                | _ => false,
            );
          let has_type_mismatch =
            List.exists(errors, ~f=info =>
              String.is_substring(
                message(info),
                ~substring="inconsistent type String",
              )
            );
          has_label_error
          && has_type_mismatch
          || Test.fail_reportf(
               "`%s` errors: %s",
               src,
               String.concat(~sep="; ", List.map(errors, ~f=message)),
             );
        };
        QuickAndSlow.law(
          ~quick=20,
          ~count=200,
          "an unexpected label does not hide a sibling type mismatch",
          make(~print=s => s, gen),
          holds,
        );
      };
      /* When an ascribed tuple type disagrees with the expected type only on
         unexpected labels (on unlabeled slots or a singleton), only those
         labels are marked (never `=` tiles or the whole tuple type). */
      let misfit_ascription_marks_only_unexpected_labels = {
        let gen = {
          let* unexpected_name = pick(["x", "y", "z"]);
          let prod = ls =>
            "("
            ++ String.concat(~sep=", ", List.map(ls, ~f=l => l ++ "Int"))
            ++ ")";
          let* (expected_str, written_str) =
            pick([
              (prod(["", ""]), prod([unexpected_name ++ "=", ""])),
              (prod(["", ""]), prod(["", unexpected_name ++ "="])),
              (prod(["a=", ""]), prod(["a=", unexpected_name ++ "="])),
              (prod(["", "a="]), prod([unexpected_name ++ "=", "a="])),
              (
                prod(["", "b=", ""]),
                prod([unexpected_name ++ "=", "b=", ""]),
              ),
              (
                prod(["a=", "", "b="]),
                prod(["a=", unexpected_name ++ "=", "b="]),
              ),
              (prod(["a="]), prod([unexpected_name ++ "="])),
              ("Int", prod([unexpected_name ++ "="])),
              ("Bool", "(" ++ unexpected_name ++ "=Bool)"),
            ]);
          let* wrap =
            pick([
              t => t,
              t => "[" ++ t ++ "]",
              t => t ++ " -> Int",
              t => "Int -> " ++ t,
            ]);
          Gen.return((
            unexpected_name,
            Printf.sprintf(
              "let p : %s = (? : %s) in p",
              wrap(expected_str),
              wrap(written_str),
            ),
          ));
        };
        let holds = ((bad, src)) => {
          let info_map = statics_of(src);
          let errors =
            Id.Map.data(info_map) |> List.filter(~f=Info.is_error);
          let all_on_bad_label =
            !List.is_empty(errors)
            && List.for_all(
                 errors,
                 ~f=
                   fun
                   | Info.InfoLabel({
                       user_term: { term: Label(name), _ },
                       _,
                     }) =>
                     String.equal(name, bad)
                   | _ => false,
               );
          let eq_errors =
            Id.Map.data(info_map)
            |> List.concat_map(~f=eq_ids)
            |> List.count(~f=eq =>
                 Option.exists(
                   Statics.Map.lookup(eq, info_map),
                   ~f=Info.is_error,
                 )
               );
          all_on_bad_label
          && eq_errors == 0
          || Test.fail_reportf(
               "`%s` errors: %s (eq_errors=%d)",
               src,
               String.concat(~sep="; ", List.map(errors, ~f=message)),
               eq_errors,
             );
        };
        QuickAndSlow.law(
          ~quick=20,
          ~count=200,
          "a type ascription with only unexpected labels marks only those labels",
          make(~print=snd, gen),
          holds,
        );
      };
      unexpected_label_keeps_sibling_error
      @ misfit_ascription_marks_only_unexpected_labels;
    },
  ),
];
