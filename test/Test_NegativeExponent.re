open Haz3lcore;

/* `1e-5` is one token, `1e-x` is a subtraction, and which of the two a text is
   must not depend on how it was edited. Compare unprobed edits with a
   fresh load, and test the scope of a probe separately.
   Text alone cannot tell, since both readings print the same. */

let load = Test_Editing.parse_text;

/* A hole prints as a space: the tokens around it do not touch */
let text_of = (z: Zipper.t): string => Printer.of_zipper(~holes=" ", z);

let tokens_of = Test_Editing.tokens_of;
let term_of = (z: Zipper.t) => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

/* Reloading the edited text preserves its tokens and term. */
let reads_as_loaded = (z: Zipper.t): bool => {
  let loaded = load(text_of(z));
  List.equal(String.equal, tokens_of(loaded), tokens_of(z))
  && Language.Exp.fast_equal(term_of(loaded), term_of(z));
};

let bksp = Action.Destruct(Local(Left, ByChar));
let del = Action.Destruct(Local(Right, ByChar));
let left = Action.Move(Local(Left, ByChar));
let right = Action.Move(Local(Right, ByChar));
let select_left = Action.Select(Resize(Local(Left, ByChar)));

/* Type [start] (¦ is the caret), do [acts], and compare with [expected] */
let case = (start: string, name: string, acts, expected: list(string)) =>
  Alcotest.test_case(
    start ++ " " ++ name,
    `Quick,
    () => {
      let z = Test_Editing.(mk(start) @ acts |> perform(Zipper.init()));
      Alcotest.(check(list(string)))("tokens", expected, tokens_of(z));
      Alcotest.check(
        Test_MakeTerm.exp_typ,
        "term of " ++ text_of(z),
        term_of(load(text_of(z))),
        term_of(z),
      );
    },
  );

let type_ = Test_Editing.string_to_ltr_actions;

let toggle = Action.Probe(ToggleManual);

let examples = [
  Test_Editing.probe_survives(
    "A separate probe on the subtrahend stays separate",
    ~start="1e-x3¦",
    ~edit=[left, bksp],
    ~expected="1e-⟦3⟧",
  ),
  Test_Editing.probe_survives(
    "A corrected exponent recovers the whole probe",
    ~start="1e-3¦",
    ~edit=[left, Insert("x"), bksp],
    ~expected="⟦1e-3⟧",
  ),
  case(
    "1e-3¦",
    "correct before minus and remove probe",
    [toggle, left, left, Insert("x"), bksp, toggle],
    ["1e-3"],
  ),
  case(
    "1e-3¦+2",
    "correct beside another operator",
    [left, Insert("x"), bksp],
    ["1e-3", "+", "2"],
  ),
  Alcotest.test_case(
    "A structural splice separates a name from an exponent",
    `Quick,
    () => {
      let pad = CompositionGo.Local.PerformUtils.pad_fusing_edges;
      let x = Zipper.unselect_and_zip(load("x"));
      List.iter(
        [("1e-3¦", " x"), ("¦1e-3", "x ")], ~f=((start, expected)) =>
        Alcotest.(check(string))(
          start,
          expected,
          Printer.of_segment(pad(Test_Editing.parse_with_caret(start), x)),
        )
      );
    },
  ),
  Alcotest.test_case(
    "Loading cuts the same exponent words as editing", `Quick, () =>
    List.iter(
      ["1e-3", "1e-3x", "1e-3.5", "1e-3_0", "1e- 3", "1e -3", "1e-3+2"],
      ~f=text => {
        let words =
          String.split(text, ~on=' ')
          |> List.concat_map(~f=Form.tokens_of_run);
        Alcotest.(check(list(string)))(
          text,
          words,
          tokens_of(load(text)),
        );
      },
    )
  ),
  Test_Editing.probe_survives(
    "A digit inserted inside an exponent keeps its probe",
    ~start="1e-5¦",
    ~edit=[left, Insert("2")],
    ~expected="⟦1e-25⟧",
  ),
  /* A typo and its correction give the number back */
  case("1e-5a¦", "backspace", [bksp], ["1e-5"]),
  case("1e-x¦", "backspace, 5", [bksp, Insert("5")], ["1e-5"]),
  case("1e- ¦", "backspace, 5", [bksp, Insert("5")], ["1e-5"]),
  case("1e -5¦", "delete the space", [left, left, bksp], ["1e-5"]),
  case("1e- 5¦", "delete the space", [left, bksp], ["1e-5"]),
  case("a1e-5¦", "delete the a", [left, left, left, left, bksp], ["1e-5"]),
  case("1ex-5¦", "delete the x", [left, left, bksp], ["1e-5"]),
  case("1e+5¦", "+ to -", [left, bksp, Insert("-")], ["1e-5"]),
  /* What is typed inside a number joins the part it touches */
  case("1e-¦5", "x", type_("x"), ["1e", "-", "x5"]),
  case("1e-5¦6", "a", type_("a"), ["1e", "-", "5a6"]),
  case("1e-5¦6", "a, backspace", type_("a") @ [bksp], ["1e-56"]),
  case("1e¦-5", "x", type_("x"), ["1ex", "-", "5"]),
  case("¦1e-5", "a", type_("a"), ["a1e", "-", "5"]),
  case("1e-5¦6", "+", type_("+"), ["1e-5", "+", "6"]),
  case("1¦2e-5", "+", type_("+"), ["1", "+", "2e-5"]),
  case("(1e-5¦a)", ")", type_(")"), ["(", "1e-5", ")", "a", ")"]),
  case("1e¦-5", "space", type_(" "), ["1e", "-", "5"]),
  case("1e¦-5", ">", [right, Insert(">")], ["1e", "->", "5"]),
  /* Deleting inside a number leaves no part of it stuck together */
  case("1e¦-5", "backspace", [bksp], ["1", "-", "5"]),
  case("1¦e-5", "backspace", [bksp], ["e", "-", "5"]),
  case("¦1e-5", "delete", [del], ["e", "-", "5"]),
  case("1e-¦5", "backspace", [bksp], ["1e5"]),
  case("1e-5¦", "backspace", [bksp], ["1e", "-"]),
  case(
    "1e-5¦",
    "cut the e",
    [left, left, select_left, bksp],
    ["1", "-", "5"],
  ),
  case(
    "1e-5¦",
    "type + over e",
    [left, left, select_left, Insert("+")],
    ["1", "+", "-", "5"],
  ),
  /* Pasting */
  case("1e-¦", "paste 5", [Paste("5")], ["1e-5"]),
  case("1e-¦", "paste 5 + x", [Paste("5 + x")], ["1e-5", "+", "x"]),
  case("1e¦", "paste -5", [Paste("-5")], ["1e-5"]),
  case("¦-5", "paste 1e", [Paste("1e")], ["1e-5"]),
  case("¦5", "paste x + 1e-", [Paste("x + 1e-")], ["x", "+", "1e-5"]),
  case("1¦2.5", "e", type_("e"), ["1e2", ".", "5"]),
  case("1e-¦", "step over the hole, 5", [right, Insert("5")], ["1e-5"]),
  /* Wrapping cuts a number off from what ruled it out */
  case(
    "1e-5a¦",
    "wrap the a",
    [select_left, Insert("[")],
    ["1e-5", "[", "a", "]"],
  ),
  case(
    "1e-5¦a",
    "wrap the 1e-5",
    [select_left, select_left, select_left, select_left, Insert("(")],
    ["(", "1e-5", ")", "a"],
  ),
  case(
    "a¦1e-5",
    "wrap the a",
    [select_left, Insert("(")],
    ["(", "a", ")", "1e-5"],
  ),
  /* In a case, whose rules and expressions are molded together */
  case("case 1e-5¦", "as typed", [], ["case", "1e-5"]),
  case(
    "case 0 | 0 => 1¦",
    "e-5",
    type_("e-5"),
    ["case", "0", "|", "0", "=>", "1e-5"],
  ),
  case("1e-5¦", "paste a", [Paste("a")], ["1e", "-", "5a"]),
  case("¦1e-5", "paste a", [Paste("a")], ["a1e", "-", "5"]),
];

let single_tile = z =>
  switch (Zipper.unselect_and_zip(z)) {
  | [piece] => Piece.is_tile(piece)
  | []
  | [_, _, ..._] => None
  };

/* Splitting a number for an edit and joining it again must not show: it keeps
   its id, which projectors and probes are attached to, and the caret is where
   it would be in plain text */
let split_unseen = (at: int, name: string, acts, expected: string) => {
  let text = "1e-55";
  let start = String.prefix(text, at) ++ "¦" ++ String.drop_prefix(text, at);
  let id = (z: Zipper.t) =>
    switch (single_tile(z)) {
    | Some(t) => t.id
    | None => Alcotest.fail("not one number: " ++ text_of(z))
    };
  Alcotest.test_case(
    start ++ " " ++ name,
    `Quick,
    () => {
      let z = Test_Editing.(mk(start) |> perform(Zipper.init()));
      let z' = Test_Editing.perform(z, acts);
      Alcotest.(check(string))("caret", expected, Test_Editing.printer(z'));
      Alcotest.(check(bool))("same id", true, Id.equal(id(z), id(z')));
    },
  );
};
let unseen = [
  split_unseen(0, "7", type_("7"), "7¦1e-55"),
  split_unseen(1, "7", type_("7"), "17¦e-55"),
  split_unseen(3, "7", type_("7"), "1e-7¦55"),
  split_unseen(4, "7", type_("7"), "1e-57¦5"),
  split_unseen(5, "7", type_("7"), "1e-557¦"),
  split_unseen(0, "x, backspace", type_("x") @ [bksp], "¦1e-55"),
  split_unseen(1, "x, backspace", type_("x") @ [bksp], "1¦e-55"),
  split_unseen(2, "x, backspace", type_("x") @ [bksp], "1e¦-55"),
  split_unseen(3, "x, backspace", type_("x") @ [bksp], "1e-¦55"),
  split_unseen(4, "x, backspace", type_("x") @ [bksp], "1e-5¦5"),
  split_unseen(5, "x, backspace", type_("x") @ [bksp], "1e-55¦"),
];

/* Concentrate on characters that start, finish or break an exponent. */
let edits: array(Action.t) = [|
  Insert("1"),
  Insert("5"),
  Insert("e"),
  Insert("-"),
  Insert("x"),
  Insert(" "),
  Insert("+"),
  Insert("_"),
  Insert("."),
  left,
  left,
  left,
  right,
  right,
  bksp,
  bksp,
  bksp,
  del,
  select_left,
  Paste("5"),
  Paste("-5"),
  Paste("1e-"),
  Paste("1e-5"),
  Paste("x"),
|];
let starts = [|"1e-5¦", "2.5E-3¦", "1e-x¦", "1e-5¦ + 2.5E-3"|];

/* A caret that steps over a hole leaves the hole to its left, and what is then
   typed does not join the token before the hole, whatever the tokens. Stay
   left of holes, so that only numbers are tested. */
let rec left_of_holes = (z: Zipper.t): Zipper.t =>
  switch (List.last(fst(z.relatives.siblings))) {
  | Some(Grout(_)) =>
    switch (Test_Editing.perform_one(left, z)) {
    | Ok(z) => left_of_holes(z)
    | Error(err) => Alcotest.fail(Action.Failure.show(err))
    }
  | Some(Tile(_) | Secondary(_) | Projector(_))
  | None => z
  };

/* Deleting the 2 of `2.5` leaves the one token `.5` (or `.E` of `2.E`), which
   loads as `.` and `5`. That is so for every float, and is not tested here. */
let is_cut_float = (t: string): bool =>
  String.length(t) > 1 && Char.equal(t.[0], '.') && Char.is_alphanum(t.[1]);

/* Some edits leave two operands touching with no hole between them, with or
   without an exponent: deleting the space of `e 2.5`, or typing the spaces of
   `x e 5` right to left. Not tested here either. */
let has_touching_names = (z: Zipper.t): bool => {
  let is_operand = Token.is_potential_operand;
  let rec go = (seg: Segment.t) =>
    switch (seg) {
    | [Tile(_) as l, Tile(_) as r, ...rest] =>
      switch (Piece.token_of(l), Piece.token_of(r)) {
      | (Some(l), Some(r)) when is_operand(l) && is_operand(r) => true
      | _ => go([r, ...rest]) /* a form of several tokens, or an operator */
      }
    | [_, ...rest] => go(rest)
    | [] => false
    };
  go(Zipper.unselect_and_zip(z));
};

let histories =
  QCheck.(
    pair(
      int_bound(Array.length(starts) - 1),
      list_size(
        Gen.int_range(1, 12),
        make(
          ~print=i => Action.show(edits[i]),
          Gen.int_bound(Array.length(edits) - 1),
        ),
      ),
    )
  );

let apply_edits = ((start, ns)) => {
  let z =
    List.fold(
      ns,
      ~init=Test_Editing.(mk(starts[start]) |> perform(Zipper.init())),
      ~f=(z, n) =>
      switch (Test_Editing.perform_one(edits[n], z)) {
      | Ok(z) => left_of_holes(z)
      | Error(Cant_move | Cant_select | Cant_destruct) => z /* past an edge */
      | Error(err) =>
        Alcotest.fail(
          Action.show(edits[n]) ++ " " ++ Action.Failure.show(err),
        )
      }
    );
  QCheck.assume(!List.exists(tokens_of(z), ~f=is_cut_float));
  QCheck.assume(!has_touching_names(z));
  z;
};

let random_edits =
  QuickAndSlow.law(
    ~quick=3,
    ~count=1000,
    "random edits read as their text loaded whole",
    histories,
    history =>
    reads_as_loaded(apply_edits(history))
  );

/* Correcting a trailing typo restores one number with its original spelling. */
let correction_restores_number = number => {
  let z =
    Test_Editing.perform(Zipper.init(), type_(number ++ "x") @ [bksp]);
  List.equal(String.equal, tokens_of(z), [number]);
};

let numbers = {
  open QCheck.Gen;
  let gen = {
    let* whole = int_bound(99);
    let* point = oneof_list(["", ".", ".5"]);
    let* e = oneof_list(["e", "E"]);
    let+ power = int_bound(99);
    Int.to_string(whole) ++ point ++ e ++ "-" ++ Int.to_string(power);
  };
  QCheck.make(~print=Fn.id, gen);
};

/* Correcting a typo beside the sign restores the probed number even
   after toggling the probe off. */
let probe_recovers = ((number, before_minus)) => {
  let start = Test_Editing.perform(Zipper.init(), type_(number) @ [toggle]);
  let (mantissa, _) = String.lsplit2_exn(number, ~on='-');
  let steps =
    String.length(number) - String.length(mantissa) - (before_minus ? 0 : 1);
  let fixed =
    Test_Editing.perform(
      start,
      Test_Editing.mv_l(steps) @ [Insert("x"), bksp],
    );
  let bare = Test_Editing.perform(fixed, [toggle]);
  List.equal(String.equal, tokens_of(fixed), [number])
  && (
    switch (single_tile(fixed)) {
    | Some(t) =>
      Zipper.has_manual(fixed, t.id) && Zipper.has_manual(start, t.id)
    | None => false
    }
  )
  && List.is_empty(bare.refractors.manuals)
  && List.equal(String.equal, tokens_of(bare), [number])
  && reads_as_loaded(bare);
};

let tests = [
  (
    "Negative exponent: probe",
    QuickAndSlow.law(
      ~quick=3,
      ~count=100,
      "correcting beside the sign restores the probed number",
      QCheck.pair(numbers, QCheck.bool),
      probe_recovers,
    ),
  ),
  (
    "Negative exponent: correction",
    QuickAndSlow.law(
      ~quick=5,
      ~count=100,
      "correcting a typo restores one number",
      numbers,
      correction_restores_number,
    ),
  ),
  ("Negative exponent: edits", examples),
  ("Negative exponent: caret and id", unseen),
  ("Negative exponent: random edits", random_edits),
];
