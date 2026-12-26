open Util;
open Alcotest;
open Haz3lcore;

/* Typing a signature, with its parts in every order, as when one is added to
   the middle of a program. */

let term_of = (z: Zipper.t): Language.Exp.t =>
  MakeTerm.from_zip_for_sem(z, ~root=Exp).term;

let text_before_caret = (z: Zipper.t): string => {
  let text =
    Printer.of_zipper(
      ~holes="",
      ~concave_holes="",
      ~caret=Test_Editing.caret_char,
      z,
    );
  switch (StringUtil.plain_split(text, Test_Editing.caret_char)) {
  | [before, _] => before
  | _ => fail("Expected one caret in " ++ text)
  };
};

/* [z] with [part] typed after [offset] characters of its text, holes aside, or
   at its end if it has fewer: the editor may take a space away. */
let type_at = (z: Zipper.t, offset: int, part: string): Zipper.t => {
  let rec move = z =>
    String.length(text_before_caret(z)) >= offset
      ? z
      : (
        switch (Test_Editing.perform_one(Move(Local(Right, ByChar)), z)) {
        | Ok(z) => move(z)
        | Error(_) => z
        }
      );
  Test_Editing.perform(z, [Move(Start)])
  |> move
  |> Test_Editing.perform(_, Test_Editing.string_to_ltr_actions(part));
};

/* [parts] typed into [z], which has [before] ahead of them, in every order, and
   each in its place among those there: the order, and what it leads to. */
let typed_in_every_order =
    (~before="", z: Zipper.t, parts: list(string))
    : list((list(int), Zipper.t)) => {
  let rec go = (z, ~typed, ~left) =>
    switch (left) {
    | [] => [(List.rev(typed), z)]
    | [_, ..._] =>
      List.concat_map(
        left,
        ~f=i => {
          let offset =
            parts
            |> List.filteri(~f=(j, _) =>
                 j < i && List.mem(typed, j, ~equal=Int.equal)
               )
            |> List.sum((module Int), ~f=String.length);
          go(
            type_at(
              z,
              String.length(before) + offset,
              List.nth_exn(parts, i),
            ),
            ~typed=[i, ...typed],
            ~left=List.filter(left, ~f=j => j != i),
          );
        },
      )
    };
  go(z, ~typed=[], ~left=List.mapi(parts, ~f=(i, _) => i));
};

let parsed = (text: string): Language.Exp.t =>
  switch (Parser.to_term(text, ~root=Exp)) {
  | Some(term) => term
  | None => fail("Cannot parse " ++ text)
  };

let reads_as = (expected, z: Zipper.t): bool =>
  Language.Exp.fast_equal(term_of(z), expected);

let items_in_any_order = (~speed, name, items: list(string)) =>
  test_case(
    name,
    speed,
    () => {
      let before = "1 : {";
      let z =
        Test_Editing.mk(before ++ "¦}")
        |> Test_Editing.perform(Zipper.init());
      let expected = parsed(before ++ String.concat(~sep="", items) ++ "}");
      List.iter(typed_in_every_order(~before, z, items), ~f=((order, z)) =>
        check(
          bool,
          "typed in the order "
          ++ String.concat(~sep=" ", List.map(order, ~f=Int.to_string))
          ++ ": "
          ++ Test_Editing.printer(z),
          true,
          reads_as(expected, z),
        )
      );
    },
  );

/* Some orders leave a program that does not read as its text does, as an item
   typed ahead of the `;` before it: the same ones for `module` as for `let`. */
let as_a_let_item = (~speed, name, parts_of: string => list(string)) =>
  test_case(
    name,
    speed,
    () => {
      let orders_read = item => {
        let parts = parts_of(item);
        let expected = parsed(String.concat(~sep="", parts));
        typed_in_every_order(Zipper.init(), parts)
        |> List.filter(~f=((_, z)) => reads_as(expected, z))
        |> List.map(~f=fst);
      };
      let of_let = orders_read("let n");
      check(
        bool,
        "from left to right",
        true,
        List.mem(
          of_let,
          List.mapi(parts_of("let n"), ~f=(i, _) => i),
          ~equal=List.equal(Int.equal),
        ),
      );
      check(list(list(int)), "orders", of_let, orders_read("module N"));
    },
  );

/* The time grows with the number of orders: few parts in the quick run, and
   more in the slow one. */
let tests = (
  "SignatureTyping",
  [
    items_in_any_order(
      ~speed=`Quick,
      "Items of a signature, each with its `;`",
      QuickAndSlow.is_quick_run
        /* Typing braces one at a time leaves a hole in the signature.
           Put a member there so it reads like the parsed text. */
        ? ["let y:Int;", "module N:{let x};"]
        : [" let y : Int;", " module N : { let x : Int };"],
    ),
    items_in_any_order(
      ~speed=`Slow,
      "More items of a signature, each with its `;`",
      [
        " module N : { let x : Int };",
        " let y : Int;",
        " module m : { module N };",
        " type T = Int;",
      ],
    ),
    as_a_let_item(
      ~speed=`Slow, "`module` can be typed in the orders that `let` can", item =>
      ["1 : { ", item ++ " : Int", " }"]
    ),
    as_a_let_item(
      ~speed=`Slow,
      "`module` can be typed in the orders that `let` can, more parts",
      item =>
      ["1 : { ", item ++ " ", ": { let x : Int }", "; let y : Int }"]
    ),
  ],
);
