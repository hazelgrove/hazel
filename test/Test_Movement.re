open Alcotest;
open Haz3lcore;

/* These rows pin the observed fault. When one changes, check the intended
   range instead and include that action in the random walks. */
let known_faults = {
  open Test_Editing;
  let focus_left = Action.Select(SetFocus(Left));
  let toggle = Action.Select(ToggleFocus);
  let smart = Action.Select(Resize(Local(Right, BySmart)));
  let from_start = (input, n) =>
    perform(mk_zipper(input), sel_r(n) @ [focus_left]);
  let raises = (message, key, z) =>
    switch (perform_one(key, z)) {
    | exception (Invalid_argument(s)) =>
      check(string, "exception", message, s)
    | Ok(_)
    | Error(_) => fail("exception gone, check the result of the key")
    };
  [
    test_case(
      "Known fault: setting focus left puts the caret inside minus",
      `Quick,
      () => {
        /* The range should still be -a. Left should land before the minus. */
        let z = from_start("¦-ab", 2);
        check(string, "copied instead of -a", "ab", copied_text(z));
        let z = perform(z, [Move(Local(Left, ByChar))]);
        check(
          bool,
          "invalid inner caret",
          false,
          Test_SelectionEdits.caret_is_in_a_token(z),
        );
        raises("Grapheme.remove_nth", Destruct(Local(Right, ByChar)), z);
        raises("Grapheme.split_nth", Insert("x"), from_start("¦-abc", 3));
      },
    ),
    test_case("Known fault: toggling focus moves a bare caret", `Quick, () =>
      check(
        string,
        "should stay between a and b",
        "¦ab",
        printer(perform(mk_zipper("a¦b"), [toggle])),
      )
    ),
    test_case(
      "Known fault: toggling focus unrounds a smart selection",
      `Quick,
      () => {
        let z = perform(mk_zipper("a¦b "), [smart, smart]);
        check(string, "before", "ab ", copied_text(z));
        check(
          string,
          "should still copy ab and space",
          "b ",
          copied_text(perform(z, [toggle])),
        );
      },
    ),
    test_case(
      "Known fault: shrinking by character leaves the smart anchor rounded",
      `Quick,
      () => {
        let z = perform(mk_zipper("a¦b "), [smart, smart]);
        check(string, "before", "ab ", copied_text(z));
        check(
          string,
          "should restore the anchor after a",
          "ab",
          copied_text(perform(z, sel_l(1))),
        );
      },
    ),
    test_case(
      "Known fault: select enclosing term skips a partly selected word",
      `Quick,
      () => {
        let z = perform(mk_zipper("¦ab"), sel_r(1));
        check(string, "before", "a", copied_text(z));
        switch (perform_one(Select(Term(Current)), z)) {
        | Error(Cant_select) => ()
        | _ => fail("check that the whole word ab is now selected")
        };
      },
    ),
  ];
};
let tests = ("Move.Text", known_faults);
