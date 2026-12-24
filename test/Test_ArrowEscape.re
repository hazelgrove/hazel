open Alcotest;
open Haz3lcore;
open Web;

/* Plain arrows leave the editor only from a bare caret at the buffer's
   edge. With everything selected (e.g. a lone projector) the selection
   sits at both edges, but the arrow must collapse it, not escape. */

let zipper = Test_TabDispatch.padding_zipper;

let escapes = (side, z) => CodeEditable.escapes_at_boundary(side, z);

let model_of = (z: Zipper.t): CodeEditable.Model.t =>
  CodeWithStatics.Model.mk(Editor.Model.mk(~root=Exp, z));

let plain_key = (name: string): Util.Key.t => {
  key: D(name),
  code: name,
  sys: PC,
  shift: Up,
  meta: Up,
  ctrl: Up,
  alt: Up,
};

let is_escape = (dir: Util.Direction.t, d: CodeEditable.View.key_dispatch) =>
  switch (d) {
  | Escape(side) => Util.Direction.equal(side, dir)
  | Copy
  | Cut
  | Paste
  | Action(_)
  | Ignore => false
  };

let assert_collapses_selection =
    (label: string, z: Zipper.t, key_name: string) => {
  let model = model_of(z);
  switch (CodeEditable.View.dispatch_key(model, plain_key(key_name))) {
  | Action(action) =>
    let updated =
      CodeEditable.Update.update(
        ~settings=Settings.Model.init,
        action,
        model,
      );
    check(
      bool,
      label ++ " (" ++ key_name ++ ") collapses selection",
      true,
      Selection.is_empty(updated.model.editor.state.zipper.selection),
    );
  | Escape(_) =>
    fail(label ++ " (" ++ key_name ++ ") escaped instead of collapsing")
  | Copy
  | Cut
  | Paste
  | Ignore => fail(label ++ " (" ++ key_name ++ ") did not produce an action")
  };
};

let all_arrows = ["ArrowLeft", "ArrowUp", "ArrowRight", "ArrowDown"];

let tests = (
  "CodeEditable.escapes_at_boundary",
  [
    test_case("bare caret at the start escapes left", `Quick, () =>
      check(bool, "left", true, escapes(Left, zipper("¦1 + 2")))
    ),
    test_case("bare caret at the start does not escape right", `Quick, () =>
      check(bool, "right", false, escapes(Right, zipper("¦1 + 2")))
    ),
    test_case("bare caret at the end escapes right", `Quick, () =>
      check(bool, "right", true, escapes(Right, zipper("1 + 2¦")))
    ),
    test_case(
      "selected whole buffer escapes neither way",
      `Quick,
      () => {
        let z = Test_Editing.perform(zipper("¦1 + 2"), [Select(All)]);
        check(bool, "selection", true, !Selection.is_empty(z.selection));
        check(bool, "left", false, escapes(Left, z));
        check(bool, "right", false, escapes(Right, z));
      },
    ),
    test_case(
      "single selected token escapes neither way",
      `Quick,
      () => {
        let z = Test_Editing.perform(zipper("¦1"), [Select(All)]);
        check(bool, "left", false, escapes(Left, z));
        check(bool, "right", false, escapes(Right, z));
      },
    ),
    test_case(
      "dispatch_key escapes on plain arrows at buffer boundaries",
      `Quick,
      () => {
        let at_start = model_of(zipper("¦1 + 2"));
        let at_end = model_of(zipper("1 + 2¦"));
        check(
          bool,
          "ArrowLeft at start escapes left",
          true,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, plain_key("ArrowLeft")),
          ),
        );
        check(
          bool,
          "ArrowUp at start escapes left",
          true,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, plain_key("ArrowUp")),
          ),
        );
        check(
          bool,
          "ArrowRight at start does not escape",
          false,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(
              at_start,
              plain_key("ArrowRight"),
            ),
          ),
        );
        check(
          bool,
          "ArrowRight at end escapes right",
          true,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(at_end, plain_key("ArrowRight")),
          ),
        );
        check(
          bool,
          "ArrowDown at end escapes right",
          true,
          is_escape(
            Right,
            CodeEditable.View.dispatch_key(at_end, plain_key("ArrowDown")),
          ),
        );
        let shift_left: Util.Key.t = {
          ...plain_key("ArrowLeft"),
          shift: Down,
        };
        check(
          bool,
          "Shift+ArrowLeft at start does not escape",
          false,
          is_escape(
            Left,
            CodeEditable.View.dispatch_key(at_start, shift_left),
          ),
        );
      },
    ),
    test_case(
      "dispatch_key collapses a selected whole buffer on any arrow",
      `Quick,
      () => {
        let z = Test_Editing.perform(zipper("¦1 + 2"), [Select(All)]);
        check(bool, "selection", true, !Selection.is_empty(z.selection));
        List.iter(
          ~f=assert_collapses_selection("whole buffer", z),
          all_arrows,
        );
      },
    ),
    test_case(
      "dispatch_key collapses a lone selected projector on any arrow",
      `Quick,
      () => {
        let z =
          Test_Editing.perform(
            zipper("¦1"),
            [Project(SetIndicated(Specific(Fold))), Select(All)],
          );
        let is_lone_projector =
          switch (z.selection.content) {
          | [Projector(_)] => true
          | [Tile(_) | Grout(_) | Secondary(_)]
          | []
          | [_, _, ..._] => false
          };
        check(bool, "lone projector selected", true, is_lone_projector);
        let no_siblings =
          switch (Siblings.neighbors(z.relatives.siblings)) {
          | (None, None) => true
          | (Some(_), _)
          | (None, Some(_)) => false
          };
        check(bool, "no siblings around lone projector", true, no_siblings);
        List.iter(
          ~f=assert_collapses_selection("lone projector", z),
          all_arrows,
        );
      },
    ),
    test_case(
      "dispatch_key collapses a selection adjacent to a focusable projector",
      `Quick,
      () => {
        let is_textarea =
          fun
          | Some(Piece.Projector({ kind, _ })) =>
            ProjectorCore.Kind.equal(kind, TextArea)
          | Some(Tile(_) | Grout(_) | Secondary(_))
          | None => false;
        /* Selection immediately right of a TextArea projector: plain
         * ArrowLeft must collapse the selection rather than handing off
         * keyboard focus into the projector. */
        let z_right =
          Test_Editing.perform(
            zipper("¦\"a\" + 1"),
            [
              Project(SetIndicated(Specific(TextArea))),
              Move(Local(Right, ByToken)),
              Select(Resize(Local(Right, ByToken))),
            ],
          );
        let (left_n, _) = Siblings.neighbors(z_right.relatives.siblings);
        check(bool, "left neighbor is TextArea", true, is_textarea(left_n));
        check(
          bool,
          "selection right of TextArea is non-empty",
          true,
          !Selection.is_empty(z_right.selection),
        );
        assert_collapses_selection(
          "selection right of TextArea",
          z_right,
          "ArrowLeft",
        );

        /* Symmetrically, selection immediately left of a TextArea projector:
         * plain ArrowRight must collapse the selection. */
        let z_left =
          Test_Editing.perform(
            zipper("1 + ¦\"b\""),
            [
              Project(SetIndicated(Specific(TextArea))),
              Select(Resize(Local(Left, ByToken))),
            ],
          );
        let (_, right_n) = Siblings.neighbors(z_left.relatives.siblings);
        check(
          bool,
          "right neighbor is TextArea",
          true,
          is_textarea(right_n),
        );
        check(
          bool,
          "selection left of TextArea is non-empty",
          true,
          !Selection.is_empty(z_left.selection),
        );
        assert_collapses_selection(
          "selection left of TextArea",
          z_left,
          "ArrowRight",
        );

        /* Bare caret adjacent to a TextArea still hands off focus. */
        let bare_after_textarea =
          Test_Editing.perform(
            zipper("¦\"a\" + 1"),
            [
              Project(SetIndicated(Specific(TextArea))),
              Move(Local(Right, ByToken)),
            ],
          );
        let hands_off =
          switch (
            CodeEditable.View.dispatch_key(
              model_of(bare_after_textarea),
              plain_key("ArrowLeft"),
            )
          ) {
          | Action(Perform(Project(Focus(_, TextArea, Some(Right))))) =>
            true
          | Action(_)
          | Escape(_)
          | Copy
          | Cut
          | Paste
          | Ignore => false
          };
        check(bool, "bare caret after TextArea hands off", true, hands_off);
      },
    ),
  ],
);
