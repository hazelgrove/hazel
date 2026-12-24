open Haz3lcore;
open Util;

/* Which edits share an undo step.

   An edit joins the newest step when all of these hold. Otherwise it begins a
   step of its own, and the state before it is what undo goes back to.

   1. It is the same kind of edit as the step: text typed at the caret,
      characters erased one key press at a time in the same direction, or a
      slider moved. Nothing else ever joins or is joined: erasing by word or
      line, paste, cut, accepting a completion, formatting, indenting, other
      projectors, probes and structural edits are each a step.
   2. It continues where the step left off. A caret move, a click, a selection,
      an undo or redo, any other edit, and another editor or slide all put it
      somewhere else. An edit that replaces a selection therefore begins a
      step, and so does a drag of a slider, with the click that starts it.
      Updates that leave the code and caret alone (a hover, a result, a font
      measurement) do not end a step.
   3. It comes within pause_ms of the last edit in the step.
   4. It does not begin a word. A word begins at the first white space after
      other text, and at every line break: undoing `let x` gives `let`, then
      nothing, and undoing an indented line removes its line break as well.

   Rule 4 looks only at white space, not at the forms that tokens complete or
   break. `let` expands at its `t` and stops being a keyword again in `letter`,
   so a step that ended where a form is completed would leave undo in the
   middle of a word. As it is, undo lands inside a token only where the user
   paused, moved, or turned from typing to erasing. */

let pause_ms = 1000.;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Typed(string)
  | Erased(Direction.t)
  | Slid
  | Other;

/* Where an edit starts or ends. The code around the caret is compared as an
   object: every edit makes a new one, and nothing else but a caret move does.
   A caret move within a token keeps it, so a caret move also ends the step by
   itself (History).

   A text field does not report its caret, so there the place is the offset, in
   graphemes, at which the text changed. Next to an equal character that can be
   any of several (`a` typed before `ab`, or after its `a`), so the first and
   the last are kept.

   A slider is a place of its own, wherever the caret is. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type place =
  | Caret(Relatives.t, CaretBase.t)
  | Field(Id.t, int, int)
  | Slider(Id.t);

[@deriving (show({ with_path: false }), sexp, yojson)]
type edit = {
  did: t,
  /* None: it replaces a selection or only moves the caret, so it continues
     nothing */
  from: option(place),
  upto: place,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type tail = {
  place,
  time: float,
};

let did = (edit: edit): t => edit.did;

let tail = (~now: float, edit: edit): tail => {
  place: edit.upto,
  time: now,
};

let same_place = (a: place, b: place): bool =>
  switch (a, b) {
  | (Caret(r, c), Caret(r', c')) =>
    phys_equal(r, r') && CaretBase.equal(c, c')
  | (Field(id, first, last), Field(id', first', last')) =>
    Id.equal(id, id') && first <= last' && first' <= last
  | (Slider(id), Slider(id')) => Id.equal(id, id')
  | (Caret(_) | Field(_) | Slider(_), _) => false
  };

let begins_word = (~after: string, text: string): bool =>
  switch (String.length(after), String.length(text)) {
  | (0, _)
  | (_, 0) => false
  | (n, _) =>
    Char.equal(text.[0], '\n')
    || Char.is_whitespace(text.[0])
    && !Char.is_whitespace(after.[n - 1])
  };

let joins = (~now: float, ~step: t, ~tail: tail, edit: edit): bool =>
  Float.(now - tail.time < pause_ms)
  && Option.exists(edit.from, ~f=same_place(tail.place))
  && (
    switch (step, edit.did) {
    | (Typed(before), Typed(text)) => !begins_word(~after=before, text)
    | (Erased(d), Erased(d')) => Direction.equal(d, d')
    | (Slid, Slid) => true
    | (Typed(_) | Erased(_) | Slid | Other, _) => false
    }
  );

let extend = (step: t, edit: edit): t =>
  switch (step, edit.did) {
  | (Typed(before), Typed(text)) => Typed(before ++ text)
  | (Typed(_) | Erased(_) | Slid | Other, _) => step
  };

let caret_edit = (did: t, ~before: Zipper.t, ~after: Zipper.t): edit => {
  let place = (z: Zipper.t) => Caret(z.relatives, z.caret);
  {
    did,
    /* A completion suggested at the caret is held as a selection too. */
    from:
      Selection.is_empty(before.selection)
      || Selection.is_buffer(before.selection)
        ? Some(place(before)) : None,
    upto: place(after),
  };
};

/* One character typed or erased between two texts of a field. Anything
   longer was pasted, cut, or typed over a selection. Backspace and Delete
   look the same from here, so an erasure is taken for a Backspace; a run of
   Delete presses is a step each. */
let field_edit = (id: Id.t, old_text: string, text: string): option(edit) => {
  let (a, b) = (Unicode.graphemes(old_text), Unicode.graphemes(text));
  let (n, m) = (Array.length(a), Array.length(b));
  let rec common = (i, at) =>
    i < min(n, m) && String.equal(a[at(n, i)], b[at(m, i)])
      ? common(i + 1, at) : i;
  let start = common(0, (_, i) => i);
  let rest = common(0, (len, i) => len - 1 - i);
  if (m == n + 1 && start + rest >= n) {
    Some({
      did: Typed(b[start]),
      from: Some(Field(id, n - rest, start)),
      upto: Field(id, n - rest + 1, start + 1),
    });
  } else if (n == m + 1 && start + rest >= m) {
    Some({
      did: Erased(Left),
      from: Some(Field(id, m - rest + 1, start + 1)),
      upto: Field(id, m - rest, start),
    });
  } else {
    None;
  };
};

let string_token = (seg: Segment.t): option(string) =>
  List.find_map(Segment.unparenthesize(seg), ~f=p =>
    Option.bind(Piece.is_tile(p), ~f=Tile.single_token)
  )
  |> Option.map(~f=StringUtil.unescape_linebreaks);

let of_action =
    (action: Action.t, ~before: Editor.t, ~after: Editor.t): option(edit) => {
  let caret_edit = did =>
    Some(
      caret_edit(did, ~before=before.state.zipper, ~after=after.state.zipper),
    );
  switch (action) {
  | Insert(text) => caret_edit(Typed(text))
  | Destruct(Local(d, ByChar)) => caret_edit(Erased(d))
  /* Shift+Backspace: a plain backspace, or at the start of a line a dedent */
  | AdjustIndent(d, AtBoundary) => caret_edit(Erased(d))
  | Move(_)
  | Select(_)
  | Unselect(_)
  /* A click on a projector, or a caret move into one */
  | Project(Focus(_)) =>
    Some({
      did: Other,
      from: None,
      upto: Caret(after.state.zipper.relatives, after.state.zipper.caret),
    })
  /* A slider commits at each move of the mouse. */
  | Project(SetSyntax(idx, Slider | SliderF, _)) =>
    open OptUtil.Syntax;
    let+ id = List.nth(before.syntax.projector_list, idx);
    {
      did: Slid,
      from: Some(Slider(id)),
      upto: Slider(id),
    };
  /* The text area is the one projector that commits at each key press. */
  | Project(SetSyntax(idx, TextArea, seg)) =>
    open OptUtil.Syntax;
    let* id = List.nth(before.syntax.projector_list, idx);
    let* projector = Id.Map.find(before.syntax.projectors, id);
    let* old_text = string_token([projector.syntax]);
    let* text = string_token(seg);
    field_edit(id, old_text, text);
  | Project(
      SetSyntax(
        _,
        Fold | Probe | Statics | Checkbox | Card | Livelit | Table | Csv |
        Keybinding |
        Color,
        _,
      ) |
      SampleFocus(_) |
      SetIndicated(_) |
      RemoveIndicated |
      NewlineInString |
      JoinTextLines(_) |
      SetModel(_) |
      ResetModel(_) |
      Escape(_) |
      EscapeToLineEnd(_),
    )
  | Destruct(Local(_, ByToken | BySmart) | Line(_))
  | AdjustIndent(_, Always)
  | Reparse
  | Buffer(_)
  | Paste(_)
  | Copy
  | Cut
  | Put_down
  | ApplyCompletion(_)
  | Introduce
  | Probe(_)
  | Format(_)
  | ToggleLineComment
  | Structural(_) => None
  };
};
