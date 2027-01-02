open Util;
open Haz3lcore;

/* The lists of lessons, exercises and configuration slides are fixed for
   the open page. Scratchpads can move, be renamed or be deleted. */
[@deriving (show({ with_path: false }), sexp, yojson)]
type slide =
  | Scratchpad(Id.t)
  | Lesson(int)
  | Exercise(int)
  | Config(int);

[@deriving (show({ with_path: false }), sexp, yojson)]
type entry = {
  slide,
  selection: Editors.Selection.t,
  relatives: Relatives.t,
  caret: CaretBase.t,
};

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  back: list(entry),
  forward: list(entry),
};

let empty = {
  back: [],
  forward: [],
};

let slide = (editors: Editors.Model.t) =>
  switch (editors) {
  | Scratch(m)
  | Documentation(m) =>
    Scratchpad(List.nth_exn(m.scratchpads, m.current).session_id)
  | Tutorial(m) => Lesson(m.current)
  | Exercises(m) => Exercise(m.current)
  | Config(m) => Config(m.current)
  };

let cursor = (selection, editors) =>
  Editors.Selection.get_cursor_info(
    ~inject=_ => Ui_effect.Ignore,
    ~selection,
    editors,
  );

let here = (page: Page.Model.t) => {
  let capture = selection =>
    Option.map(
      cursor(selection, page.editors).editor,
      ~f=(editor: Editor.t) => {
        let z = Zipper.unselect(Zipper.clear_buffer(editor.state.zipper));
        {
          slide: slide(page.editors),
          selection,
          relatives: z.relatives,
          caret: z.caret,
        };
      },
    );
  switch (capture(page.selection)) {
  | Some(_) as place => place
  | None => capture(Editors.Selection.default_selection(page.editors))
  };
};

let push = (place, stack) => [place, ...List.take(stack, 49)];

/* A failed lookup may just collapse a selection. Compare the two foci in
   the live cell, including the offset within a token. */
let same_stop = (a: entry, b: entry) =>
  Poly.equal(a.slide, b.slide)
  && Poly.equal(a.selection, b.selection)
  && CaretBase.equal(a.caret, b.caret)
  && Relatives.tokens_before(a.relatives)
  == Relatives.tokens_before(b.relatives);

let same_mode = (a: Page.Model.t, b: Page.Model.t): bool =>
  Poly.equal(
    Editors.Model.mode_of(a.editors),
    Editors.Model.mode_of(b.editors),
  );

let record = (~from, page, history) =>
  switch (here(from), here(page)) {
  | (Some(origin), Some(target)) when !same_stop(origin, target) => {
      back: push(origin, history.back),
      forward: [],
    }
  | (Some(_), Some(_))
  | (Some(_), None)
  | (None, Some(_) | None) => history
  };

/* One rule for updating jump history across every page transition (edits,
   jumps, slide switches, mode changes, Undo, and Redo):
   - Changing modes unloads the open editors, so both lists are emptied.
   - Staying in the same mode records the departure (clearing Forward) iff
     [jump] is true and the slide, cell, or caret actually changed;
     otherwise both lists stay unchanged. */
let after_transition =
    (~from: Page.Model.t, ~jump: bool, page: Page.Model.t, history: t): t =>
  if (!same_mode(from, page)) {
    empty;
  } else if (jump) {
    record(~from, page, history);
  } else {
    history;
  };

/* Resolve against the live cell before switching. A removed cell must not
   cancel evaluation, change the visible slide, or focus a different cell. */
let on_slide =
    (~settings, slide, editors: Editors.Model.t)
    : option((Editors.Model.t, Editors.Update.t)) => {
  open OptUtil.Syntax;
  let scratch = (prefix, make, m: ScratchMode.Model.t, id) => {
    let+ (current, _) =
      List.findi(m.scratchpads, ~f=(_, sp) => Id.equal(sp.session_id, id));
    let hydrated =
      ScratchMode.Persist.hydrate_current(
        ~settings,
        prefix,
        {
          ...m,
          current,
        },
      );
    (make(hydrated), Editors.Update.Scratch(SwitchSlide(current)));
  };
  switch (editors) {
  | Scratch(m) =>
    switch (slide) {
    | Scratchpad(id) =>
      scratch("scratch", m => Editors.Model.Scratch(m), m, id)
    | Lesson(_)
    | Exercise(_)
    | Config(_) => None
    }
  | Documentation(m) =>
    switch (slide) {
    | Scratchpad(id) =>
      scratch("doc", m => Editors.Model.Documentation(m), m, id)
    | Lesson(_)
    | Exercise(_)
    | Config(_) => None
    }
  | Tutorial(m) =>
    switch (slide) {
    | Lesson(current) when current >= 0 && current < List.length(m.exercises) =>
      Some((
        Tutorial({
          ...m,
          current,
        }),
        Tutorial(SwitchExercise(current)),
      ))
    | Lesson(_)
    | Scratchpad(_)
    | Exercise(_)
    | Config(_) => None
    }
  | Exercises(m) =>
    switch (slide) {
    | Exercise(current)
        when current >= 0 && current < List.length(m.exercises) =>
      Some((
        Exercises({
          ...m,
          current,
        }),
        Exercises(SwitchExercise(current)),
      ))
    | Exercise(_)
    | Scratchpad(_)
    | Lesson(_)
    | Config(_) => None
    }
  | Config(m) =>
    switch (slide) {
    | Config(current) when current >= 0 && current < List.length(m.configs) =>
      Some((
        Config({
          ...m,
          current,
        }),
        Configuration(SwitchConfig(current)),
      ))
    | Config(_)
    | Scratchpad(_)
    | Lesson(_)
    | Exercise(_) => None
    }
  };
};

type navigation = {
  change: option(Editors.Update.t),
  selection: Editors.Selection.t,
  move: Editors.Update.t,
};

let destination = (page: Page.Model.t, place: entry) => {
  open OptUtil.Syntax;
  let* (editors, change) =
    on_slide(~settings=page.globals.settings.core, place.slide, page.editors);
  let info = cursor(place.selection, editors);
  let* editor = info.editor;
  let* goal =
    CaretPreserving.return_goal(
      ~before=place.relatives,
      ~caret=place.caret,
      editor.state.zipper,
    );
  let+ move = info.editor_action(Move(Goal(goal)));
  let switch_slide =
    Option.some_if(!Poly.equal(slide(page.editors), place.slide), change);
  {
    change: switch_slide,
    selection: place.selection,
    move,
  };
};

let travel = (direction: Direction.t, page, history) => {
  let (from, to_) =
    switch (direction) {
    | Left => (history.back, history.forward)
    | Right => (history.forward, history.back)
    };
  let rec next = stack =>
    switch (stack) {
    | [] => None
    | [place, ...rest] =>
      switch (destination(page, place)) {
      | None => next(rest)
      | Some(target) =>
        let pushed =
          Option.value_map(here(page), ~default=to_, ~f=place =>
            push(place, to_)
          );
        let history =
          switch (direction) {
          | Left => {
              back: rest,
              forward: pushed,
            }
          | Right => {
              back: pushed,
              forward: rest,
            }
          };
        Some((target, history));
      }
    };
  next(from);
};
