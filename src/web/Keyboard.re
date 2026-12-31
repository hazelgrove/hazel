open Haz3lcore;
open Util;

let meta = (): string => {
  let sys = Util.Os.is_mac^ ? Util.Key.Mac : PC;
  switch (sys) {
  | Mac => "cmd"
  | PC => "ctrl"
  };
};

/* Mouse-drag chunkiness. The "Character-level mouse" setting
 * (selection_chunkiness) sets the no-modifier default — applied in
 * Perform: off → smart rounding, on → pure char. Holding the modifier
 * (Alt on Mac / Ctrl on PC) while dragging selects the opposite. */
let mouse_modifier_chunk =
    (settings: Language.CoreSettings.t): Action.chunkiness =>
  settings.selection_chunkiness ? BySmart : ByChar;

/* Keyboard chunkiness. The keyboard favors fine control, so bare
 * Shift+Arrow is always char-level; holding the modifier (Alt/Ctrl)
 * switches to smart rounding. Independent of the mouse setting. */
let kbd_default_chunk: Action.chunkiness = ByChar;
let kbd_modifier_chunk: Action.chunkiness = BySmart;

let handle_key_event = (k: Key.t): option(Action.t) => {
  let now = (a: Action.t) => Some(a);
  let def = kbd_default_chunk;
  let modif = kbd_modifier_chunk;
  switch (k.sys, Key.chord(k)) {
  | (_, Some(([], "ArrowLeft"))) => now(Move(Local(Left, ByChar)))
  | (_, Some(([], "ArrowRight"))) => now(Move(Local(Right, ByChar)))
  | (_, Some(([], "ArrowUp"))) => now(Move(Vertical(Up, ByChar)))
  | (_, Some(([], "ArrowDown"))) => now(Move(Vertical(Down, ByChar)))
  | (_, Some(([], "Home"))) => now(Move(Line(Left)))
  | (_, Some(([], "End"))) => now(Move(Line(Right)))
  | (_, Some(([], "Backspace"))) => now(Destruct(Local(Left, ByChar)))
  /* dedent at the line's leading-whitespace boundary; plain
     backspace elsewhere (gated in Perform) */
  | (_, Some(([Shift], "Backspace"))) =>
    now(AdjustIndent(Left, AtBoundary))
  | (_, Some(([] | [Shift], "Delete"))) =>
    now(Destruct(Local(Right, ByChar)))
  | (_, Some(([], "Escape"))) => now(Unselect)
  | (_, Some(([], "F12"))) => now(Move(Goal(BindingSiteOfIndicatedVar)))
  | (_, Some(([Shift], "Tab"))) => now(Move(Goal(NextProblem(Left))))
  | (_, Some(([Shift], "ArrowLeft"))) =>
    now(Select(Resize(Local(Left, def))))
  | (_, Some(([Shift], "ArrowRight"))) =>
    now(Select(Resize(Local(Right, def))))
  | (_, Some(([Shift], "ArrowUp"))) =>
    now(Select(Resize(Vertical(Up, def))))
  | (_, Some(([Shift], "ArrowDown"))) =>
    now(Select(Resize(Vertical(Down, def))))
  | (_, Some(([Shift], "Home"))) => now(Select(Resize(Line(Left))))
  | (_, Some(([Shift], "End"))) => now(Select(Resize(Line(Right))))
  | (_, Some(([] | [Shift], "Enter"))) => now(Insert(Token.linebreak))
  | (_, Some(([] | [Shift], _))) =>
    /* Insert the original grapheme, including its case. Named keys have
       multiple graphemes. */
    switch (k.key) {
    | D(text) when Unicode.length(text) == 1 => now(Insert(text))
    | D(_)
    | U(_) => None
    }
  | (_, Some(([Meta], "d"))) => now(Select(Term(Current)))
  | (_, Some(([Meta], "a"))) => now(Select(All))
  | (_, Some(([Meta], "e"))) => now(Probe(ToggleManual))
  | (_, Some(([Meta], "s"))) => now(Format(Preferred))
  | (_, Some(([Meta] | [Meta, Shift], "["))) =>
    now(AdjustIndent(Left, Always))
  | (_, Some(([Meta] | [Meta, Shift], "]"))) =>
    now(AdjustIndent(Right, Always))
  | (_, Some(([Ctrl], "a"))) => now(Move(Line(Left)))
  | (_, Some(([Ctrl], "e"))) => now(Move(Line(Right)))
  | (Mac, Some(([Meta], "Backspace"))) => now(Destruct(Line(Left)))
  | (Mac, Some(([Meta], "ArrowLeft"))) => now(Move(Line(Left)))
  | (Mac, Some(([Meta], "ArrowRight"))) => now(Move(Line(Right)))
  | (Mac, Some(([Meta], "ArrowUp"))) => now(Move(Start))
  | (Mac, Some(([Meta], "ArrowDown"))) => now(Move(End))
  | (Mac, Some(([Meta, Shift], "ArrowLeft"))) =>
    now(Select(Resize(Line(Left))))
  | (Mac, Some(([Meta, Shift], "ArrowRight"))) =>
    now(Select(Resize(Line(Right))))
  | (Mac, Some(([Meta, Shift], "ArrowUp"))) => now(Select(Resize(Start)))
  | (Mac, Some(([Meta, Shift], "ArrowDown"))) => now(Select(Resize(End)))
  | (PC, Some(([Meta], "Home"))) => now(Move(Start))
  | (PC, Some(([Meta], "End"))) => now(Move(End))
  | (PC, Some(([Meta, Shift], "Home"))) => now(Select(Resize(Start)))
  | (PC, Some(([Meta, Shift], "End"))) => now(Select(Resize(End)))
  | (PC, Some(([Meta, Shift], "Backspace"))) => now(Destruct(Line(Left)))
  | (PC, Some(([Alt], "f"))) =>
    now(Project(SetIndicated(Specific(Fold))))
  | (PC, Some(([Alt], "t"))) => now(Probe(ToggleStatics))
  | (PC, Some(([Alt], "l"))) => now(Project(SetIndicated(ChooseLivelit)))
  /* Option transforms F, T, L and M on a Mac. */
  | (Mac, Some(([Alt], "ƒ"))) =>
    now(Project(SetIndicated(Specific(Fold))))
  | (Mac, Some(([Alt], "†"))) => now(Probe(ToggleStatics))
  | (Mac, Some(([Alt], "¬"))) =>
    now(Project(SetIndicated(ChooseLivelit)))
  | (Mac, Some(([Alt], "µ"))) => now(ApplyCompletion(All))
  | (_, Some(([Alt], "Backspace")))
  | (PC, Some(([Meta], "Backspace"))) =>
    now(Destruct(Local(Left, ByToken)))
  | (_, Some(([Alt], "Delete")))
  | (PC, Some(([Meta], "Delete"))) =>
    now(Destruct(Local(Right, ByToken)))
  | (_, Some(([Alt], "ArrowLeft")))
  | (PC, Some(([Meta], "ArrowLeft"))) => now(Move(Local(Left, ByToken)))
  | (_, Some(([Alt], "ArrowRight")))
  | (PC, Some(([Meta], "ArrowRight"))) =>
    now(Move(Local(Right, ByToken)))
  | (_, Some(([Alt, Shift], "ArrowLeft")))
  | (PC, Some(([Meta, Shift], "ArrowLeft"))) =>
    now(Select(Resize(Local(Left, modif))))
  | (_, Some(([Alt, Shift], "ArrowRight")))
  | (PC, Some(([Meta, Shift], "ArrowRight"))) =>
    now(Select(Resize(Local(Right, modif))))
  | (Mac, Some(([Alt, Shift], "ArrowUp")))
  | (PC, Some(([Meta, Shift], "ArrowUp"))) =>
    now(Select(Resize(Vertical(Up, modif))))
  | (Mac, Some(([Alt, Shift], "ArrowDown")))
  | (PC, Some(([Meta, Shift], "ArrowDown"))) =>
    now(Select(Resize(Vertical(Down, modif))))
  | _ => None
  };
};
