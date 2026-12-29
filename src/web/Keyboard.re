open Haz3lcore;
open Util;

let is_f_key = s => StringUtil.(match(regexp("^F[0-9][0-9]*$"), s));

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

/* Shift extends with the same motion as the unshifted key. The mouse
   chunkiness setting only applies to a drag. */
let handle_key_event = (k: Key.t): option(Action.t) => {
  let now = (a: Action.t) => Some(a);
  let move = (m: Action.move) =>
    switch (k.shift) {
    | Up => now(Move(m))
    | Down => now(Select(Resize(m)))
    };
  let erase = (d, size) => now(Destruct(Local(d, size)));
  switch (k) {
  | { key: U(_), _ } => None
  | { key: D(key), sys: _, shift, meta: Up, ctrl: Up, alt: Up, _ } =>
    switch (shift, key) {
    | (_, "ArrowLeft") => move(Local(Left, ByChar))
    | (_, "ArrowRight") => move(Local(Right, ByChar))
    | (_, "ArrowUp") => move(Vertical(Up, ByChar))
    | (_, "ArrowDown") => move(Vertical(Down, ByChar))
    | (_, "Home") => move(Line(Left))
    | (_, "End") => move(Line(Right))
    | (Up, "Backspace") => erase(Left, ByChar)
    /* Dedent at the leading-whitespace boundary, plain backspace elsewhere. */
    | (Down, "Backspace") => now(AdjustIndent(Left, AtBoundary))
    | (_, "Delete") => erase(Right, ByChar)
    | (Up, "Escape") => now(Unselect)
    | (Up, "F12") => now(Move(Goal(BindingSiteOfIndicatedVar)))
    | (Down, "Tab") => now(Move(Goal(NextProblem(Left))))
    | (_, "Enter") => now(Insert(Token.linebreak))
    | _ when Unicode.length(key) == 1 =>
      /* KeyboardEvent.key for a character is a single grapheme cluster.
         Counting bytes here would silently drop é or 😀. */
      now(Insert(key))
    /* Open DOM key name string; non-character named keys are ignored. */
    | _ => None
    }
  | { key: D(key), sys: Mac, shift, meta: Down, ctrl: Up, alt: Up, _ }
  | { key: D(key), sys: PC, shift, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (k.sys, shift, key) {
    | (Mac, _, "ArrowLeft") => move(Line(Left))
    | (Mac, _, "ArrowRight") => move(Line(Right))
    | (Mac, _, "ArrowUp")
    | (_, _, "Home") => move(Start)
    | (Mac, _, "ArrowDown")
    | (_, _, "End") => move(End)
    | (Mac, _, "Backspace")
    | (PC, Down, "Backspace") => now(Destruct(Line(Left)))
    | (PC, Up, "Backspace") => erase(Left, ByToken)
    | (PC, Up, "Delete") => erase(Right, ByToken)
    | (PC, _, "ArrowLeft") => move(Local(Left, ByToken))
    | (PC, _, "ArrowRight") => move(Local(Right, ByToken))
    | (PC, Down, "ArrowUp") => move(Vertical(Up, BySmart))
    | (PC, Down, "ArrowDown") => move(Vertical(Down, BySmart))
    | (PC, Down, "e") => now(Probe(ToggleAuto))
    | (_, Down, "s") => now(Format(Pretty))
    | (_, Up, "d") => now(Select(Term(Current)))
    | (_, Up, "a") => now(Select(All))
    | (_, Up, "e") => now(Probe(ToggleManual))
    | (_, Up, "s") => now(Format(Preferred))
    | (_, Up, "[") => now(AdjustIndent(Left, Always))
    | (_, Up, "]") => now(AdjustIndent(Right, Always))
    | (_, Up, "/") => now(Buffer(Set(TyDi)))
    /* Open DOM key name string; unbound shortcuts fall through. */
    | _ => None
    }
  | { key: D(key), sys: Mac, shift, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (shift, key) {
    | (_, "a" | "A" | "ArrowLeft") => move(Line(Left))
    | (_, "e" | "E" | "ArrowRight") => move(Line(Right))
    | (_, "b" | "B") => move(Local(Left, ByChar))
    | (_, "f" | "F") => move(Local(Right, ByChar))
    | (_, "p" | "P") => move(Vertical(Up, ByChar))
    | (_, "n" | "N") => move(Vertical(Down, ByChar))
    | (Up, "h" | "Backspace") => erase(Left, ByChar)
    | (Up, "d") => erase(Right, ByChar)
    | (Up, "k") => now(Destruct(Line(Right)))
    | (Up, "t") => now(Transpose)
    /* Open DOM key name string; unbound Ctrl chords fall through. */
    | _ => None
    }
  | { key: D(key), sys: Mac, meta: Up, ctrl: Down, alt: Down, _ } =>
    switch (key) {
    | "b"
    | "B" => move(Local(Left, ByToken))
    | "f"
    | "F" => move(Local(Right, ByToken))
    | "Backspace" => erase(Left, ByToken)
    /* Open DOM key name string; unbound Ctrl+Opt chords fall through. */
    | _ => None
    }
  | { key: D(key), sys, shift, meta: Up, ctrl: Up, alt: Down, _ } =>
    switch (sys, shift, key) {
    | (_, _, "ArrowLeft") => move(Local(Left, ByToken))
    | (_, _, "ArrowRight") => move(Local(Right, ByToken))
    | (Mac, Down, "ArrowUp") => move(Vertical(Up, BySmart))
    | (Mac, Down, "ArrowDown") => move(Vertical(Down, BySmart))
    | (Mac, _, "Backspace")
    | (PC, Up, "Backspace") => erase(Left, ByToken)
    | (Mac, _, "Delete")
    | (PC, Up, "Delete") => erase(Right, ByToken)
    /* Option on Mac changes the reported character. */
    | (Mac, Up, "ƒ")
    | (PC, Up, "f") => now(Project(SetIndicated(Specific(Fold))))
    | (Mac, Up, "†")
    | (PC, Up, "t") => now(Probe(ToggleStatics))
    | (Mac, Up, "¬")
    | (PC, Up, "l") => now(Project(SetIndicated(ChooseLivelit)))
    | (Mac, Up, "µ") => now(ApplyCompletion(All))
    /* Open DOM key name string; unbound Option/Alt chords fall through. */
    | _ => None
    }
  /* Remaining modifier combinations (e.g. Meta+Alt, Meta+Ctrl) are unbound. */
  | _ => None
  };
};
