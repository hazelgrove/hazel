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
  let by_word = d =>
    switch (k.shift) {
    | Up => now(Move(Local(d, ByToken)))
    | Down => now(Select(Resize(Local(d, BySmart))))
    };
  let erase = (d, size) => now(Destruct(Local(d, size)));
  switch (k) {
  | { key: U(_), _ } => None
  | { key: D(key), sys, shift, meta: Up, ctrl: Up, alt: Up, _ } =>
    switch (sys, shift, key) {
    | (_, _, "ArrowLeft") => move(Local(Left, ByChar))
    | (_, _, "ArrowRight") => move(Local(Right, ByChar))
    | (_, _, "ArrowUp") => move(Vertical(Up, ByChar))
    | (_, _, "ArrowDown") => move(Vertical(Down, ByChar))
    | (PC, _, "Home") => move(Line(Left))
    | (PC, _, "End") => move(Line(Right))
    /* On a Mac plain Home/End scroll without moving the caret. */
    | (Mac, Down, "Home") => move(Start)
    | (Mac, Down, "End") => move(End)
    | (_, Up, "Backspace") => erase(Left, ByChar)
    /* Dedent at the leading-whitespace boundary, plain backspace elsewhere. */
    | (_, Down, "Backspace") => now(AdjustIndent(Left, AtBoundary))
    | (_, _, "Delete") => erase(Right, ByChar)
    | (_, Up, "Escape") => now(Unselect)
    | (_, Up, "F12") => move(Goal(BindingSiteOfIndicatedVar))
    | (_, Down, "Tab") => now(Move(Goal(NextProblem(Left))))
    | (_, _, "Enter") => now(Insert(Token.linebreak))
    | _ when Unicode.length(key) == 1 =>
      /* KeyboardEvent.key for a character is a single grapheme cluster.
         Counting bytes here would silently drop é or 😀. */
      now(Insert(key))
    | _ => None
    }
  | { key: D(key), sys: Mac, shift, meta: Down, ctrl: Up, alt: Up, _ }
  | { key: D(key), sys: PC, shift, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (k.sys, shift, key) {
    | (Mac, _, "ArrowLeft") => move(Line(Left))
    | (Mac, _, "ArrowRight") => move(Line(Right))
    | (Mac, _, "ArrowUp")
    | (PC, _, "Home") => move(Start)
    | (Mac, _, "ArrowDown")
    | (PC, _, "End") => move(End)
    | (Mac, _, "Backspace")
    | (PC, Down, "Backspace") => now(Destruct(Line(Left)))
    | (PC, Up, "Backspace") => erase(Left, ByToken)
    | (PC, Up, "Delete") => erase(Right, ByToken)
    | (PC, _, "ArrowLeft") => by_word(Left)
    | (PC, _, "ArrowRight") => by_word(Right)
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
    | _ => None
    }
  | { key: D(key), sys: Mac, meta: Up, ctrl: Down, alt: Down, _ } =>
    switch (key) {
    | "b"
    | "B" => by_word(Left)
    | "f"
    | "F" => by_word(Right)
    | "Backspace" => erase(Left, ByToken)
    | _ => None
    }
  | { key: D(key), sys, shift, meta: Up, ctrl: Up, alt: Down, _ } =>
    switch (sys, shift, key) {
    | (_, _, "ArrowLeft") => by_word(Left)
    | (_, _, "ArrowRight") => by_word(Right)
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
    | _ => None
    }
  | _ => None
  };
};
