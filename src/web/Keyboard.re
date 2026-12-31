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

let is_configured_option_shortcut = (~overrides, ~code, mods, key) => {
  let names = [key] @ Option.to_list(Key.name_of_code(code));
  let chords = List.map(~f=ShortcutAction.S.string_of_chord(mods), names);
  List.exists(ShortcutAction.all, ~f=action =>
    ShortcutAction.hotkey(~overrides, action)
    |> Option.exists(~f=hotkey =>
         List.exists(chords, ~f=String.Caseless.equal(hotkey))
       )
  );
};

/* Keys fixed in the code editor. One handled here never reaches the command
   palette's hotkeys, so an action whose key the user can rebind must not have
   that key here: ShortcutAction and the Shortcuts slide would no longer
   decide it. */
let handle_key_event =
    (~overrides: list((string, option(string)))=[], k: Key.t)
    : option(Action.t) => {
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
  | (_, Some(([Meta], "s"))) => now(Format(Preferred))
  | (_, Some(([Meta] | [Meta, Shift], "["))) =>
    now(AdjustIndent(Left, Always))
  | (_, Some(([Meta] | [Meta, Shift], "]"))) =>
    now(AdjustIndent(Right, Always))
  | (Mac, Some(([Meta2], "a"))) => now(Move(Line(Left)))
  | (Mac, Some(([Meta2], "e"))) => now(Move(Line(Right)))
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
  | (Mac, Some(([Alt], "Backspace")))
  | (PC, Some(([Meta2], "Backspace")))
  | (PC, Some(([Meta], "Backspace"))) =>
    now(Destruct(Local(Left, ByToken)))
  | (Mac, Some(([Alt], "Delete")))
  | (PC, Some(([Meta2], "Delete")))
  | (PC, Some(([Meta], "Delete"))) =>
    now(Destruct(Local(Right, ByToken)))
  | (Mac, Some(([Alt], "ArrowLeft")))
  | (PC, Some(([Meta2], "ArrowLeft")))
  | (PC, Some(([Meta], "ArrowLeft"))) => now(Move(Local(Left, ByToken)))
  | (Mac, Some(([Alt], "ArrowRight")))
  | (PC, Some(([Meta2], "ArrowRight")))
  | (PC, Some(([Meta], "ArrowRight"))) =>
    now(Move(Local(Right, ByToken)))
  | (Mac, Some(([Alt, Shift], "ArrowLeft")))
  | (PC, Some(([Meta2, Shift], "ArrowLeft")))
  | (PC, Some(([Meta, Shift], "ArrowLeft"))) =>
    now(Select(Resize(Local(Left, modif))))
  | (Mac, Some(([Alt, Shift], "ArrowRight")))
  | (PC, Some(([Meta2, Shift], "ArrowRight")))
  | (PC, Some(([Meta, Shift], "ArrowRight"))) =>
    now(Select(Resize(Local(Right, modif))))
  | (Mac, Some(([Alt, Shift], "ArrowUp")))
  | (PC, Some(([Meta, Shift], "ArrowUp"))) =>
    now(Select(Resize(Vertical(Up, modif))))
  | (Mac, Some(([Alt, Shift], "ArrowDown")))
  | (PC, Some(([Meta, Shift], "ArrowDown"))) =>
    now(Select(Resize(Vertical(Down, modif))))
  | (Mac, Some((([Alt] | [Alt, Shift]) as mods, key)))
      when is_configured_option_shortcut(~overrides, ~code=k.code, mods, key) =>
    None
  | _ when Key.types_character(k) =>
    /* Preserve the original grapheme, unless Option names a configured action. */
    switch (k.key) {
    | D(text) => now(Insert(text))
    | U(_) => None
    }
  | _ => None
  };
};
