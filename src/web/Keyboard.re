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

/* Keyboard chunkiness. The keyboard favors fine control, so bare
 * Shift+Arrow is always char-level; holding the modifier (Alt/Ctrl)
 * switches to smart rounding. Independent of the mouse setting. */
let kbd_default_chunk: Action.chunkiness = ByChar;
let kbd_modifier_chunk: Action.chunkiness = BySmart;

/* What a key types, if it types anything: one grapheme cluster, which is
 * exactly what KeyboardEvent.key reports for a character key -- named keys
 * ("Shift", "Enter", "ArrowLeft", "F1", "Dead", "Process", ...) are all
 * several clusters long. Counting BYTES here (as this used to) silently
 * dropped every non-ASCII key: `é` is two bytes and `😀` is four. */
let typed = (key: string): option(Action.t) =>
  Unicode.length(key) == 1 ? Some(Insert(key)) : None;

/* Physical key name from KeyboardEvent.code when Option transforms
   KeyboardEvent.key into a composed character (e.g. Option+F reports
   key="ƒ" and code="KeyF"). */
let key_name_of_code = (code: string): option(string) =>
  if (String.length(code) == 4 && String.is_prefix(code, ~prefix="Key")) {
    Some(String.lowercase(String.suffix(code, 1)));
  } else if (String.length(code) == 6
             && String.is_prefix(code, ~prefix="Digit")) {
    Some(String.suffix(code, 1));
  } else {
    switch (code) {
    | "Minus" => Some("-")
    | "Equal" => Some("=")
    | "BracketLeft" => Some("[")
    | "BracketRight" => Some("]")
    | "Backslash" => Some("\\")
    | "Semicolon" => Some(";")
    | "Quote" => Some("'")
    | "Backquote" => Some("`")
    | "Comma" => Some(",")
    | "Period" => Some(".")
    | "Slash" => Some("/")
    | "Space" => Some("space")
    | _ => None
    };
  };

let is_configured_option_shortcut =
    (
      ~overrides: list((string, option(string))),
      ~shift: Key.held,
      ~code: string,
      key: string,
    )
    : bool => {
  let mods =
    switch (shift) {
    | Down => [ShortcutAction.Alt, ShortcutAction.Shift]
    | Up => [ShortcutAction.Alt]
    };
  let names =
    [String.lowercase(key)] @ Option.to_list(key_name_of_code(code));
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
  switch (k) {
  | { key: U(key), _ } =>
    /* Keu-UPpEvents:
       NOTE: Remember that since there is a keyup for every
       keydown, making an update here may trigger an entire
       extra redraw, contingent on model.cutoff */
    switch (key) {
    | _ => None
    }
  | { key: D(key), sys: _, shift, meta: Up, ctrl: Up, alt: Up, _ } =>
    switch (shift, key) {
    | (Up, "ArrowLeft") => now(Move(Local(Left, ByChar)))
    | (Up, "ArrowRight") => now(Move(Local(Right, ByChar)))
    | (Up, "ArrowUp") => now(Move(Vertical(Up, ByChar)))
    | (Up, "ArrowDown") => now(Move(Vertical(Down, ByChar)))
    | (Up, "Home") => now(Move(Line(Left)))
    | (Up, "End") => now(Move(Line(Right)))
    | (Up, "Backspace") => now(Destruct(Local(Left, ByChar)))
    /* dedent at the line's leading-whitespace boundary; plain
       backspace elsewhere (gated in Perform) */
    | (Down, "Backspace") => now(AdjustIndent(Left, AtBoundary))
    | (_, "Delete") => now(Destruct(Local(Right, ByChar)))
    | (Up, "Escape") => now(Unselect(None))
    | (Down, "ArrowLeft") => now(Select(Resize(Local(Left, def))))
    | (Down, "ArrowRight") => now(Select(Resize(Local(Right, def))))
    | (Down, "ArrowUp") => now(Select(Resize(Vertical(Up, def))))
    | (Down, "ArrowDown") => now(Select(Resize(Vertical(Down, def))))
    | (Down, "Home") => now(Select(Resize(Line(Left))))
    | (Down, "End") => now(Select(Resize(Line(Right))))
    | (_, "Enter") => now(Insert(Token.linebreak))
    | _ => typed(key)
    }
  | { key: D(key), sys: Mac, shift: Down, meta: Up, ctrl: Up, alt: Down, _ } =>
    switch (key) {
    | "ArrowLeft" => now(Select(Resize(Local(Left, modif))))
    | "ArrowRight" => now(Select(Resize(Local(Right, modif))))
    | "ArrowUp" => now(Select(Resize(Vertical(Up, modif))))
    | "ArrowDown" => now(Select(Resize(Vertical(Down, modif))))
    | _ =>
      is_configured_option_shortcut(
        ~overrides,
        ~shift=Down,
        ~code=k.code,
        key,
      )
        ? None : typed(key)
    }
  | { key: D(key), sys: Mac, shift: Down, meta: Down, ctrl: Up, alt: Up, _ } =>
    switch (key) {
    | "ArrowLeft" => now(Select(Resize(Line(Left))))
    | "ArrowRight" => now(Select(Resize(Line(Right))))
    | "ArrowUp" => now(Select(Resize(Start)))
    | "ArrowDown" => now(Select(Resize(End)))
    | _ => None
    }
  | { key: D(key), sys: PC, shift: Down, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (key) {
    | "ArrowLeft" => now(Select(Resize(Local(Left, modif))))
    | "ArrowRight" => now(Select(Resize(Local(Right, modif))))
    | "ArrowUp" => now(Select(Resize(Vertical(Up, modif))))
    | "ArrowDown" => now(Select(Resize(Vertical(Down, modif))))
    | "Home" => now(Select(Resize(Start)))
    | "End" => now(Select(Resize(End)))
    | "Backspace" => now(Destruct(Line(Left)))
    | _ => None
    }
  | { key: D(key), sys: Mac, shift: Up, meta: Down, ctrl: Up, alt: Up, _ } =>
    switch (key) {
    | "[" => now(AdjustIndent(Left, Always))
    | "]" => now(AdjustIndent(Right, Always))
    | "Backspace" => now(Destruct(Line(Left)))
    | "ArrowLeft" => now(Move(Line(Left)))
    | "ArrowRight" => now(Move(Line(Right)))
    | "ArrowUp" => now(Move(Start))
    | "ArrowDown" => now(Move(End))
    | _ => None
    }

  | { key: D(key), sys: PC, shift: Up, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (key) {
    | "[" => now(AdjustIndent(Left, Always))
    | "]" => now(AdjustIndent(Right, Always))
    | "Backspace" => now(Destruct(Local(Left, ByToken)))
    | "Delete" => now(Destruct(Local(Right, ByToken)))
    | "ArrowLeft" => now(Move(Local(Left, ByToken)))
    | "ArrowRight" => now(Move(Local(Right, ByToken)))
    | "Home" => now(Move(Start))
    | "End" => now(Move(End))
    | _ => None
    }
  | { key: D(key), sys: Mac, shift: Up, meta: Up, ctrl: Down, alt: Up, _ } =>
    switch (key) {
    | "a" => now(Move(Line(Left)))
    | "e" => now(Move(Line(Right)))
    | _ => None
    }
  | { key: D(key), sys, shift: Up, meta: Up, ctrl: Up, alt: Down, _ } =>
    switch (key) {
    | "Backspace" => now(Destruct(Local(Left, ByToken)))
    | "Delete" => now(Destruct(Local(Right, ByToken)))
    | "ArrowLeft" => now(Move(Local(Left, ByToken)))
    | "ArrowRight" => now(Move(Local(Right, ByToken)))
    | _ =>
      /* Option on a Mac is for typing characters, unless the user bound the
         chord to a shortcut; Alt elsewhere is not */
      switch (sys) {
      | Mac =>
        is_configured_option_shortcut(
          ~overrides,
          ~shift=Up,
          ~code=k.code,
          key,
        )
          ? None : typed(key)
      | PC => None
      }
    }
  | { key: D(key), sys: _, shift: Down, meta: Up, ctrl: Up, alt: Down, _ } =>
    switch (key) {
    | "ArrowLeft" => now(Select(Resize(Local(Left, modif))))
    | "ArrowRight" => now(Select(Resize(Local(Right, modif))))
    | _ => None
    }
  /* The editor claims only the chords above. Every other one, and every
     key-up, must go on to the page and the palette's hotkeys. */
  | _ => None
  };
};
