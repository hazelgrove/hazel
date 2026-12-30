open Haz3lcore;

/* Ask the keyboard on both platforms. Include each resulting action once,
   even when several shortcuts mean the same thing. */
let characters =
  List.init(95, ~f=i => String.of_char(Char.of_int_exn(32 + i)))
  @ ["é", "λ", "😀", "é", "👩‍💻", "ƒ", "†", "¬", "µ"];

let named = [
  "ArrowLeft",
  "ArrowRight",
  "ArrowUp",
  "ArrowDown",
  "Home",
  "End",
  "Backspace",
  "Delete",
  "Escape",
  "F12",
  "Tab",
  "Enter",
];

let keyboard = {
  let events = (sys, mask) => {
    let held = bit => Util.Key.(mask land bit == 0 ? Up : Down);
    List.filter_map(characters @ named, ~f=key =>
      Web.Keyboard.handle_key_event({
        key: D(key),
        code: key,
        sys,
        shift: held(1),
        meta: held(2),
        ctrl: held(4),
        alt: held(8),
      })
    );
  };
  List.concat_map(Util.Key.[Mac, PC], ~f=sys =>
    List.concat_map(List.range(0, 16), ~f=events(sys))
  )
  |> List.stable_dedup(~compare=Poly.compare);
};

let directions = Util.Direction.[Left, Right];

/* Palette, mouse and editor commands that don't have a keydown binding.
   Tab, clipboard contents and history need the page (Test_EditSequence).
   Call stacks, ids and projector model updates aren't keyboard inputs. */
let commands = {
  let by_side =
    List.concat_map(directions, ~f=d =>
      Action.[
        Select(Smart(2, d)),
        Select(Smart(3, d)),
        Select(SetFocus(d)),
        Select(Resize(Local(d, ByToken))),
        Move(Goal(Hole(d))),
        Destruct(Local(d, BySmart)),
        Project(Focus(0, TextArea, Some(d))),
      ]
    );
  let projectors =
    List.map(ProjectorCore.Kind.all, ~f=k =>
      Action.Project(SetIndicated(Specific(k)))
    );
  let extra =
    Action.[
      Copy,
      Cut,
      Reparse,
      Select(ToggleFocus),
      Select(Tile(Current)),
      Move(Goal(NextProblem(Right))),
      Put_down,
      ApplyCompletion(Next),
      Buffer(Accept),
      Buffer(Clear),
      Introduce,
      Probe(RemoveAll),
      Project(RemoveIndicated),
      Project(NewlineInString),
      Format(Indent),
      Format(Spacing),
      ToggleLineComment,
    ];
  List.stable_dedup(
    keyboard @ by_side @ projectors @ extra,
    ~compare=Poly.compare,
  );
};

let moves =
  List.filter_map(
    commands,
    ~f=
      fun
      | Move((Start | End | Line(_) | Vertical(_) | Local(_)) as m) =>
        Some(m)
      | _ => None,
  );
let deletes =
  List.filter(
    commands,
    ~f=
      fun
      | Destruct(_) => true
      | _ => false,
  );
let local_deletes = d =>
  List.filter(
    deletes,
    ~f=
      fun
      | Destruct(Local(side, _)) => Util.Direction.equal(side, d)
      | _ => false,
  );
let selections =
  List.filter(
    commands,
    ~f=
      fun
      | Select(Resize(_) | All | Smart(_) | Term(_) | Tile(_)) => true
      | _ => false,
  );
let brackets = List.filter(Form.delims, ~f=Token.is_opening_bracket);
let quotes = ["#", "\"", "`"];
let wraps = brackets @ quotes;
let fragments =
  Form.delims @ ["x", "a", "1", "12", " ", "\n", "?", "# note #"] @ quotes;
let projected = [
  "^^probe()",
  "^^probe(1)",
  "^^statics(1)",
  "^^slider(3)",
  "^^fold(1)",
];
let code = [
  "1",
  "()",
  "Int",
  "Int -> Int",
  "1 : Int",
  "(1 : A + B)",
  "1 : {let x : Int; type t = Int}",
  "{let x = 1; type t = Int}",
  "type t = Int in 1",
  "\"a b\"",
];
let commented_module = "module M = {let x = 1; # note #\nlet y = x} in M.y";
let pastes = code @ ["a\r\nb", "# unfinished", "# a #\nx", commented_module];

/* Keep short walks mostly typing, with extra chances to make a hole,
   cross a delimiter or break a line. */
let inserts =
  List.filter(
    commands,
    ~f=
      fun
      | Insert(_) => true
      | _ => false,
  );
let character = {
  QCheck.Gen.(
    oneof_weighted([
      (4, oneof_list(inserts)),
      (
        3,
        oneof_list(
          List.map(
            [" ", "\n", "#", ";", "?", "=", ":", "x", "1", ...brackets], ~f=s =>
            Action.Insert(s)
          ),
        ),
      ),
    ])
  );
};
let motion =
  QCheck.Gen.map(m => Action.Move(m), QCheck.Gen.oneof_list(moves));
let selection = QCheck.Gen.oneof_list(selections);
let plain =
  QCheck.Gen.oneof_weighted([
    (6, character),
    (2, motion),
    (1, QCheck.Gen.oneof_list(deletes)),
  ]);
let tools =
  List.filter(
    commands,
    ~f=
      fun
      | Insert(_) => false
      | _ => true,
  );
let action = (~projected_pastes=true, ()) => {
  open QCheck.Gen;
  let paste = oneof_list(projected_pastes ? pastes @ projected : pastes);
  oneof_weighted([
    (4, plain),
    (2, selection),
    (1, map(s => Action.Paste(s), paste)),
    (4, oneof_list(tools)),
  ]);
};

let focus =
  List.filter(
    commands,
    ~f=
      fun
      | Select(ToggleFocus | SetFocus(_)) => true
      | _ => false,
  );

let typed = (s: string): list(Action.t) =>
  Token.to_list(s) |> List.map(~f=c => Action.Insert(c));

/* A whole word sometimes. Shrink the individual keys, even inside it. */
let burst =
  QCheck.Gen.(
    oneof_weighted([
      (6, map(a => [a], action())),
      (1, map(typed, oneof_list(fragments))),
    ])
  );
let walk = (~min, ~max, draw) =>
  QCheck.make(
    ~print=QCheck.Print.list(Action.show),
    ~shrink=QCheck.Shrink.list,
    QCheck.Gen.(map(List.concat, list_size(int_range(min, max), draw))),
  );

/* A plain text field has no structural rounding. */
let text_deletes =
  List.filter(
    deletes,
    ~f=
      fun
      | Destruct(Local(_, BySmart)) => false
      | _ => true,
  );
let horizontal =
  List.filter(
    moves,
    ~f=
      fun
      | Vertical(_) => false
      | _ => true,
  );
