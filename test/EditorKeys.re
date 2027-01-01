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
      /* The text field models just these motions. Any other command
         needs its own reference rule before it can enter this pool. */
      | _ => None,
  );
let deletes =
  List.filter(
    commands,
    ~f=
      fun
      /* Only Destruct carries the deletion instruction used by the
         field oracle, even when another command can also remove text. */
      | Destruct(_) => true
      | _ => false,
  );
let local_deletes = d =>
  List.filter(
    deletes,
    ~f=
      fun
      /* Only Local specifies a chunk to remove on the requested side.
         Line and any other targets are outside that comparison. */
      | Destruct(Local(side, _)) => Util.Direction.equal(side, d)
      | _ => false,
  );
let selections =
  List.filter(
    commands,
    ~f=
      fun
      /* These range builders can start from the caret alone. Keep any
         other command out until it can supply that same precondition. */
      | Select(Resize(_) | All | Smart(_) | Term(_) | Tile(_)) => true
      | _ => false,
  );
let brackets = List.filter(Form.delims, ~f=Token.is_opening_bracket);
let quotes = List.filter(characters, ~f=Token.is_string_or_comment_delim);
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
let (inserts, tools) =
  List.partition_tf(
    commands,
    ~f=
      fun
      /* Insert is the literal key in a walk. Every other action goes
         in the command pool even if it can also insert text. */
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
      /* This pool tests the two operations on the existing endpoints,
         swapping them and naming one. Other gestures have separate draws. */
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
/* Drop chunks anywhere, down to individual keys. Do the same inside
   pasted text so an entire source file need not be a single step. */
let deletions = (xs, yield) => {
  let rec chunks = width =>
    if (width > 0) {
      let rec drop = (before, after) =>
        if (!List.is_empty(after)) {
          let (chunk, rest) = List.split_n(after, width);
          yield(List.rev_append(before, rest));
          drop(List.rev_append(chunk, before), rest);
        };
      drop([], xs);
      chunks(width / 2);
    };
  chunks(List.length(xs));
};

let shrink = (~paste, ~of_paste, keys, yield) => {
  deletions(keys, yield);
  let pasted = (key, give) =>
    switch (paste(key)) {
    | Some(s) =>
      let lines = String.split(s, ~on='\n');
      if (List.length(lines) > 1) {
        deletions(lines, ls =>
          give(of_paste(String.concat(~sep="\n", ls)))
        );
      };
      if (String.length(s) <= 200) {
        deletions(Token.to_list(s), cs =>
          give(of_paste(String.concat(cs)))
        );
      };
    | None => ()
    };
  QCheck.Shrink.list_elems(pasted, keys, yield);
};

let shrink_actions =
  shrink(
    ~paste=
      fun
      /* Only Paste supplies clipboard contents. Strings in any other
         action belong to that action and must survive paste shrinking. */
      | Action.Paste(s) => Some(s)
      | _ => None,
    ~of_paste=s =>
    Action.Paste(s)
  );

let walk = (~min, ~max, draw) =>
  QCheck.make(
    ~print=QCheck.Print.list(Action.show),
    ~shrink=shrink_actions,
    QCheck.Gen.(map(List.concat, list_size(int_range(min, max), draw))),
  );

/* A plain text field has no structural rounding. */
let text_deletes =
  List.filter(
    deletes,
    ~f=
      fun
      | Destruct(d) =>
        switch (d) {
        | Local(_, ByChar | ByToken)
        | Line(_) => true
        | Local(_, BySmart) => false
        }
      /* The pool is drawn from deletes, so only Destruct can occur. */
      | _ => false,
  );
let horizontal =
  List.filter(
    moves,
    ~f=
      fun
      | Start
      | End
      | Line(_)
      | Local(_) => true
      | Vertical(_)
      | Point(_)
      | Goal(_) => false,
  );

/* These gestures need an existing tile or projector on the page. */
let on_tile = id =>
  Action.[
    Move(Goal(TileId(id))),
    Select(Tile(Id(id, Left))),
    Select(Term(Id(id, Right))),
    Unselect,
    ApplyCompletion(One(id)),
  ];

let in_text_area =
  Action.[
    Project(NewlineInString),
    Project(Focus(0, TextArea, Some(Left))),
    Project(Escape(0, Left)),
    Project(Focus(0, TextArea, Some(Right))),
    Project(Escape(0, Right)),
    Project(JoinTextLines(0, 3, 3, Left)),
  ];

let on_probe =
  Action.[
    Project(Focus(0, Probe, None)),
    Project(SampleFocus(SetIndex(0))),
    Project(SampleFocus(Reset)),
    Project(EscapeToLineEnd(0, Probe)),
  ];
