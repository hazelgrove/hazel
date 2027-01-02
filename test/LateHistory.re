/* There is no randomness in the player. One number chooses the source,
   the keys, the wire messages and the order of the page's actions. */
open Web;
module Edit = Test_EditSequence;

type source =
  | Scratch
  | Documentation(int)
  | Exercise;

[@deriving show({ with_path: false })]
type reply =
  | Ack
  | Partial
  | Final
  | Timeout
  | Failure;

type step =
  | Key(Edit.key)
  | Pin
  | Slider(int)
  | Dynamics
  | ProbeAll
  | Auto(Haz3lcore.AutoProbe.t)
  | Mode(EditorMode.t)
  | Slide(int)
  | Add
  | Delete
  | Cell(int)
  | Check
  | Hear(reply, int)
  | Apply(int)
  | Again(int)
  | Lose(int)
  | Drain;

type t = {
  seed: int,
  source,
  steps: list(step),
};
let slides = Array.of_list(Init.documentation_slides);
let gradebook =
  lazy(
    Array.findi_exn(slides, ~f=(_, (title, _)) =>
      String.equal(title, "B2T2 / Table API / Aggregate / bin")
    )
    |> fst
  );
let rows = "let rows = [(a=1, b=\"x\"), (a=2, b=\"y\")] in\n^^probe(rows)";

let step_name =
  fun
  | Key(k) => Edit.show_key(k)
  | Pin => "pin"
  | Slider(n) => "slider " ++ Int.to_string(n)
  | Dynamics => "evaluation"
  | ProbeAll => "probe all"
  | Auto(m) => "auto " ++ Haz3lcore.AutoProbe.show(m)
  | Mode(m) => "mode " ++ EditorMode.show(m)
  | Slide(n) => "slide " ++ Int.to_string(n)
  | Add => "add"
  | Delete => "delete"
  | Cell(n) => "cell " ++ Int.to_string(n)
  | Check => "check"
  | Hear(msg, n) => show_reply(msg) ++ " " ++ Int.to_string(n)
  | Apply(n) => "apply " ++ Int.to_string(n)
  | Again(n) => "again " ++ Int.to_string(n)
  | Lose(n) => "lose " ++ Int.to_string(n)
  | Drain => "drain";

let show = ({ seed, source, steps }) => {
  let name =
    switch (source) {
    | Scratch => "Scratch"
    | Documentation(i) => fst(slides[i])
    | Exercise => "Exercise"
    };
  Printf.sprintf(
    "history seed %d on %s\n%s",
    seed,
    name,
    List.map(steps, ~f=step_name) |> String.concat(~sep=", "),
  );
};

let key = k => Key(k);
let keys = List.map(~f=key);
let type_ = s => keys(Edit.type_keys(s));
let digit = Key(Edit(Insert("2")));
let paste = s => Key(Edit(Paste(s)));
let at_front = Key(Edit(Move(Start)));

let rows_keys = [
  paste(rows),
  Check,
  at_front,
  ...type_("type else type in [)=>"),
];
let slider = "^^livelit(^slider(50))";
let slider_keys = n => [
  paste(slider),
  Check,
  Hear(Final, 0),
  Slider(n),
  Apply(0),
  Key(Undo),
  Key(Redo),
];

let gradebook_keys = {
  open QCheck.Gen;
  let i = Lazy.force(gradebook);
  let text = snd(slides[i]).backup_text;
  let* at = Edit.point(text);
  let+ there = Edit.point(text);
  type_("type rec ")
  @ keys([
      Edit(Destruct(Local(Right, ByChar))),
      Edit(Insert(Haz3lcore.Token.linebreak)),
      Edit(Insert("}")),
      Edit.shift(Line(Left)),
    ])
  @ type_("fun ")
  @ keys([
      Edit(Copy),
      Edit(Insert("\"")),
      Edit(Format(Preferred)),
      Edit.click(at),
      Edit(Unselect),
      Edit(Move(Local(Right, ByToken))),
      Edit.click(there),
      Undo,
    ]);
};

let programs = [
  "1",
  "let f(n) = n * 2 in f(3); 1",
  "let fib(n) = if n < 2 then n else fib(n - 1) + fib(n - 2) in fib(9); 1",
  "test 1 == 1 end; 1",
  "let f = fun x -> ^^probe(x) in (f(1), f(2))",
  "^slider ",
  "^emotion ",
  ...Edit.projector_starts,
];

let pick =
  QCheck.Gen.(
    oneof_weighted([
      (4, return(0)),
      (3, return(1)),
      (2, int_bound(1000)),
    ])
  );
let worker = {
  QCheck.Gen.(
    oneof_weighted([
      (5, return(Check)),
      (6, map(n => Apply(n), pick)),
      (2, map(n => Again(n), pick)),
      (2, map(n => Lose(n), pick)),
      (1, return(Drain)),
      (
        11,
        {
          let* reply =
            oneof_list([
              Ack,
              Ack,
              Partial,
              Partial,
              Final,
              Final,
              Final,
              Timeout,
              Failure,
            ]);
          let+ n = pick;
          Hear(reply, n);
        },
      ),
    ])
  );
};

/* The random gap can be empty. An action can stay in the queue through
   every remaining edit. */
let interleave = steps => {
  open QCheck.Gen;
  let+ gaps =
    list_size(
      return(List.length(steps)),
      list_size(int_bound(3), worker),
    );
  List.concat_map(List.zip_exn(steps, gaps), ~f=((s, gap)) => [s, ...gap]);
};

let start = {
  QCheck.Gen.(
    oneof_weighted([
      (
        6,
        {
          let+ i = int_bound(Array.length(slides) - 1);
          (Documentation(i), snd(slides[i]).backup_text, []);
        },
      ),
      (
        2,
        {
          let+ keys = gradebook_keys;
          (
            Documentation(Lazy.force(gradebook)),
            snd(slides[Lazy.force(gradebook)]).backup_text,
            keys,
          );
        },
      ),
      (3, return((Scratch, rows, rows_keys))),
      (2, map(n => (Scratch, slider, slider_keys(n)), int_bound(49))),
      (2, return((Exercise, "1", [Cell(0), digit]))),
      (
        9,
        {
          let+ text = oneof_list(programs);
          (Scratch, text, [paste(text)]);
        },
      ),
    ])
  );
};

let block = text => {
  QCheck.Gen.(
    oneof_weighted([
      (12, map(keys, Edit.block(~slides=true, text))),
      (
        5,
        oneof_list([
          [digit],
          [Key(Edit.backspace)],
          [Key(Undo)],
          [Key(Redo)],
          [Pin],
        ]),
      ),
      (
        4,
        oneof_list([
          [Dynamics],
          [Auto(Off)],
          [Auto(Caret)],
          [Auto(All)],
        ]),
      ),
      (3, oneof_list([[Add], [Delete], [Add, digit, Check, Delete]])),
      (
        1,
        oneof_list([
          [Mode(Scratch)],
          [Mode(Documentation)],
          [Mode(Exercises)],
        ]),
      ),
      (2, map(n => [Slide(n)], pick)),
      (2, map(n => [Cell(n)], pick)),
      /* Save a pending run, then overtake it or let it finish on a
         different page state. A pin is historic without being an edit.
         Undoing it has no typing timer to rescue a stranded cell. */
      (1, return([digit, Check, digit, Check, Key(Undo), Drain])),
      (3, return([digit, Check, Pin, Drain, Key(Undo), Drain])),
      (
        2,
        return([
          Check,
          Hear(Final, 0),
          digit,
          Check,
          Hear(Final, 0),
          Apply(0),
          Apply(0),
          Again(1),
        ]),
      ),
    ])
  );
};

let replacement = (first, gap) =>
  [first, ...gap] @ [Key(Edit(Select(All))), first, Drain];

let delivery = QCheck.Gen.oneof_list([[Drain], [Check, Hear(Final, 0)]]);

let gen = {
  open QCheck.Gen;
  let* (source, text, initial) = start;
  let* blocks = list_size(int_range(3, 9), block(text));
  let* steps = interleave(initial @ List.concat(blocks));
  /* Replacing a whole program by its own text moves every report site.
     Keep the first result, or let it wait in the queue across the paste. */
  let+ gap = delivery;
  let steps =
    switch (source, initial, steps) {
    | (Scratch, [Key(Edit(Paste(_))) as first], [_, ...rest]) =>
      replacement(first, gap) @ rest
    /* Only a scratch fixture starting with a single paste can repeat it. */
    | _ => steps
    };
  (source, steps);
};
let from = (gen, seed) => {
  let rand = Stdlib.Random.State.make([|seed|]);
  let (source, steps) = QCheck.Gen.generate1(~rand, gen);
  {
    seed,
    source,
    steps,
  };
};
let draw = from(gen);
let arbitrary = draw =>
  QCheck.make(
    ~print=show,
    ~shrink=
      (history, yield) =>
        QCheck.Shrink.list(history.steps, steps =>
          yield({
            ...history,
            steps,
          })
        ),
    QCheck.Gen.map(draw, QCheck.Gen.int_bound(999_999_999)),
  );

let histories = arbitrary(draw);

/* A short history still moves a report across a completed or queued run. */
let short_histories = {
  open QCheck.Gen;
  let gen = {
    let* n = int_bound(99);
    let+ gap = delivery;
    let program = Printf.sprintf("test %d == 1 end", n);
    (Scratch, replacement(paste(program), gap));
  };
  arbitrary(from(gen));
};
