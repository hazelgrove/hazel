open Haz3lcore;
open DefinitionExamples;
open Test_ItemCompletionLaw;
module Draw = Test_DrawingLaw;

/* Keep the last syntax through every key. Each edit must change the
   text and each selection must cover something. */
let act = (state, key) => {
  let (z, s) as next = Draw.step(~root=Exp, state, key);
  switch (key) {
  | Select(_) =>
    require("selected text", !String.is_empty(Order.selected(z)))
  | Move(_) => ()
  | Insert(_)
  | Paste(_)
  | Destruct(_) =>
    require(
      "edit changed the definition: " ++ Action.show(key),
      !
        String.equal(
          Order.print(s.segment),
          Order.print(snd(state).segment),
        ),
    )
  /* A new action needs its own postcondition in this fixture. */
  | _ =>
    Alcotest.fail(
      "unexpected action in a definition edit " ++ Action.show(key),
    )
  };
  next;
};

let start = z => Draw.follow(~root=Exp, z, []);
let after = (z, token) => {
  let p = before_token(z, token);
  act(
    start(z),
    Move(
      Point(
        {
          ...p,
          col: p.col + String.length(token),
        },
        None,
      ),
    ),
  );
};
let contains = ((_, s: CachedSyntax.t), token) =>
  !List.is_empty(Test_Editing.find_tiles_by_label([token], s.segment));

let cases = n => {
  QCheck.Gen.(
    QCheck.make(
      {
        let+ row = int_bound(n - 1)
        and+ digit = int_bound(9);
        (n, row, Int.to_string(digit));
      },
      ~print=((n, row, digit)) =>
      Printf.sprintf("row %d of %d, digit %s", row, n, digit)
    )
  );
};

/* Two rows leave a neighbour to retain on a quick edit. In full,
   three rows allow an interior edit and 160 test a long definition. */
let short_rows = QuickAndSlow.is_quick_run ? 2 : 3;
let both_sizes = (name, holds) =>
  QuickAndSlow.law(
    ~quick=1,
    ~count=1,
    ~slow_cases=cases(160),
    name,
    cases(short_rows),
    holds,
  );

/* Jump to a numeral anywhere in a long definition. A digit, deletion
   and an open parenthesis must each agree with a fresh reading and drawing. */
let inside = (i, (n, row, digit)) => {
  let (name, _, text) = List.nth_exn(definitions(n), i);
  let token = literal(row);
  let at = after(AtOnce.zipper(text), token);
  let typed = act(at, Insert(digit));
  require("edited the chosen numeral", contains(typed, token ++ digit));
  if (n == short_rows && String.equal(name, "local-case")) {
    ignore(act(typed, Paste("let y = 2 in\ny")));
  } else {
    let deleted = act(typed, Destruct(Local(Left, ByChar)));
    require("restored the numeral", contains(deleted, token));
    ignore(act(deleted, Insert("(")));
  };
  true;
};

/* Wrapping just the first keyword leaves its other shards far apart. */
let wrap = text => {
  let at =
    act(
      start(AtOnce.zipper(text)),
      Move(Point(Util.Point.mk(~row=0, ~col=0), None)),
    );
  let range = act(at, Select(Resize(Local(Right, ByToken))));
  let selected = Order.selected(fst(range));
  require(
    "wrapped the keyword",
    String.equal(selected, "let") || String.equal(selected, "module"),
  );
  ignore(act(range, Insert("(")));
};

let point = (row, col) => Util.Point.mk(~row, ~col);
let select = (row, col) =>
  Action.Select(PointToPoint((point(3, 2), point(row, col))));

/* Retain both enclosing module heads while changing the function body. */
let nested = (edit, (n, row, digit)) => {
  let text =
    "module M = {\nmodule N = {\n" ++ member(n) ++ ";\nlet g = 1\n}\n} in 0";
  let z = AtOnce.zipper(text);
  let at = (row, col) =>
    act(start(z), Move(Point(point(row, col), None)));
  let number = literal(row);
  switch (edit) {
  | `Head =>
    let x = "x" ++ Int.to_string(row);
    let next = act(after(z, x), Insert(digit));
    require("changed the local name", contains(next, x ++ digit));
  | `Unfinished =>
    let next = act(after(z, number), Destruct(Local(Left, ByToken)));
    require("deleted a value", !contains(next, number));
  | `Broken =>
    let row = n + 2;
    let col = String.length(List.nth_exn(String.split_lines(text), row));
    let next = act(at(row, col), Insert(digit));
    require("changed the last in", contains(next, "in" ++ digit));
  | `Comment =>
    ignore(act(act(at(n + 5, 0), Insert("#")), Insert(digit)))
  | `Replace =>
    let short = act(act(start(z), select(n + 3, 3)), Insert(digit));
    require("removed the locals", !contains(short, number));
    let again = act(act(short, select(3, 3)), Paste(local_body(n)));
    require("restored the locals", contains(again, number));
  };
  true;
};

let tests = (
  "DefinitionEdits",
  List.concat_mapi(definitions(short_rows), ~f=(i, (name, _, text)) =>
    [
      Alcotest.test_case("wrap the first keyword of a " ++ name, `Quick, () =>
        wrap(text)
      ),
      ...both_sizes("edit inside one " ++ name, inside(i)),
    ]
  )
  @ List.concat_map(
      [
        (`Head, "edit a local head"),
        (`Unfinished, "leave a local definition unfinished"),
        (`Broken, "turn the last in into a name"),
        (`Comment, "comment on the closing line"),
        (`Replace, "replace a chain and restore it"),
      ],
      ~f=((edit, name)) =>
      both_sizes(name ++ " inside two modules", nested(edit))
    ),
);
