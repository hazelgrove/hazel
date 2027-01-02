open Haz3lcore;
open Util;
open Poly;

/* A code word is a token, including a single delimiter of a form.
   In quoted text, read the runs of letters, digits and underscores. */
let word = (token, pos) => {
  let chars = Unicode.to_array(token);
  let n = Array.length(chars);
  switch (chars[0]) {
  | "\""
  | "#"
  | "`" =>
    let letter = i => {
      let c = chars[i].[0];
      Char.is_alphanum(c) || c == '_' || Char.to_int(c) >= 128;
    };
    let rec left = i => i > 1 && letter(i - 1) ? left(i - 1) : i;
    let rec right = i => i < n - 1 && letter(i) ? right(i + 1) : i;
    (left(pos), right(pos));
  | _ => (0, n)
  };
};

let rec spellings = (seg: Segment.t) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Grout(_) => []
    | Tile({ children: [_, ..._], _ }) => spellings(Piece.disassemble(p))
    | Tile(_)
    | Secondary(_)
    | Projector(_) => [(Piece.id(p), Piece.token_of(p))]
    }
  );

/* Reach a caret as an arrow key would, including in a shard or after
   a projector. Draw from the interiors so both directions get a cut. */
let interiors = z => {
  let rec go = (found, z: Zipper.t) => {
    let found =
      switch (z.caret, Zipper.generalized_neighbor(Right, z)) {
      | (Inner(i), Some(p)) =>
        let t = Option.value_exn(Piece.token_of(p));
        let (lo, hi) = word(t, i + 1);
        lo < i + 1 && i + 1 < hi
          ? [(z, i + 1 - lo, hi - i - 1), ...found] : found;
      | _ => found
      };
    switch (Move.by_char(Right, z)) {
    | Some(next) => go(found, next)
    | None => found
    };
  };
  go([], Move.to_start(Move.unselect_at_focus(z)));
};

let check = ((z: Zipper.t, left, right), d: Direction.t) => {
  let before = Test_Editing.text_at_caret(z);
  let (l, r) =
    switch (StringUtil.plain_split(before, "¦")) {
    | [l, r] => (l, r)
    | _ => failwith(before)
    };
  let expected =
    d == Left
      ? fst(Unicode.split_nth(l, Unicode.length(l) - left)) ++ "¦" ++ r
      : l ++ "¦" ++ snd(Unicode.split_nth(r, right));
  let a = Action.Destruct(Local(d, ByToken));
  let fail = msg =>
    QCheck.Test.fail_reportf(
      "%s in %s, expected %s, %s",
      Action.show(a),
      before,
      expected,
      msg,
    );
  let after =
    switch (Test_Editing.perform_one(a, z)) {
    | Ok(result) => result
    | Error(err) => fail(Action.Failure.show(err))
    };
  let actual = Test_Editing.text_at_caret(after);
  if (actual != expected) {
    fail("got " ++ actual);
  };
  /* Re-lexing can combine neighbors into one token (e.g. = and -)
     or split an operator, and breaking a multi-shard form releases its
     other shards with fresh ids (Segment.set_free). Compare unchanged
     tokens of other pieces from each end. */
  let edited_id =
    Zipper.generalized_neighbor(Right, z) |> Option.map(~f=Piece.id);
  let rec unchanged = (xs, ys) =>
    switch (xs, ys) {
    | ([(i, t), ...xs], [(j, u), ...ys]) when t == u =>
      if (i != j && !Option.equal(Id.equal, Some(i), edited_id)) {
        fail("lost the id of " ++ Option.value(t, ~default="a projector"));
      };
      unchanged(xs, ys);
    | _ => ()
    };
  let xs = spellings(Zipper.zip(z));
  let ys = spellings(Zipper.zip(after));
  unchanged(xs, ys);
  unchanged(List.rev(xs), List.rev(ys));
  if (z.refractors.manuals != after.refractors.manuals) {
    fail("changed probes");
  };
};

let programs = [|
  "let total = 123 in total + 1",
  "x abc",
  "x+abc",
  "x=>>y",
  "^^fold(x)&&yz",
  "test 1 end",
  "test 1 xend",
  "test 1 endx",
  "if x then y else z",
  "case xyz | Some(foo) => foo | None => 1 end",
  "type T = [Int] in fun (xs : T) -> xs",
  "{ let number = 11; type Pair = (Int, Int) }",
  "x + \"hi there, now!\"",
  "x #a word\nseveral words# + 123",
  "(`the label`=somebody)",
  "^^probe(100) + ^^fold(foo) + variable",
  "let long_name = 123.45 in \"café tea\"",
|];

let law =
  QuickAndSlow.law(
    ~quick=40,
    ~count=600,
    "deleting inside a word stops at its edge and preserves everything else",
    QCheck.pair(
      Test_RoundtripFuzz.edits_of(programs),
      QCheck.int_bound(1000),
    ),
    (((start, _, _) as edits, n)) => {
      let z =
        n mod 2 == 0
          ? Test_Editing.parse_text(programs[start])
          : snd(
              Test_RoundtripFuzz.edited(
                programs,
                ~edit=k => [Test_RoundtripFuzz.wide_action_of(k)],
                edits,
              ),
            );
      let choices = interiors(z);
      QCheck.assume(!List.is_empty(choices));
      let pick = List.nth_exn(choices, n / 2 mod List.length(choices));
      check(pick, Left);
      check(pick, Right);
      true;
    },
  );

let tests = ("Editing.DeleteWord", law);
