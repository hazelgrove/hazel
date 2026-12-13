/* Does an edit keep the ids of the tiles it does not change? And does the token an edit changes keep its own?
 *
 * Hazel report 98 (section 5) reads from the code that it does: typing into a token, or deleting a character from it,
 * rewrites the token under its own id (Insert.replace_shard, adjacent_monotile_or_new_id); deleting a token hands its id
 * to the hole left behind (Destruct.capture); typing into a hole takes the hole's id (Insert.preserve_grout_id). If that
 * holds, a tile's id is a stable name for a place in the program, the kind of name an incremental engine such as Adapton
 * needs.
 *
 * This drives seeded random edit sequences (moves, typed characters, deletions) through the editor's own actions and,
 * after each action, matches the old tiles with the new by their labels, in order (a longest common subsequence).
 *
 * The property, asserted: an action mints no more new ids than it makes new tiles. A tile that survives an action with
 * its label unchanged keeps its id. (Matching by label is ambiguous where two tiles share a label, so the property
 * counts rather than pairs: the ids new after the action are at most the tiles the matching could not pair.)
 *
 * Measured, and printed for the report: of the actions that change exactly one token's text, how many keep that
 * token's id. */
open Haz3lcore;

let rec tiles_of_segment = (seg: Segment.t): list((Id.t, string)) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) => [
        (t.id, String.concat(~sep=" ", Tile.label(t))),
        ...List.concat_map(t.children, ~f=tiles_of_segment),
      ]
    | _ => []
    }
  );

let tiles = (z: Zipper.t): list((Id.t, string)) =>
  tiles_of_segment(Zipper.unselect_and_zip(z));

/* the pairs (i, j) of a longest common subsequence of a and b, by label */
let lcs_pairs = (a: array(string), b: array(string)): list((int, int)) => {
  let n = Array.length(a);
  let m = Array.length(b);
  let t = Array.init(n + 1, ~f=_ => Array.create(~len=m + 1, 0));
  for (i in n - 1 downto 0) {
    for (j in m - 1 downto 0) {
      t[i][j] =
        String.equal(a[i], b[j])
          ? t[i + 1][j + 1] + 1 : max(t[i + 1][j], t[i][j + 1]);
    };
  };
  let rec walk = (i, j, acc) =>
    if (i >= n || j >= m) {
      List.rev(acc);
    } else if (String.equal(a[i], b[j])) {
      walk(i + 1, j + 1, [(i, j), ...acc]);
    } else if (t[i + 1][j] >= t[i][j + 1]) {
      walk(i + 1, j, acc);
    } else {
      walk(i, j + 1, acc);
    };
  walk(0, 0, []);
};

let programs = [
  "let x = 5 in let y = 10 in x + y",
  "let f = fun a -> a * 2 in f(3) + f(4)",
  "let total = 1 + 2 + 3 in let avg = total / 3 in (total, avg)",
  "case [1, 2, 3] | [] => 0 | h :: t => h end",
  "let s = \"hi\" in let n = 42 in if n > 10 then s else \"lo\"",
];

let alphabet = ["a", "b", "x", "1", "2", " ", "+", "("];

let random_action = (st: Random.State.t): Action.t =>
  switch (Random.State.int(st, 10)) {
  | 0
  | 1
  | 2 => Move(Local(Left, ByChar))
  | 3
  | 4
  | 5 => Move(Local(Right, ByChar))
  | 6
  | 7 =>
    Insert(
      List.nth_exn(alphabet, Random.State.int(st, List.length(alphabet))),
    )
  | _ => Destruct(Local(Left, ByChar))
  };

type tally = {
  mutable actions: int,
  mutable edits: int,
  mutable unchanged_tiles: int,
  mutable new_ids: int,
  mutable unpaired_new_tiles: int,
  mutable violations: int,
  mutable one_token_edits: int,
  mutable one_token_kept: int,
};

let check_step = (tl: tally, before, after) => {
  let a = Array.of_list(List.map(before, ~f=snd));
  let b = Array.of_list(List.map(after, ~f=snd));
  let pairs = lcs_pairs(a, b);
  let old_ids = Id.Set.of_list(List.map(before, ~f=fst));
  let new_ids = List.count(after, ~f=((id, _)) => !Id.Set.mem(old_ids, id));
  let unpaired = List.length(after) - List.length(pairs);
  tl.unchanged_tiles = tl.unchanged_tiles + List.length(pairs);
  tl.new_ids = tl.new_ids + new_ids;
  tl.unpaired_new_tiles = tl.unpaired_new_tiles + unpaired;
  if (new_ids > unpaired) {
    tl.violations = tl.violations + 1;
  };
  /* exactly one token's text changed, the tiles otherwise the same: did it keep its id? */
  if (List.length(before) == List.length(after)
      && List.length(pairs) == List.length(before)
      - 1) {
    let paired_new = Int.Set.of_list(List.map(pairs, ~f=snd));
    let j =
      List.find_exn(List.init(List.length(after), ~f=Fn.id), ~f=j =>
        !Set.mem(paired_new, j)
      );
    let paired_old = Int.Set.of_list(List.map(pairs, ~f=fst));
    let i =
      List.find_exn(List.init(List.length(before), ~f=Fn.id), ~f=i =>
        !Set.mem(paired_old, i)
      );
    tl.one_token_edits = tl.one_token_edits + 1;
    if (Id.equal(
          fst(List.nth_exn(before, i)),
          fst(List.nth_exn(after, j)),
        )) {
      tl.one_token_kept = tl.one_token_kept + 1;
    };
  };
};

let experiment = () => {
  let tl = {
    actions: 0,
    edits: 0,
    unchanged_tiles: 0,
    new_ids: 0,
    unpaired_new_tiles: 0,
    violations: 0,
    one_token_edits: 0,
    one_token_kept: 0,
  };
  List.iteri(programs, ~f=(pi, text) =>
    for (seq in 0 to 39) {
      let st = Random.State.make([|pi, seq|]);
      let z = ref(Test_Editing.parse_text(text));
      for (_ in 1 to 40) {
        let a = random_action(st);
        switch (Test_Editing.perform_one(a, z^)) {
        | Ok(z') =>
          tl.actions = tl.actions + 1;
          let before = tiles(z^);
          let after = tiles(z');
          if (!Poly.equal(List.map(before, ~f=snd), List.map(after, ~f=snd))
              || !
                   Poly.equal(
                     List.map(before, ~f=fst),
                     List.map(after, ~f=fst),
                   )) {
            tl.edits = tl.edits + 1;
            check_step(tl, before, after);
          };
          z := z';
        | Error(_) => ()
        };
      };
    }
  );
  print_endline(
    Printf.sprintf(
      "ID-PERSISTENCE actions=%d edits=%d unchanged_tiles=%d new_ids=%d unpaired_new_tiles=%d violations=%d one_token_edits=%d one_token_kept=%d",
      tl.actions,
      tl.edits,
      tl.unchanged_tiles,
      tl.new_ids,
      tl.unpaired_new_tiles,
      tl.violations,
      tl.one_token_edits,
      tl.one_token_kept,
    ),
  );
  () =>
    Alcotest.(check(int))(
      "no action mints more new ids than it makes new tiles",
      0,
      tl.violations,
    );
};

/* (run when the test program starts, outside Alcotest's capture of a test's output, so the tally reaches CI's log) */
let result = experiment();

let tests = (
  "IdPersistence",
  [
    Alcotest.test_case(
      "random edits keep the ids of unchanged tiles", `Quick, () =>
      result()
    ),
  ],
);
