open Alcotest;
open Haz3lcore;
open Util;

/* Text that stands by itself is read by itself and put in place as one piece
   (Parser.paste_apart). That must give what typing it in gives: the same
   program, but for ids, with the caret in the same place. */

let settle_paste = (~was: Zipper.t, z: Zipper.t): Zipper.t => {
  let z =
    Settle.go(~was, ~settled=fst(z.relatives.siblings), z, ~root=Exp)
    |> Settle.trigger(~root=Exp);
  switch (was.relatives) {
  | { ancestors: [], siblings: ([] | [Grout(_)], [] | [Grout(_)]) } => z
  | _ => Reassociate.preserve_ids(~was, `Paste, z)
  };
};

let typed = (z: Zipper.t, text: string): Zipper.t => {
  let (z_init, _) =
    Selection.is_empty(z.selection)
      ? (z, None)
      : Zipper.normalize_and_destroy_selection(
          z,
          ~replacement=text,
          ~root=Exp,
        );
  Option.value_exn(Parser.to_zipper(~root=Exp, ~zipper_init=z_init, text))
  |> settle_paste(~was=z);
};

/* All there is to a zipper but its ids: the text with its holes and the
   caret, and the form, sort and shards of each tile around and beside it.
   Inside a completed run of whitespace/comments (away from the caret), where
   an unprobed hole stands among secondary pieces is not part of what was
   typed (as in EditingPrelude.holes_first). */
let normalize_trim_holes = (s: Segment.t): Segment.t => {
  let boundary = p => !(Piece.is_secondary(p) || Piece.is_grout(p));
  s
  |> List.group(~break=(p, q) => boundary(p) || boundary(q))
  |> List.concat_map(~f=run => {
       let (holes, rest) = List.partition_tf(run, ~f=Piece.is_grout);
       holes @ rest;
     });
};

let shape = (z: Zipper.t): string => {
  let mark = id => Zipper.has_manual(z, id) ? "@probe" : "";
  let rec seg = (s: Segment.t) =>
    String.concat(~sep=" ", List.map(~f=piece, normalize_trim_holes(s)))
  and piece = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => tile(t.form, t.sort, t.shards, t.children) ++ mark(t.id)
    | Grout(g) =>
      /* Typing a space can make a hole in its place, which is shown as one
         and gives the space back when it is filled. */
      (Poly.equal(g.shape, Grout.Convex) ? "?" : "~")
      ++ (g.spaces > 0 ? Printf.sprintf(" (%d)", g.spaces) : "")
      ++ mark(g.id)
    | Secondary(_) as p =>
      Printf.sprintf("%S", Option.value(Piece.token_of(p), ~default=""))
    | Projector(p) =>
      "projector "
      ++ ProjectorCore.Kind.name(p.kind)
      ++ piece(p.syntax)
      ++ mark(p.id)
    }
  and tile = (form, sort, shards, children) =>
    Printf.sprintf(
      "<%s:%s %s {%s}>",
      Form.show(form),
      Sort.show(sort),
      String.concat(~sep=",", List.map(~f=string_of_int, shards)),
      String.concat(~sep="|", List.map(~f=seg, children)),
    );
  let siblings = ((l, r)) => seg(l) ++ " ^ " ++ seg(r);
  String.concat(
    ~sep="\n   in ",
    [
      siblings(z.relatives.siblings),
      ...List.map(z.relatives.ancestors, ~f=((a: Ancestor.t, sibs)) =>
           tile(
             a.form,
             a.sort,
             fst(a.shards) @ snd(a.shards),
             fst(a.children) @ snd(a.children),
           )
           ++ " "
           ++ siblings(sibs)
         ),
    ],
  );
};

/* The shapes, taken once each: taking one uses up a space that a hole owes. */
type taken = {
  zipper: Zipper.t,
  shape: string,
};

let take = (zipper: Zipper.t): taken => {
  zipper,
  shape: shape(zipper),
};

let same = (a: taken, b: taken): bool =>
  Poly.equal(a.zipper.caret, b.zipper.caret)
  && Selection.is_empty(a.zipper.selection)
  && Selection.is_empty(b.zipper.selection)
  && String.equal(a.shape, b.shape)
  && List.length(a.zipper.refractors.manuals)
  == List.length(b.zipper.refractors.manuals);

let programs =
  Array.append(
    Test_Move.programs,
    [|
      "[]",
      "()",
      "f()",
      "[0]",
      "[0, 1]",
      "(a=1, b=2)",
      "[[1], [], [3]]",
      "let f = fun x -> (x + 1) in f(1)",
      "let xs = [] in case xs | [] => (0) | _ => [1] end",
      "if (a) then [b] else (c, d)",
      "{ let a = [1]; let b = (2); a }",
      "let (a, b) = (1, 2) in [a, b]",
      "let g = fun () -> () in g()",
      "test (1) == [1] end; (2)",
    |],
  );

let words = [|
  "1",
  "2.5",
  "a",
  "B",
  "\"s\"",
  "\"[\"",
  "`l`",
  "# c #",
  "[",
  "]",
  "(",
  ")",
  "[]",
  "()",
  "(1, 2)",
  "[a, 1]",
  "(a=1)",
  "{ let m = 1; let n = 2 }",
  ",",
  ",",
  ",",
  "+",
  "-",
  "!",
  "=",
  "==",
  ":",
  "Int",
  "::",
  "|",
  ";",
  ".",
  "@",
  "^^probe(1)",
  "^^fold(1)",
  "\"",
  "#",
  "?",
  "let x = 1 in",
  "let y",
  "in",
  "fun x -> x",
  "fun",
  "->",
  "=>",
  "if a then b else c",
  "if",
  "then",
  "else",
  "case 1 | 2 => 3 end",
  "case",
  "end",
  "type T = Int in",
|];

let texts = [|
  "1, 2, 3",
  ", 1, 2, 3",
  "1, 2, 3,",
  "1, 2, 3, ",
  ", 1, 2, ",
  ",1,2",
  "1,\n2,\n3",
  ",\n  1,\n  2,\n",
  "\n1,\n2\n",
  "[1], [2]",
  ", [1, 2], [3, 4]",
  "a=1, b=2",
  ", a=1, b=2",
  "let x = 1 in x",
  "case 1 | 2 => 3 end",
  "fun x -> x, fun y -> y",
  "1 + 2 +",
  "let x = 1 in",
|];

/* A text of a few words, with and without blanks between them. */
let text_of = (words': list(int)): string =>
  switch (words') {
  | [n] when n mod 3 != 0 => texts[n / 3 mod Array.length(texts)]
  | _ =>
    String.concat(
      List.map(
        words',
        ~f=n => {
          let k = n / 8;
          let word = words[k mod Array.length(words)];
          switch (n mod 8) {
          | 0 => word
          | 1 => word ++ "\n"
          | 2 => " " ++ word
          | _ => word ++ " "
          };
        },
      ),
    )
  };

/* Steps to a caret, mostly into the forms there are. */
let step = (n: int): Action.t => {
  let d: Direction.t = n mod 2 == 0 ? Left : Right;
  switch (n / 2 mod 4) {
  | 0 => Move(Local(d, ByChar))
  | _ => Move(Local(d, ByToken))
  };
};

let hits = ref(0);
let hits_inside = ref(0);

let as_typing =
  QCheck.Test.make(
    ~name="text put in place as one piece gives what typing it gives",
    ~count=3000,
    QCheck.(
      quad(
        int_bound(Array.length(programs) - 1),
        list_size(Gen.int_range(0, 2), int_bound(1000000)),
        pair(bool, int_bound(20)),
        list_size(Gen.int_range(1, 6), int_bound(1000000)),
      )
      |> set_print(((start, edits, (by_char, steps), text)) =>
           Printf.sprintf(
             "program %d, edits [%s], %d back by %s, text %S",
             start,
             String.concat(~sep="; ", List.map(~f=string_of_int, edits)),
             steps,
             by_char ? "character" : "token",
             text_of(text),
           )
         )
    ),
    ((start, edits, (by_char, steps), text)) => {
      let z =
        String.is_empty(programs[start])
          ? Zipper.init()
          : Option.value_exn(Parser.to_zipper(~root=Exp, programs[start]));
      let actions =
        List.map(~f=Test_RoundtripFuzz.wide_action_of, edits)
        @ List.init(steps, ~f=_ =>
            Action.Move(Local(Left, by_char ? ByChar : ByToken))
          );
      let step_or_report = (stage, f) =>
        try(f()) {
        | e => failwith(stage ++ ": " ++ Exn.to_string(e))
        };
      let z =
        step_or_report("setup", () =>
          List.fold_left(~f=Test_RoundtripFuzz.apply, ~init=z, actions)
        );
      let text = text_of(text);
      switch (
        step_or_report("paste_apart", () =>
          Parser.paste_apart(text, z, ~root=Exp)
        )
      ) {
      | Error(_) => true
      | Ok(pasted) =>
        incr(hits);
        if (!List.is_empty(pasted.relatives.ancestors)) {
          incr(hits_inside);
        };
        let pasted =
          step_or_report("settle_paste", () =>
            take(settle_paste(~was=z, pasted))
          );
        let typed = step_or_report("typed", () => take(typed(z, text)));
        let show_z = z =>
          try(Test_Editing.printer(z)) {
          | e => "<printer raised: " ++ Exn.to_string(e) ++ ">"
          };
        same(typed, pasted)
        || QCheck.Test.fail_reportf(
             "%S into `%s`:\n typed  `%s`\n pasted `%s`\n%s\n%s",
             text,
             show_z(z),
             show_z(typed.zipper),
             show_z(pasted.zipper),
             typed.shape,
             pasted.shape,
           );
      };
    },
  );

let tests = (
  "Paste",
  [
    QCheck_alcotest.to_alcotest(~speed_level=`Quick, as_typing),
    test_case("the law speaks of many pastes", `Quick, () =>
      /* None, if the law was left out of this run. */
      if (hits^ > 0) {
        Printf.printf("Test_Paste: hits=%d hits_inside=%d\n%!", hits^, hits_inside^);
        check(
          bool,
          Printf.sprintf("pastes (hits=%d, inside=%d)", hits^, hits_inside^),
          true,
          hits^ > 300 && hits_inside^ > 100,
        );
      }
    ),
  ],
);
