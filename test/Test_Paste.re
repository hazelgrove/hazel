open Alcotest;
open Haz3lcore;
open Util;

/* Text that stands by itself is read by itself and put in place as one piece
   (Parser.paste_apart). That must give what typing it in gives: the same
   text, the same pieces (up to ids and hole placement within a secondary run),
   the same caret, and the same probes. */

/* --- Comparison helpers --- */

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

/* Inside a run of whitespace/comments away from the caret, where an unprobed
   hole sits among secondary pieces is not part of what was typed (as in
   EditingPrelude.holes_first). */
let normalize_trim_holes = (s: Segment.t): Segment.t => {
  let boundary = p => !(Piece.is_secondary(p) || Piece.is_grout(p));
  s
  |> List.group(~break=(p, q) => boundary(p) || boundary(q))
  |> List.concat_map(~f=run => {
       let (holes, rest) = List.partition_tf(run, ~f=Piece.is_grout);
       holes @ rest;
     });
};

/* All there is to a zipper but its ids: the text with its holes, owed spaces,
   probes, caret, and the form, sort and shards of each tile around and beside
   it. */
let shape = (z: Zipper.t): string => {
  let mark = id => Zipper.has_manual(z, id) ? "@probe" : "";
  let rec seg = (s: Segment.t) =>
    String.concat(~sep=" ", List.map(~f=piece, normalize_trim_holes(s)))
  and piece = (p: Piece.t) =>
    switch (p) {
    | Tile(t) => tile(t.form, t.sort, t.shards, t.children) ++ mark(t.id)
    | Grout(g) =>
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
           ++ mark(a.id)
           ++ " "
           ++ siblings(sibs)
         ),
    ],
  );
};

let printed_text = (z: Zipper.t): string =>
  Printer.of_segment(
    ~holes="",
    ~concave_holes="",
    Zipper.unselect_and_zip(~erase_buffer=true, z),
  );

let show_zipper = (z: Zipper.t): string =>
  try(Test_Editing.printer(z)) {
  | e => "<printer raised: " ++ Exn.to_string(e) ++ ">"
  };

let same_zipper = (a: Zipper.t, b: Zipper.t): bool =>
  Poly.equal(a.caret, b.caret)
  && Selection.is_empty(a.selection)
  && Selection.is_empty(b.selection)
  && String.equal(printed_text(a), printed_text(b))
  && String.equal(shape(a), shape(b))
  && List.length(a.refractors.manuals) == List.length(b.refractors.manuals)
  && Poly.equal(a.clamped_comments, b.clamped_comments);

/* --- Properties --- */

/* Pasting text that stands alone at a caret gives the same text, pieces,
   caret, and probes as typing it there key by key. */
let paste_apart_matches_typing =
    (~hits, ~hits_inside, z: Zipper.t, text: string): bool =>
  switch (Parser.paste_apart(text, z, ~root=Exp)) {
  | Error(_) => true
  | Ok(pasted) =>
    QuickAndSlow.reach(hits);
    if (!List.is_empty(pasted.relatives.ancestors)) {
      QuickAndSlow.reach(hits_inside);
    };
    let pasted = settle_paste(~was=z, pasted);
    let typed = typed(z, text);
    same_zipper(typed, pasted)
    || QCheck.Test.fail_reportf(
         "paste_apart_matches_typing: %S into `%s`:\n typed  `%s`\n pasted `%s`\n%s\n%s",
         text,
         show_zipper(z),
         show_zipper(typed),
         show_zipper(pasted),
         shape(typed),
         shape(pasted),
       );
  };

/* --- Generators --- */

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

let paste_cases =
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
  );

let as_typing = {
  let hits = QuickAndSlow.aim(~minimum=60, "pastes on the linear path");
  let hits_inside =
    QuickAndSlow.aim(~minimum=15, "pastes inside closed forms");
  QuickAndSlow.law(
    ~aims=[hits, hits_inside],
    ~quick=15,
    ~count=300,
    "text put in place as one piece gives what typing it gives",
    paste_cases,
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
      let z = List.fold_left(~f=Test_RoundtripFuzz.apply, ~init=z, actions);
      paste_apart_matches_typing(~hits, ~hits_inside, z, text_of(text));
    },
  );
};

/* --- Unit checks: early findings, closed-form pastes, and regressions --- */

let caret_between = (before: string, after: string): Zipper.t => {
  let rec left = (k, z) =>
    k == 0 ? z : left(k - 1, Option.value_exn(Move.by_char(Left, z)));
  left(
    String.length(after),
    Option.value_exn(Parser.to_zipper(~root=Exp, before ++ after)),
  );
};

let check_paste_vs_typing =
    (~must_be_linear=false, ~after="", before, right, text) => {
  let z = caret_between(before, right);
  let linear = Parser.paste_apart(text, z, ~root=Exp);
  if (must_be_linear) {
    check(
      bool,
      Printf.sprintf("%S into %s|%s takes linear path", text, before, right),
      true,
      Result.is_ok(linear),
    );
  };
  let pasted =
    Ref.set_temporarily(Parser.segment_cache, None, ~f=() =>
      Test_Editing.perform_one(~statics=CachedStatics.empty, Paste(text), z)
      |> Result.ok
      |> Option.value_exn
    );
  let typed = typed(z, text);
  let finish = z =>
    String.is_empty(after)
      ? z
      : Option.value_exn(Parser.to_zipper(~root=Exp, ~zipper_init=z, after))
        |> settle_paste(~was=z);
  let (typed, pasted) = (finish(typed), finish(pasted));
  let label =
    Printf.sprintf("%S into %s|%s (+ %S)", text, before, right, after);
  check(bool, label ++ " matches typing", true, same_zipper(typed, pasted));
  let term = z => MakeTerm.go(Zipper.zip(z)).term;
  check(
    bool,
    label ++ " has same term",
    true,
    Language.Exp.fast_equal(term(typed), term(pasted)),
  );
};

let early_findings =
  test_case(
    "early findings: open module, open case, brackets in literals, trailing grout",
    `Quick,
    () => {
      /* `;` into an open module, `|` into an open case, brackets inside
         strings, comments and labels, and caret before grout at the end. */
      List.iter(
        [
          ("[", "", "1, 2]", ""),
          ("[", "", "1, \"]\", 2", "]"),
          ("[", "", "1, #]# 2", "]"),
          ("[", "", "1, `]`, 2", "]"),
          ("[", "]", "1, \"]\", 2", ""),
          ("[", "]", "1, #]# 2", ""),
          ("[", "]", "1, `]`, 2", ""),
          ("[", "", "1, \"a\"", "]"),
          ("[", "", "1, \"a", "\"]"),
          ("(", "", "1, 2)", ""),
          ("let x = 1 ", "", "in x", ""),
          ("let x = 1 ", "", "index", " in x"),
          ("let x = ", "", "1 in x", ""),
          ("let x = ", "", "let y = 2 in y", " in x"),
          ("if a ", "", "then b else c", ""),
          ("if ", "", "a then b else c", ""),
          ("case x ", "", "| 1 => 2 end", ""),
          ("case x ", "", "| 1 => 2", " end"),
          ("case x | 1 => ", "", "2 | 3 => 4", " end"),
          ("case x | 1 => ", "", "case y | 2 => 3 end", " end"),
          ("case x | 1 => ", "", "1, 2", " end"),
          ("let m = { let a = 1", "", "; let b = 2", " } in m"),
          ("let m = { let a = 1", "", "; let b = 2 }", " in m"),
          ("let m = { let a = ", "", "1; 2", " } in m"),
          ("let m = { let a = ", "", "{ let b = 1; let c = 2 }", " } in m"),
          ("let m = { ", "", "let a = 1; let b = 2", " } in m"),
          ("let m = { ", "", "let a = 1 in a", " } in m"),
          ("[", "", "1, 2, ", "]"),
          ("[", "", "let x = 1 in", "]"),
          ("[", "", "1 +", "]"),
          ("[", "]", "1, 2, ", ""),
          ("[", "]", "let x = 1 in", ""),
          ("[", "]", "1 +", ""),
          ("[", "", "1 + 2", " + 3]"),
          ("[", "", "1 + ", "2]"),
          ("let x = ", "", "1 + ", "2 in x"),
          ("let x = 1", "", "in x", ""),
          ("let x = ", "", "i", "n x"),
          ("let x =", "", "i", "n x"),
          ("1 ", "", "+ 2", ""),
          ("(", "", "a=1, b=2", ")"),
          ("(", "", "1, 2", ")"),
          ("1 +", "", " 2, 3", ""),
        ],
        ~f=((before, right, text, after)) =>
        check_paste_vs_typing(~after, before, right, text)
      );
      /* Brackets inside strings, comments and labels still take the linear path. */
      List.iter(
        ["1, \"]\", 2", "1, #]# 2", "1, `]`, 2"],
        ~f=text => {
          check_paste_vs_typing(~must_be_linear=true, "[", "]", text);
          check_paste_vs_typing(~must_be_linear=true, "[", "", text);
        },
      );
      /* Caret before grout at the end of a pasted fragment. */
      List.iter(
        ["1, 2, ", "let x = 1 in", "1 +"],
        ~f=text => {
          let z = caret_between("[", "]");
          let pasted =
            Parser.paste_apart(text, z, ~root=Exp)
            |> Result.ok
            |> Option.value_exn
            |> settle_paste(~was=z);
          check(
            bool,
            text ++ " leaves caret before trailing grout",
            true,
            switch (snd(pasted.relatives.siblings)) {
            | [Piece.Grout(_), ..._] => true
            | _ => false
            },
          );
        },
      );
    },
  );

let scaling_pastes_linear =
  test_case(
    "all ten closed-form scaling pastes take the linear path",
    `Quick,
    () => {
      let items = (sep, n) =>
        String.concat(~sep, List.init(n, ~f=string_of_int));
      let more = n => ", " ++ items(", ", n);
      let n = 5;
      List.iter(
        [
          ("[", "]", items(", ", n)),
          ("[0", "]", more(n)),
          ("[0, ", "1]", items(", ", n) ++ ", "),
          ("[0", ", 1]", "," ++ items(",", n)),
          ("[0", "\n]", ",\n" ++ items(",\n", n)),
          ("(", ")", items(", ", n)),
          ("f(", ")", items(", ", n)),
          ("(a=", ")", items(", ", n) ++ ", "),
          ("[[1], [2", "], [3]]", more(n)),
          ("let f = fun x -> (x", ") in f(1)", more(n)),
        ],
        ~f=((before, after, text)) =>
        check_paste_vs_typing(~must_be_linear=true, before, after, text)
      );
    },
  );

let edge_cases =
  test_case(
    "regressions: blanks, case end, quotes, loose bar, triggers, modules",
    `Quick,
    () => {
      /* Original failing examples from 18c49fcb37 */
      check_paste_vs_typing("", "x", "1if a then b else c\n");
      check_paste_vs_typing("[", "x]", "1if a then b else c\n");
      check_paste_vs_typing(
        "case xs | [] => (0) | _ => [1] ",
        "end",
        "case\n",
      );
      /* Quote pasted directly after or before a closed string opens a new string */
      check_paste_vs_typing(
        ~must_be_linear=true,
        "\"one string\"",
        "",
        "\"s\"\n",
      );
      check_paste_vs_typing(
        ~must_be_linear=true,
        "",
        "\"one string\"",
        "\"s\"",
      );
      /* Lone `|` after a closed case does not stay an incomplete Rule */
      check_paste_vs_typing(
        "if x then 1 else",
        " 2|",
        " B case 1 | 2 => 3 end",
      );
      check_paste_vs_typing("case abc | def => ghi ", "end|", "1 + 2 +");
      /* Projector immediately after a joinable token */
      check_paste_vs_typing(
        "case x ",
        "| 1 => 1 end",
        " type T = Int in^^fold(1)",
      );
      /* Loose `in` inside a module converts preceding ModLet */
      check_paste_vs_typing(
        "{ let a = [1]; let b = ",
        "(2); a }",
        "intype T = Int in",
      );
      /* Trailing merges before blanks, and edge grout next to comments */
      check_paste_vs_typing(
        "module M = {let x = 1; let y = 2} in M",
        ".y",
        ". ",
      );
      check_paste_vs_typing("let y = 1 ", "in y", "let x = 1 in\n");
      check_paste_vs_typing("", "#abc#", "1 + 2 +");
      check_paste_vs_typing("#abc#", "", "| ");
    },
  );

let tests = (
  "Paste",
  as_typing @ [early_findings, scaling_pastes_linear, edge_cases],
);
