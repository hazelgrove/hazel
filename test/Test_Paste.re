open Alcotest;
open Haz3lcore;
open Util;

/* Pasting into any program must give what reading the whole new text afresh
   gives: the same text, the same pieces up to new ids, and the caret right
   after what was pasted, while pieces that stood there before keep their ids,
   probes, and folds.

   The linear path (Parser.paste_apart) reads the paste by itself, splices it
   at the caret, settles once, and accepts only when the seam stayed intact.
   When it accepts, the law must hold with no exceptions. When it declines and
   falls back to typing key by key, any disagreement with a fresh reading is a
   fault of typing, counted and bounded by an aim. */

/* --- Comparison helpers --- */

/* Expand owed spaces on grouts so printing with ~holes="" keeps every typed
   space (matching what regrouting redeems on edits). */
let rec redeem_owed_spaces = (seg: Segment.t): Segment.t =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Grout(g) => [
        Piece.Grout({
          ...g,
          spaces: 0,
        }),
        ...List.map(Grout.owed_spaces(g), ~f=Piece.secondary),
      ]
    | Tile(t) => [
        Piece.Tile({
          ...t,
          children: List.map(t.children, ~f=redeem_owed_spaces),
        }),
      ]
    | Projector(pr) => [
        Piece.Projector({
          ...pr,
          syntax:
            switch (redeem_owed_spaces([pr.syntax])) {
            | [p] => p
            | _ => pr.syntax
            },
        }),
      ]
    | Secondary(_) => [p]
    }
  );

let plain_text = (z: Zipper.t): string =>
  Printer.of_segment(
    ~holes="",
    ~concave_holes="",
    redeem_owed_spaces(Zipper.unselect_and_zip(~erase_buffer=true, z)),
  );

let show_zipper = (z: Zipper.t): string =>
  try(Test_Editing.printer(z)) {
  | e => "<printer raised: " ++ Exn.to_string(e) ++ ">"
  };

/* Split the printed text of [z] at the caret, dropping any selection (which
   paste replaces). Uses a NUL sentinel so projectors and deep ancestors print
   with no Measured lookup. */
let split_at_caret = (z: Zipper.t, ~replacement: string): (string, string) => {
  let (z, parts) =
    Zipper.has_char_selection(z)
      ? Zipper.normalize_and_destroy_selection(z, ~replacement, ~root=Exp)
      : (Zipper.destroy_selection(z), None);
  let sentinel = "\000";
  let marked_seg =
    switch (parts) {
    | Some((l, r)) =>
      let z =
        Insert.replace_shard_inplace(Right, l ++ sentinel ++ r, z, ~root=Exp)
        |> Option.value(~default=z);
      Zipper.unselect_and_zip(~erase_buffer=true, z);
    | None =>
      switch (z.caret, Siblings.neighbor(Right, z.relatives.siblings)) {
      | (Inner(idx), Some(Piece.Tile(t))) =>
        let (l, r) =
          Token.split_nth(Tile.token(t, Tile.l_shard(t)), idx + 1);
        let z =
          Insert.replace_shard_inplace(
            Right,
            l ++ sentinel ++ r,
            z,
            ~root=Exp,
          )
          |> Option.value(~default=z);
        Zipper.unselect_and_zip(~erase_buffer=true, z);
      | (Inner(idx), Some(Piece.Secondary(s))) =>
        let (l, r) =
          Token.split_nth(Secondary.get_string(s.content), idx + 1);
        let z =
          Insert.replace_shard_inplace(
            Right,
            l ++ sentinel ++ r,
            z,
            ~root=Exp,
          )
          |> Option.value(~default=z);
        Zipper.unselect_and_zip(~erase_buffer=true, z);
      | (Outer, _)
      | (Inner(_), Some(Piece.Grout(_) | Piece.Projector(_)) | None) =>
        Zipper.insert_segment(
          z,
          [Piece.secondary(Secondary.mk(Id.mk(), sentinel))],
        )
        |> Zipper.unselect_and_zip(~erase_buffer=true)
      }
    };
  let printed =
    Printer.of_segment(
      ~holes="",
      ~concave_holes="",
      redeem_owed_spaces(marked_seg),
    );
  switch (String.lsplit2(printed, ~on='\000')) {
  | Some(pair) => pair
  | None => (printed, "")
  };
};

let read_afresh = (~loading=false, text: string): Zipper.t =>
  Option.value_exn(Parser.to_zipper(~root=Exp, ~loading, text));

/* Normalize hole placement across any run of secondary pieces (spaces,
   newlines, comments) and expand owed spaces, extending
   EditingPrelude.holes_first so grout placement beside comments/newlines does
   not mask identical programs. */
let rec holes_first_secondary = (seg: Segment.t): Segment.t => {
  let boundary = p => !(Piece.is_secondary(p) || Piece.is_grout(p));
  seg
  |> List.concat_map(~f=(p: Piece.t) =>
       switch (p) {
       | Grout(g) => [
           Piece.Grout({
             ...g,
             spaces: 0,
           }),
           ...List.map(Grout.owed_spaces(g), ~f=Piece.secondary),
         ]
       | Tile(_)
       | Secondary(_)
       | Projector(_) => [p]
       }
     )
  |> List.group(~break=(p, q) => boundary(p) || boundary(q))
  |> List.concat_map(~f=run => {
       let (holes, rest) = List.partition_tf(run, ~f=Piece.is_grout);
       holes
       @ List.map(
           rest,
           ~f=
             fun
             | Piece.Tile(t) =>
               Piece.Tile({
                 ...t,
                 children: List.map(t.children, ~f=holes_first_secondary),
               })
             | Projector(pr) =>
               Piece.Projector({
                 ...pr,
                 syntax:
                   switch (holes_first_secondary([pr.syntax])) {
                   | [p] => p
                   | _ => pr.syntax
                   },
               })
             | (Grout(_) | Secondary(_)) as p => p,
         );
     });
};

let same_pieces = (a: Zipper.t, b: Zipper.t): bool =>
  EditingPrelude.equal_segment(
    holes_first_secondary(Zipper.unselect_and_zip(~erase_buffer=true, a)),
    holes_first_secondary(Zipper.unselect_and_zip(~erase_buffer=true, b)),
  );

let reading_verdict = (fresh: Zipper.t, got: Zipper.t): Reading.verdict => {
  let print = Printer.of_segment(~holes="", ~concave_holes="");
  let fseg = Zipper.unselect_and_zip(~erase_buffer=true, fresh);
  let gseg = Zipper.unselect_and_zip(~erase_buffer=true, got);
  if (EditingPrelude.equal_segment(
        holes_first_secondary(fseg),
        holes_first_secondary(gseg),
      )) {
    Alike;
  } else {
    Reading.reads_alike(
      Reading.of_segment(~print, ~root=Exp, fseg),
      Reading.of_segment(~print, ~root=Exp, gseg),
    );
  };
};

/* Collect all non-grout piece ids, projector records, and manual probes from
   the pieces of [z] that are NOT inside its selection. */
let collect_projectors =
    (seg: Segment.t): list((Id.t, ProjectorCore.Kind.t, string)) => {
  let acc = ref([]);
  let rec walk = (s: Segment.t) =>
    List.iter(s, ~f=p =>
      switch (p) {
      | Piece.Projector(pr) =>
        acc := [(pr.id, pr.kind, pr.model), ...acc^];
        walk([pr.syntax]);
      | Tile(t) => List.iter(t.children, ~f=walk)
      | Grout(_)
      | Secondary(_) => ()
      }
    );
  walk(seg);
  List.rev(acc^);
};

let tile_ids = (seg: Segment.t): Id.Map.t(unit) => {
  let acc = ref(Id.Map.empty);
  let rec walk = (s: Segment.t) =>
    List.iter(s, ~f=p =>
      switch (p) {
      | Piece.Tile(t) =>
        acc := Id.Map.set(acc^, ~key=t.id, ~data=());
        List.iter(t.children, ~f=walk);
      | Projector(pr) =>
        acc := Id.Map.set(acc^, ~key=pr.id, ~data=());
        walk([pr.syntax]);
      | Grout(_)
      | Secondary(_) => ()
      }
    );
  walk(seg);
  acc^;
};

/* Every piece that stood before the paste (outside a replaced selection) keeps
   its id, manual probes, and folds on the linear path. */
let pre_existing_preserved =
    (~before: Zipper.t, ~after: Zipper.t): option(string) => {
  let before0 = Zipper.destroy_selection(before);
  let before_seg = Zipper.unselect_and_zip(~erase_buffer=true, before0);
  let after_seg = Zipper.unselect_and_zip(~erase_buffer=true, after);
  let after_ids = tile_ids(after_seg);
  let before_ids = tile_ids(before_seg);
  let missing_tile =
    List.find(Id.Map.keys(before_ids), ~f=id => !Id.Map.mem(after_ids, id));
  switch (missing_tile) {
  | Some(id) => Some("lost pre-existing tile id " ++ Id.to_string(id))
  | None =>
    let missing_probe =
      List.find(
        before0.refractors.manuals, ~f=((id, entry: Refractors.entry)) =>
        Id.Map.mem(before_ids, id)
        && !
             List.exists(
               after.refractors.manuals, ~f=((aid, aentry: Refractors.entry)) =>
               Id.equal(id, aid)
               && Poly.equal(entry.kind, aentry.kind)
               && String.equal(entry.model, aentry.model)
             )
      );
    switch (missing_probe) {
    | Some((id, _)) =>
      Some("lost pre-existing probe on " ++ Id.to_string(id))
    | None =>
      let after_projs = collect_projectors(after_seg);
      let missing_fold =
        List.find(collect_projectors(before_seg), ~f=((id, kind, model)) =>
          !
            List.exists(after_projs, ~f=((aid, akind, amodel)) =>
              Id.equal(id, aid)
              && Poly.equal(kind, akind)
              && String.equal(model, amodel)
            )
        );
      Option.map(missing_fold, ~f=((id, _, _)) =>
        "lost pre-existing projector " ++ Id.to_string(id)
      );
    };
  };
};

let paste_settings = {
  ...Test_Editing.default_settings,
  auto_reindent: false,
};

let perform_paste = (z: Zipper.t, text: string): Zipper.t =>
  Ref.set_temporarily(Parser.segment_cache, None, ~f=() =>
    Test_Editing.perform_one(
      ~settings=paste_settings,
      ~statics=CachedStatics.empty,
      Paste(text),
      z,
    )
    |> Result.ok
    |> Option.value_exn
  );

type check_result =
  | Matches
  | Unfinished_hysteresis(string)
  | Mismatch(string);

/* Compare a pasted zipper against reading the whole new text afresh. */
let check_against_fresh =
    (~strict_ids: bool, ~before: Zipper.t, ~clipboard: string, got: Zipper.t)
    : check_result => {
  let (pre, suf) = split_at_caret(before, ~replacement=clipboard);
  let got_plain = plain_text(got);
  /* On the linear path, caret is Outer (or empty brackets) and delimiters are
     balanced, so the resulting text must equal [pre ++ clipboard ++ suf].
     On the ordinary path, unclosed quotes/comments auto-close at the caret and
     inner carets on ancestor shards cannot be marked with a sibling sentinel,
     so read the resulting text [got_plain] afresh. */
  let new_text = strict_ids ? pre ++ clipboard ++ suf : got_plain;
  let before_seg = Zipper.unselect_and_zip(~erase_buffer=true, before);
  let has_existing_proj = !List.is_empty(collect_projectors(before_seg));
  let has_tile_trigger =
    Segment.exists_deep(
      ~f=
        fun
        | Piece.Tile(t) =>
          List.exists(Tile.effective_label(t), ~f=tok =>
            String.is_substring(tok, ~substring="^^")
          )
        | Grout(_)
        | Secondary(_)
        | Projector(_) => false,
      before_seg,
    );
  let fresh =
    read_afresh(
      ~loading=
        has_existing_proj
        && !has_tile_trigger
        && !String.contains(clipboard, '^'),
      new_text,
    );
  let fresh_plain = plain_text(fresh);
  let check_caret_and_ids = () =>
    if (!strict_ids) {
      Matches;
    } else {
      let (got_pre, got_suf) = split_at_caret(got, ~replacement="");
      let expected_suf =
        String.is_suffix(got_plain, ~suffix=suf) ? suf : got_suf;
      if (!String.equal(got_suf, expected_suf)) {
        Mismatch(
          Printf.sprintf(
            "caret not after paste: suffix %S != expected %S",
            got_suf,
            expected_suf,
          ),
        );
      } else if (String.length(got_pre) < String.length(pre)
                 && !String.contains(clipboard, '^')) {
        Mismatch(
          Printf.sprintf(
            "caret before paste start: prefix %S shorter than %S",
            got_pre,
            pre,
          ),
        );
      } else {
        switch (pre_existing_preserved(~before, ~after=got)) {
        | None => Matches
        | Some(err) => Mismatch(err)
        };
      };
    };
  if (!String.equal(got_plain, fresh_plain)) {
    Mismatch(Printf.sprintf("text %S != fresh %S", got_plain, fresh_plain));
  } else {
    switch (reading_verdict(fresh, got)) {
    | Alike => check_caret_and_ids()
    | Hysteresis =>
      switch (check_caret_and_ids()) {
      | Matches => Unfinished_hysteresis(new_text)
      | (Unfinished_hysteresis(_) | Mismatch(_)) as other => other
      }
    | Otherwise(why) =>
      Mismatch(
        Printf.sprintf(
          "differs from fresh reading of %S (%s):\n fresh: %s\n got:   %s",
          new_text,
          why,
          show_zipper(fresh),
          show_zipper(got),
        ),
      )
    };
  };
};

/* --- Properties --- */

/* Pasting on the linear path must always match reading the whole new text
   afresh and keep every pre-existing piece's id, probe, and fold. Falling back
   to typing key by key is also checked against a fresh reading; typing faults
   there are counted and bounded. */
let paste_matches_fresh_reading =
    (
      ~hits,
      ~hits_inside,
      ~linear_hysteresis,
      ~typing_faults,
      z: Zipper.t,
      text: string,
    )
    : bool => {
  let clipboard =
    Parser.prepare_clipboard(z, StringUtil.unix_linebreaks(text));
  let is_multiline_literal =
    String.contains(clipboard, '\n') && Zipper.within_string_or_label(z);
  if (is_multiline_literal) {
    true;
  } else {
    switch (Parser.paste_apart(clipboard, z, ~root=Exp)) {
    | Ok(pasted) =>
      QuickAndSlow.reach(hits);
      if (!List.is_empty(pasted.relatives.ancestors)) {
        QuickAndSlow.reach(hits_inside);
      };
      switch (
        check_against_fresh(~strict_ids=true, ~before=z, ~clipboard, pasted)
      ) {
      | Matches => true
      | Unfinished_hysteresis(_) =>
        QuickAndSlow.reach(linear_hysteresis);
        true;
      | Mismatch(err) =>
        QCheck.Test.fail_reportf(
          "paste_matches_fresh_reading (linear): %S into `%s`:\n %s\n got `%s`",
          clipboard,
          show_zipper(z),
          err,
          show_zipper(pasted),
        )
      };
    | Error(_) =>
      let got = perform_paste(z, text);
      switch (
        check_against_fresh(~strict_ids=false, ~before=z, ~clipboard, got)
      ) {
      | Matches
      | Unfinished_hysteresis(_) => true
      | Mismatch(_) =>
        QuickAndSlow.reach(typing_faults);
        true;
      };
    };
  };
};

/* --- Generators --- */

let programs =
  Array.append(
    Test_Move.programs,
    [|
      "[]",
      "()",
      "{}",
      "f()",
      "[0]",
      "[0, 1]",
      "(a=1, b=2)",
      "[[1], [], [3]]",
      "let f = fun x -> (x + 1) in f(1)",
      "let xs = [] in case xs | [] => (0) | _ => [1] end",
      "if (a) then [b] else (c, d)",
      "{ let a = [1]; let b = (2); a }",
      "{ let a = 1;}",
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
  "^^probe(\"s\")",
  "^^probe((1))",
  "^^probe( 1)",
  "^^fold(1)",
  "\"",
  "#",
  "?",
  "let x = 1 in",
  "let b = 2",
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

let as_fresh_reading = {
  let hits = QuickAndSlow.aim(~minimum=60, "pastes on the linear path");
  let hits_inside =
    QuickAndSlow.aim(~minimum=15, "pastes inside closed forms");
  let linear_hysteresis =
    QuickAndSlow.aim(~maximum=10, "linear pastes with unfinished hysteresis");
  let typing_faults =
    QuickAndSlow.aim(
      ~maximum=15,
      "ordinary pastes differing from fresh reading",
    );
  QuickAndSlow.law(
    ~aims=[hits, hits_inside, linear_hysteresis, typing_faults],
    ~quick=8,
    ~count=300,
    "pasting gives what reading the whole new text afresh gives",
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
      paste_matches_fresh_reading(
        ~hits,
        ~hits_inside,
        ~linear_hysteresis,
        ~typing_faults,
        z,
        text_of(text),
      );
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

let check_paste_vs_fresh =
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
  let pasted = perform_paste(z, text);
  let finish = z =>
    String.is_empty(after)
      ? z
      : Option.value_exn(Parser.to_zipper(~root=Exp, ~zipper_init=z, after))
        |> Settle.go(~was=z, ~settled=fst(z.relatives.siblings), ~root=Exp);
  let pasted = finish(pasted);
  let label =
    Printf.sprintf("%S into %s|%s (+ %S)", text, before, right, after);
  /* Perform runs LeadingDelimiter.after_edit on newlines before delimiters;
     check exact text on the raw linear result (when it ran) and check the
     final performed zipper against a fresh reading of its text. */
  switch (linear) {
  | Ok(linear_z) when String.is_empty(after) =>
    check(
      string,
      label ++ " linear text",
      before ++ text ++ right,
      plain_text(linear_z),
    )
  | Ok(_)
  | Error(_) => ()
  };
  let fresh = read_afresh(plain_text(pasted));
  switch (reading_verdict(fresh, pasted)) {
  | Alike => ()
  | Hysteresis =>
    /* Unfinished text where a complete enclosing form kept its partners
       (Reassociate anchor hysteresis). */
    ()
  | Otherwise(why) =>
    Alcotest.failf(
      "%s differs from fresh reading (%s):\n fresh: %s\n got:   %s",
      label,
      why,
      show_zipper(fresh),
      show_zipper(pasted),
    )
  };
  if (same_pieces(fresh, pasted)) {
    let term = z => MakeTerm.go(Zipper.zip(z)).term;
    check(
      bool,
      label ++ " has same term",
      true,
      Language.Exp.fast_equal(term(fresh), term(pasted)),
    );
  };
};

let early_findings =
  test_case(
    "early findings: open module, open case, brackets in literals, trailing grout",
    `Quick,
    () => {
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
        check_paste_vs_fresh(~after, before, right, text)
      );
      /* Brackets inside strings, comments and labels take the linear path. */
      List.iter(
        ["1, \"]\", 2", "1, #]# 2", "1, `]`, 2"],
        ~f=text => {
          check_paste_vs_fresh(~must_be_linear=true, "[", "]", text);
          check_paste_vs_fresh(~must_be_linear=true, "[", "", text);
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
            |> Option.value_exn;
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
        check_paste_vs_fresh(~must_be_linear=true, before, after, text)
      );
    },
  );

let edge_cases =
  test_case(
    "regressions: blanks, case end, quotes, loose bar, triggers, modules",
    `Quick,
    () => {
      /* Original failing examples from 18c49fcb37 */
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "",
        "x",
        "1if a then b else c\n",
      );
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "[",
        "x]",
        "1if a then b else c\n",
      );
      check_paste_vs_fresh(
        "case xs | [] => (0) | _ => [1] ",
        "end",
        "case\n",
      );
      /* Probed hole at caret falls back to ordinary path and gets filled */
      let z_probed_hole =
        Option.value_exn(Parser.to_zipper(~root=Exp, "let a = ^^probe(?)"))
        |> Move.by_char(Left)
        |> Option.value_exn;
      check(
        bool,
        "probed hole at caret declines linear path",
        true,
        Result.is_error(Parser.paste_apart("1", z_probed_hole, ~root=Exp)),
      );
      /* Probed implicit hole (Grout) before caret declines linear path even
         when the paste ends in a trailing hole (e.g. `1 +`), so typing fills
         and migrates its probe onto `1`. */
      let z_probed_grout = {
        let z = Option.value_exn(Parser.to_zipper(~root=Exp, "let a = "));
        switch (snd(z.relatives.siblings)) {
        | [Piece.Grout(g), ..._] =>
          ZipperBase.add_manual(g.id, ProjectorCore.Kind.Probe, z)
        | _ => Alcotest.fail("expected trailing grout after `let a = `")
        };
      };
      check(
        bool,
        "probed implicit hole declines linear path for 1",
        true,
        Result.is_error(Parser.paste_apart("1", z_probed_grout, ~root=Exp)),
      );
      check(
        bool,
        "probed implicit hole declines linear path for trailing-hole paste",
        true,
        Result.is_error(
          Parser.paste_apart("1 +", z_probed_grout, ~root=Exp),
        ),
      );
      /* Pasting a projector before a probed token takes the linear path and
         preserves the existing probe id (typing steals it onto ^^probe(?)). */
      let z_probed_a =
        Option.value_exn(Parser.to_zipper(~root=Exp, "^^probe(a)"))
        |> Move.by_char(Left)
        |> Option.value_exn;
      let pasted_probed_a =
        Parser.paste_apart("\"s\"^^fold(1)", z_probed_a, ~root=Exp)
        |> Result.ok
        |> Option.value_exn;
      check(
        option(string),
        "pre-existing probe on a preserved",
        None,
        pre_existing_preserved(~before=z_probed_a, ~after=pasted_probed_a),
      );
      /* Quote pasted directly after or before a closed string opens a new string */
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "\"one string\"",
        "",
        "\"s\"\n",
      );
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "",
        "\"one string\"",
        "\"s\"",
      );
      /* Lone `|` after a closed case stays a plain `|` on the linear path */
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "if x then 1 else",
        " 2|",
        " B case 1 | 2 => 3 end",
      );
      check_paste_vs_fresh("case abc | def => ghi ", "end|", "1 + 2 +");
      /* Projector immediately after a joinable token */
      check_paste_vs_fresh(
        "case x ",
        "| 1 => 1 end",
        " type T = Int in^^fold(1)",
      );
      /* Loose `in` inside a module converts preceding ModLet */
      check_paste_vs_fresh(
        "{ let a = [1]; let b = ",
        "(2); a }",
        "intype T = Int in",
      );
      /* Trailing merges before blanks, and edge grout next to comments */
      check_paste_vs_fresh(
        "module M = {let x = 1; let y = 2} in M",
        ".y",
        ". ",
      );
      check_paste_vs_fresh("let y = 1 ", "in y", "let x = 1 in\n");
      check_paste_vs_fresh("", "#abc#", "1 + 2 +");
      check_paste_vs_fresh("#abc#", "", "| ");
      /* Empty brackets with only an unprobed hole on the right take the linear
         path even when the pasted text ends in a different sort. */
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "{",
        "}",
        "let x = 1; let y = 2",
      );
      check_paste_vs_fresh(~must_be_linear=true, "(", ")", "a : Int");
      /* Module-body pastes keep leading and trailing whitespace */
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "{ let a = 1;",
        "}",
        " let b = 2",
      );
      check_paste_vs_fresh(
        ~must_be_linear=true,
        "{ let a = 1;",
        "}",
        "\n  let b = 2\n",
      );
      /* Refractor triggers immediately after a joinable token join its `^` */
      check_paste_vs_fresh("x", "", "^^probe(\"s\")");
      check_paste_vs_fresh("let x = 1 in", "", "^^probe((1))");
      check_paste_vs_fresh("x", "", "^^probe( 1)");
      check_paste_vs_fresh("", "", "let x = 1 in^^probe(\"s\")");
      check_paste_vs_fresh("", "", "let x = 1 in^^probe((1))");
      check_paste_vs_fresh("", "", "let x = 1 in^^probe( 1)");
    },
  );

let tests = (
  "Paste",
  as_fresh_reading @ [early_findings, scaling_pastes_linear, edge_cases],
);
