open Util;
open Alcotest;
open Haz3lcore;
open Poly;

/* === Deletion-inverse scoreboard ===
   (plans/completion-heuristics.md, "Scoreboard v2 spec")

   For each corpus program: delete each delimiter shard through the
   real edit pipeline — fully (repair states) and, for multi-char
   delimiters, its last char only (prefix-witness states) — then
   canonically complete and check whether the completion restores the
   original token stream (whitespace/grout-insensitive: restoration
   means the delimiter lands back at its original position among the
   tokens).

   Scores are pinned EXACTLY per program and class: any heuristic
   change that moves a score must update the pin deliberately, and
   the per-failure log (in the alcotest output file) shows which
   states changed. 100% is not the goal — the pins are a ratchet and
   a map of where the heuristics stop. */

let settings = Test_Editing.default_settings; /* ux off: deterministic */

let corpus: list((string, string)) = [
  ("let-chain", "let a = 1 in\nlet b = a + 2 in\na + b"),
  ("fun-ap", "let f = fun x -> x * 2 in\nf(3) + f(4)"),
  ("if-else-inline", "let a = 1 in\nif a < 2 then a else a + 1"),
  ("if-else-multiline", "let a = 1 in\nif a < 2 then a\nelse a + 1"),
  ("case-multiline", "let t = 1 in\ncase t\n| 1 => 2\n| _ => 3\nend"),
  (
    "type-adt",
    "type Shape = Circle + Square(Int) in\nlet s = Circle in\ncase s\n| Circle => 0\n| Square(n) => n\nend",
  ),
  ("tuple-list", "let p = (1, 2 + 3) in\nlet l = [4, 5, 6] in\np"),
  /* case in the let's DEFINITION slot (andrew's end+in repro shape;
     the body-slot case-multiline never exercises it) */
  ("case-def-inline", "let f = case x | 1 => 2 | 3 => 4 end in f"),
  (
    "case-def-multiline",
    "let f =\n  case x\n  | 1 => 2\n  | 3 => 4\n  end in\nf",
  ),
];

let build = (~root=Sort.Exp, text: string): Zipper.t =>
  switch (Parser.to_zipper(~root, text)) {
  | Some(z) => z
  | None => fail("corpus does not parse: " ++ text)
  };

/* Token stream, whitespace/grout-insensitive, shards in place. */
let rec tokens_with_ids =
        (~include_comments_and_projectors=false, seg: Segment.t)
        : list((Id.t, string)) =>
  List.concat_map(
    ~f=
      (p: Piece.t) =>
        switch (p) {
        | Secondary(w)
            when include_comments_and_projectors && Secondary.is_comment(w) => [
            (w.id, Secondary.get_string(w.content)),
          ]
        | Projector(pr) when include_comments_and_projectors =>
          tokens_with_ids(
            ~include_comments_and_projectors,
            Triggers.projector_to_invoke(pr),
          )
        | Secondary(_)
        | Grout(_)
        | Projector(_) => []
        | Tile(t) =>
          let rec interleave = (ls, chs) =>
            switch (ls, chs) {
            | ([], _) => []
            | ([l, ...ls], []) => [(t.id, l), ...interleave(ls, [])]
            | ([l, ...ls], [c, ...chs]) =>
              [
                (t.id, l),
                ...tokens_with_ids(~include_comments_and_projectors, c),
              ]
              @ interleave(ls, chs)
            };
          interleave(Tile.effective_label(t), t.children);
        },
    seg,
  );

let tokens = seg => List.map(tokens_with_ids(seg), ~f=snd);

/* Delimiter-shard targets: every shard of every multi-token tile,
   with the caret point just after its last char */
let targets = (z: Zipper.t): list((Token.t, Point.t)) => {
  let measured = CachedSyntax.init(z).measured;
  let acc = ref([]);
  let rec walk = (sg: Segment.t) =>
    List.iter(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.iter(~f=walk, t.children);
            if (Tile.arity(t) > 1) {
              switch (Measured.find_shards(~msg="scoreboard", t, measured)) {
              | shards =>
                List.iter(
                  ~f=
                    ((i, m: Measured.measurement)) =>
                      acc := [(Tile.token(t, i), m.last), ...acc^],
                  shards,
                )
              | exception _ => ()
              };
            };
          | _ => ()
          },
      sg,
    );
  walk(Zipper.unselect_and_zip(z));
  List.rev(acc^);
};

/* Error-tolerant perform: a failed action makes the mutation
   inapplicable rather than failing the suite */
let perform_soft = (z: Zipper.t, acts: list(Action.t)): option(Zipper.t) => {
  let step = (z: Zipper.t, a: Action.t) =>
    switch (Test_Editing.perform_one(~settings, a, z)) {
    | Ok(z) => Some(z)
    | Error(_) => None
    | exception _ => None
    };
  List.fold_left(
    ~f=(z, a) => Option.bind(z, ~f=z => step(z, a)),
    ~init=Some(z),
    acts,
  );
};

let completed_tokens = (~root, z: Zipper.t): list(string) => {
  let seg =
    z
    |> Zipper.clear_unparsed_buffer
    |> Zipper.unselect_and_zip(~erase_buffer=true);
  let result =
    Sort.equal(root, Exp)
      ? CanonicalCompletion.for_editor(seg)
      : CanonicalCompletion.complete_items(~sort=root, seg);
  tokens(result.completed_seg);
};

type outcome = {
  restored: int,
  destroyed: int, /* the EDIT destroyed the evidence (token merge) */
  total: int,
};

/* Did the deletion leave the token stream = original minus (or with a
   prefix of) the deleted shard? If not, the edit itself merged or
   reshaped tokens — no visible-state completion can restore, and the
   miss belongs to the editor's delete semantics, not the heuristics. */
let evidence_intact =
    (~replacement: option(string), original, mutated, tok): bool => {
  let rec go = (pre, rest) =>
    switch (rest) {
    | [] => false
    | [x, ...tl] =>
      x == tok
      && List.rev_append(
           pre,
           switch (replacement) {
           | None => tl
           | Some(r) => [r, ...tl]
           },
         )
      == mutated
      || go([x, ...pre], tl)
    };
  go([], original);
};

let run_class =
    (~root, ~perform, ~prefix_only: bool, name: string, text: string): outcome => {
  let z0 = build(~root, text);
  let original = tokens(Zipper.unselect_and_zip(z0));
  let shards = targets(z0);
  let shards =
    prefix_only
      ? List.filter(~f=((tok, _)) => Token.length(tok) > 1, shards)
      : shards;
  List.fold_left(
    ~f=
      (acc, (tok, pt: Point.t)) => {
        let k = prefix_only ? 1 : Token.length(tok);
        let acts =
          [Action.Move(Point(pt, None))]
          @ List.init(k, ~f=_ => Action.Destruct(Local(Left, ByChar)));
        switch (perform(z0, acts)) {
        | None =>
          print_endline(
            Printf.sprintf(
              "[%s/%s] INAPPLICABLE %s at %d:%d",
              name,
              prefix_only ? "prefix" : "full",
              tok,
              pt.row,
              pt.col,
            ),
          );
          {
            ...acc,
            total: acc.total + 1,
          };
        | Some(z') =>
          let mutated =
            tokens(Zipper.unselect_and_zip(~erase_buffer=true, z'));
          let replacement =
            prefix_only
              ? Some(String.sub(tok, ~pos=0, ~len=Token.length(tok) - 1))
              : None;
          if (!evidence_intact(~replacement, original, mutated, tok)) {
            print_endline(
              Printf.sprintf(
                "[%s/%s] DESTROYED %s at %d:%d -> %s",
                name,
                prefix_only ? "prefix" : "full",
                tok,
                pt.row,
                pt.col,
                String.concat(~sep=" ", mutated),
              ),
            );
            {
              ...acc,
              destroyed: acc.destroyed + 1,
              total: acc.total + 1,
            };
          } else {
            let got = completed_tokens(~root, z');
            let ok = got == original;
            if (!ok) {
              print_endline(
                Printf.sprintf(
                  "[%s/%s] MISS %s at %d:%d -> %s",
                  name,
                  prefix_only ? "prefix" : "full",
                  tok,
                  pt.row,
                  pt.col,
                  String.concat(~sep=" ", got),
                ),
              );
            };
            {
              ...acc,
              restored: acc.restored + (ok ? 1 : 0),
              total: acc.total + 1,
            };
          };
        };
      },
    ~init={
      restored: 0,
      destroyed: 0,
      total: 0,
    },
    shards,
  );
};

/* Pair-deletion class: delete two tiles' closing shards (rightmost
   first), complete jointly; check restoration AND that the joint
   result is delimiter-complete. */

let closer_targets = (z: Zipper.t): list((Token.t, Point.t)) => {
  let measured = CachedSyntax.init(z).measured;
  let acc = ref([]);
  let rec walk = (sg: Segment.t) =>
    List.iter(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile(t) =>
            List.iter(~f=walk, t.children);
            let n = Tile.arity(t);
            if (n > 1) {
              switch (Measured.find_shards(~msg="scoreboard", t, measured)) {
              | shards =>
                List.iter(
                  ~f=
                    ((i, m: Measured.measurement)) =>
                      if (i == n - 1) {
                        acc := [(Tile.token(t, i), m.last), ...acc^];
                      },
                  shards,
                )
              | exception _ => ()
              };
            };
          | _ => ()
          },
      sg,
    );
  walk(Zipper.unselect_and_zip(z));
  List.rev(acc^);
};

type joint_outcome = {
  j_restored: int,
  j_incomplete: int, /* joint result NOT delimiter-complete */
  j_total: int,
};

let run_pairs = (name: string, text: string): joint_outcome => {
  let z0 = build(text);
  let original = tokens(Zipper.unselect_and_zip(z0));
  let closers = closer_targets(z0);
  let lt = (a: Point.t, b: Point.t) =>
    a.row < b.row || a.row == b.row && a.col < b.col;
  let pairs =
    closers
    |> List.concat_map(~f=((t1, p1)) =>
         closers
         |> List.filter_map(~f=((t2, p2)) =>
              lt(p1, p2) ? Some(((t1, p1), (t2, p2))) : None
            )
       );
  List.fold_left(
    ~f=
      (acc, ((tok_l, pt_l: Point.t), (tok_r, pt_r: Point.t))) => {
        let del = tok =>
          List.init(Token.length(tok), ~f=_ =>
            Action.Destruct(Action.Local(Left, ByChar))
          );
        let acts =
          [Action.Move(Point(pt_r, None))]
          @ del(tok_r)
          @ [Action.Move(Point(pt_l, None))]
          @ del(tok_l);
        let where =
          Printf.sprintf(
            "%s@%d:%d + %s@%d:%d",
            tok_l,
            pt_l.row,
            pt_l.col,
            tok_r,
            pt_r.row,
            pt_r.col,
          );
        switch (perform_soft(z0, acts)) {
        | None =>
          print_endline(
            Printf.sprintf("[%s/pair] INAPPLICABLE %s", name, where),
          );
          {
            ...acc,
            j_total: acc.j_total + 1,
          };
        | Some(z') =>
          let seg =
            z'
            |> Zipper.clear_unparsed_buffer
            |> Zipper.unselect_and_zip(~erase_buffer=true);
          let result = CanonicalCompletion.for_editor(seg);
          let got = tokens(result.completed_seg);
          let ok = got == original;
          let inc =
            Segment.incomplete_tiles_deep(result.completed_seg) |> List.length;
          if (!ok || inc > 0) {
            print_endline(
              Printf.sprintf(
                "[%s/pair] %s %s -> %s",
                name,
                inc > 0 ? "INCOMPLETE" : "MISS",
                where,
                String.concat(~sep=" ", got),
              ),
            );
          };
          {
            j_restored: acc.j_restored + (ok ? 1 : 0),
            j_incomplete: acc.j_incomplete + (inc > 0 ? 1 : 0),
            j_total: acc.j_total + 1,
          };
        };
      },
    ~init={
      j_restored: 0,
      j_incomplete: 0,
      j_total: 0,
    },
    pairs,
  );
};

/* Acceptance stability: applying One(tile) must not move the
   surviving entries — keyed by (anchor id, side, text); needs_hole
   excluded (truthful holes flip with context). Plus reverse-trace
   full sequences vs materialize-all. Pins:
   "stable/shifted/failed of applies | reverse converged/seqs". */

type accept_outcome = {
  a_stable: int,
  a_shifted: int,
  a_failed: int,
  a_total: int,
  r_converged: int,
  r_seqs: int,
};

let entries_of =
    (seg: Segment.t): list((Id.t, Util.Direction.t, string, Id.t)) =>
  CanonicalCompletion.for_editor(seg).insertions
  |> List.concat_map(~f=(i: CanonicalCompletion.insertion) =>
       i.delimiters
       |> List.filter_map(~f=(d: CanonicalCompletion.delimiter_info) =>
            Option.map(d.of_shard, ~f=((tid, _)) =>
              (i.adjacent_id, i.side, d.text, tid)
            )
          )
     );

let run_accept = (name: string, text: string): accept_outcome => {
  let z0 = build(text);
  let closers = closer_targets(z0);
  let lt = (a: Point.t, b: Point.t) =>
    a.row < b.row || a.row == b.row && a.col < b.col;
  let pairs =
    closers
    |> List.concat_map(~f=((t1, p1)) =>
         closers
         |> List.filter_map(~f=((t2, p2)) =>
              lt(p1, p2) ? Some(((t1, p1), (t2, p2))) : None
            )
       );
  let del = tok =>
    List.init(Token.length(tok), ~f=_ =>
      Action.Destruct(Action.Local(Left, ByChar))
    );
  List.fold_left(
    ~f=
      (acc, ((tok_l, pt_l: Point.t), (tok_r, pt_r: Point.t))) => {
        let acts =
          [Action.Move(Point(pt_r, None))]
          @ del(tok_r)
          @ [Action.Move(Point(pt_l, None))]
          @ del(tok_l);
        switch (perform_soft(z0, acts)) {
        | None => acc
        | Some(z') =>
          let seg =
            z'
            |> Zipper.clear_unparsed_buffer
            |> Zipper.unselect_and_zip(~erase_buffer=true);
          let entries = entries_of(seg);
          let tiles =
            entries
            |> List.map(~f=((_, _, _, tid)) => tid)
            |> List.dedup_and_sort(~compare=Id.compare);
          List.length(tiles) < 2
            ? acc
            /* per-tile single acceptance */
            : {
              let acc =
                List.fold_left(
                  ~f=
                    (acc, tid) =>
                      switch (
                        perform_soft(
                          z',
                          [Action.ApplyCompletion(One(tid))],
                        )
                      ) {
                      | None => {
                          ...acc,
                          a_failed: acc.a_failed + 1,
                          a_total: acc.a_total + 1,
                        }
                      | Some(z2) =>
                        let entries2 =
                          entries_of(
                            z2
                            |> Zipper.clear_unparsed_buffer
                            |> Zipper.unselect_and_zip(~erase_buffer=true),
                          );
                        let survivors =
                          entries
                          |> List.filter(~f=((_, _, _, t)) =>
                               !Id.equal(t, tid)
                             );
                        let ok =
                          survivors
                          |> List.for_all(~f=((a, sd, tx, _)) =>
                               entries2
                               |> List.exists(~f=((a', sd', tx', _)) =>
                                    Id.equal(a, a') && sd == sd' && tx == tx'
                                  )
                             );
                        if (!ok) {
                          print_endline(
                            Printf.sprintf(
                              "[%s/accept] SHIFTED applying %s at %d:%d+%d:%d",
                              name,
                              Id.to_string(tid)
                              |> String.sub(_, ~pos=0, ~len=8),
                              pt_l.row,
                              pt_l.col,
                              pt_r.row,
                              pt_r.col,
                            ),
                          );
                        };
                        {
                          ...acc,
                          a_stable: acc.a_stable + (ok ? 1 : 0),
                          a_shifted: acc.a_shifted + (ok ? 0 : 1),
                          a_total: acc.a_total + 1,
                        };
                      },
                  ~init=acc,
                  tiles,
                );
              /* reverse-trace full sequence: accept in reverse insertion
                 order, compare against materialize-all */
              let joint =
                tokens(
                  CanonicalCompletion.materialize_all(~sort=Sort.Exp, seg).
                    completed_seg,
                );
              let order =
                entries
                |> List.map(~f=((_, _, _, tid)) => tid)
                |> ListUtil.dedup_f(Id.equal)
                |> List.rev;
              let final =
                List.fold_left(
                  ~f=
                    (zo, tid) =>
                      Option.map(zo, ~f=z =>
                        perform_soft(z, [Action.ApplyCompletion(One(tid))])
                        /* already discharged en route */
                        |> Option.value(~default=z)
                      ),
                  ~init=Some(z'),
                  order,
                );
              let converged =
                Option.exists(final, ~f=zf =>
                  tokens(Zipper.unselect_and_zip(~erase_buffer=true, zf))
                  == joint
                );
              if (!converged) {
                print_endline(
                  Printf.sprintf(
                    "[%s/accept] DIVERGED reverse-seq at %d:%d+%d:%d",
                    name,
                    pt_l.row,
                    pt_l.col,
                    pt_r.row,
                    pt_r.col,
                  ),
                );
              };
              {
                ...acc,
                r_converged: acc.r_converged + (converged ? 1 : 0),
                r_seqs: acc.r_seqs + 1,
              };
            };
        };
      },
    ~init={
      a_stable: 0,
      a_shifted: 0,
      a_failed: 0,
      a_total: 0,
      r_converged: 0,
      r_seqs: 0,
    },
    pairs,
  );
};

/* Instabilities = the known jointly-interacting states only
   (end+in definition slot; fun-ap's paren). */
let accept_pins = [
  ("let-chain", "2/0/0 of 2 | reverse 1/1"),
  /* diff-derived anchors: +1 stable */
  ("fun-ap", "11/1/0 of 12 | reverse 5/6"),
  ("case-multiline", "12/0/0 of 12 | reverse 6/6"),
  /* reverse convergence +1 (tabs-vs-materialize equivalence work) */
  ("type-adt", "40/2/0 of 42 | reverse 21/21"),
  ("tuple-list", "10/2/0 of 12 | reverse 6/6"),
  ("case-def-inline", "11/1/0 of 12 | reverse 6/6"),
  /* end+in slot symmetric: neither closer glues (multiline form),
     both share the aggregate anchor, so accepting either makes it
     the other's anchor (fresh id) */
  ("case-def-multiline", "10/2/0 of 12 | reverse 5/6"),
];

let accept_tests =
  accept_pins
  |> List.map(~f=((name, pin)) =>
       test_case(
         name ++ " accept",
         `Slow,
         () => {
           let text = List.Assoc.find_exn(corpus, name, ~equal=String.equal);
           let o = run_accept(name, text);
           let shown =
             Printf.sprintf(
               "%d/%d/%d of %d | reverse %d/%d",
               o.a_stable,
               o.a_shifted,
               o.a_failed,
               o.a_total,
               o.r_converged,
               o.r_seqs,
             );
           print_endline(Printf.sprintf("SCORE %s accept: %s", name, shown));
           check(string, name ++ " accept", pin, shown);
         },
       )
     );

/* (program, "restored/incomplete/total") — PINNED like the others */
let pair_pins = [
  ("let-chain", "1/0/1"),
  /* the 3 misses inherit the )@f(3 single: `f(3 + f(4)` is
     byte-identical to a freshly typed wide ap-paren — structural
     evidence destroyed, accepted-inherent */
  ("fun-ap", "3/0/6"),
  ("if-else-inline", "1/0/1"),
  ("if-else-multiline", "1/0/1"),
  ("case-multiline", "6/0/6"),
  ("type-adt", "21/0/21"),
  ("tuple-list", "6/0/6"),
  ("case-def-inline", "6/0/6"), /* end+in restores exactly */
  ("case-def-multiline", "6/0/6"),
];

let pair_tests =
  pair_pins
  |> List.map(~f=((name, pin)) =>
       test_case(
         name ++ " pairs",
         `Slow,
         () => {
           let text = List.Assoc.find_exn(corpus, name, ~equal=String.equal);
           let o = run_pairs(name, text);
           let shown =
             Printf.sprintf(
               "%d/%d/%d",
               o.j_restored,
               o.j_incomplete,
               o.j_total,
             );
           print_endline(Printf.sprintf("SCORE %s pairs: %s", name, shown));
           check(string, name ++ " pairs", pin, shown);
         },
       )
     );

/* (program, full "restored/destroyed/total", prefix same) — PINNED:
   update deliberately when heuristics (or delete semantics) change.
   `destroyed` = the edit merged tokens; not a completion miss. */
let pins = [
  ("let-chain", "6/0/6", "4/0/4"),
  ("fun-ap", "6/2/9", "4/0/4"),
  ("if-else-inline", "6/0/6", "5/0/5"),
  ("if-else-multiline", "6/0/6", "5/0/5"),
  ("case-multiline", "9/0/9", "6/0/6"),
  ("type-adt", "14/2/16", "8/0/8"),
  /* tuple-list's = miss: `let p (1, 2+3) in` reads as a legitimate
     ap-pattern — accepted-inherent, like fun-ap's paren */
  ("tuple-list", "9/0/10", "4/0/4"),
  ("case-def-inline", "9/0/9", "6/0/6"),
  ("case-def-multiline", "9/0/9", "6/0/6"),
];

let scoreboard = (~root, ~perform, text, name, full_pin, prefix_pin) =>
  test_case(
    name,
    `Slow,
    () => {
      let full = run_class(~root, ~perform, ~prefix_only=false, name, text);
      let prefix = run_class(~root, ~perform, ~prefix_only=true, name, text);
      let show = o =>
        Printf.sprintf("%d/%d/%d", o.restored, o.destroyed, o.total);
      print_endline(
        Printf.sprintf(
          "SCORE %s: full %s, prefix %s",
          name,
          show(full),
          show(prefix),
        ),
      );
      check(string, name ++ " full", full_pin, show(full));
      check(string, name ++ " prefix", prefix_pin, show(prefix));
    },
  );

let scoreboard_tests =
  pins
  |> List.map(~f=((name, full, prefix)) => {
       let text = List.Assoc.find_exn(corpus, name, ~equal=String.equal);
       scoreboard(~root=Exp, ~perform=perform_soft, text, name, full, prefix);
     });

/* Delete every delimiter in turn, and then just its last character.
   Require whole completion at every key in addition to recording which
   deletions recover the original program. */
let module_scores = {
  let score = (root, text, name, full, prefix) => {
    let perform = (z, actions) =>
      Some(
        List.fold(
          actions,
          ~init=z,
          ~f=Test_CompletionBoundaries.press(~root),
        ),
      );
    scoreboard(~root, ~perform, text, name, full, prefix);
  };
  let body = text =>
    String.split_lines(text)
    |> List.map(~f=line => String.is_empty(line) ? line : "  " ++ line)
    |> String.concat(~sep="\n");
  let kinds_members = "type T = Int;\nlet f = fun x -> x + 1;\nlet g = if true then 1 else 2;\nlet h = (1, 2);\nlet l = [1, 2];\ntest 1 == 1 end;\nlet c = case 1 | 1 => 2 | _ => 3 end;\nmodule N = {\n  let a = 1;\n  let b = 2\n};\nlet k = let a = 1 in a + 1;\nlet a = 1 in\nlet b = a + 2 in\na + b;\nlet z = 0";
  let option_members = "# the type #\ntype t = None + Some(?);\n\nlet map : (Option, ? -> ?) -> ? = fun (opt, f) ->\n  case opt\n  | None => None\n  | Some(x) => Some(f(x))\n  end;\n\nlet to_list : Option -> [?] = fun opt ->\n  if Option.is_none(opt) then [] else [1]";
  let option_chain = "# the type #\ntype t = None + Some(?) in\n\nlet map : (Option, ? -> ?) -> ? = fun (opt, f) ->\n  case opt\n  | None => None\n  | Some(x) => Some(f(x))\n  end in\n\nlet to_list : Option -> [?] = fun opt ->\n  if Option.is_none(opt) then [] else [1] in\nto_list(None)";
  let kinds = "module M = {\n" ++ body(kinds_members) ++ "\n} in\nM.z";
  let option_shaped =
    "module Option = {\n"
    ++ body(option_members)
    ++ "\n};\nOption.to_list(None)";
  /* On #3705 a bare = can stand alone. Without an opening keyword
     the reader cannot infer which declaration to make. These pins
     count those deletions among the misses. Recovering the opener
     after the colon in map : (Option, ? -> ?) -> ? now restores one
     more annotation in all three library examples. */
  [
    score(Exp, kinds, "in a module", "39/0/55", "17/0/30"),
    score(Mod, kinds_members, "at a Mod root", "35/0/50", "15/0/28"),
    score(
      Mod,
      option_shaped,
      "in a library-style module",
      "29/6/43",
      "11/0/15",
    ),
    score(Mod, option_members, "library-style members", "26/5/37", "11/0/14"),
    score(
      Exp,
      option_chain,
      "library-style let-in control",
      "33/6/42",
      "16/0/17",
    ),
  ];
};

let tests = [
  (
    "CompletionScoreboard",
    scoreboard_tests @ pair_tests @ accept_tests @ module_scores,
  ),
];
