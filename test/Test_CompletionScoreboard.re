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

let build = (text: string): Segment.t =>
  switch (Parser.to_segment(~root=Sort.Exp, text)) {
  | Some(seg) => seg
  | None => fail("corpus does not parse: " ++ text)
  };

/* each program's pairs of closers, the earlier first */
let closer_pairs = (seg: Segment.t) => {
  let measured = CachedSyntax.init(~root=Exp, Zipper.unzip(seg)).measured;
  let closers = Deletions.targets(~measured, ~closers=true, seg);
  List.concat_map(closers, ~f=((_, p1) as c1) =>
    List.filter_map(closers, ~f=((_, p2) as c2) =>
      Point.compare(p1, p2) < 0 ? Some((c1, c2)) : None
    )
  );
};
let delete_pair = (z: Zipper.t, (left, right)): option(Zipper.t) =>
  Option.bind(
    Deletions.delete(~root=Exp, z, right),
    ~f=Deletions.delete(~root=Exp, _, left),
  );

/* Token stream, whitespace/grout-insensitive, shards in place */
/* Pair-deletion class: delete two tiles' closing shards (rightmost
   first), complete jointly; check restoration AND that the joint
   result is delimiter-complete. */

type joint_outcome = {
  j_restored: int,
  j_incomplete: int, /* joint result NOT delimiter-complete */
  j_total: int,
};

let run_pairs = (name: string, text: string): joint_outcome => {
  let seg = build(text);
  let z0 = Zipper.unzip(seg);
  let original = Deletions.tokens(seg);
  List.fold_left(
    ~f=
      (acc, ((tok_l, pt_l: Point.t), (tok_r, pt_r: Point.t)) as pair) => {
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
        switch (delete_pair(z0, pair)) {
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
          let result = CanonicalCompletion.for_editor(~root=Exp, seg);
          let got = Deletions.tokens(result.completed_seg);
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
    closer_pairs(seg),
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
  CanonicalCompletion.for_editor(~root=Exp, seg).insertions
  |> List.concat_map(~f=(i: CanonicalCompletion.insertion) =>
       i.delimiters
       |> List.filter_map(~f=(d: CanonicalCompletion.delimiter_info) =>
            Option.map(d.of_shard, ~f=((tid, _)) =>
              (i.adjacent_id, i.side, d.text, tid)
            )
          )
     );

let run_accept = (name: string, text: string): accept_outcome => {
  let seg = build(text);
  let z0 = Zipper.unzip(seg);
  let accept = (z, tid) =>
    Deletions.perform(~root=Exp, z, ApplyCompletion(One(tid)));
  List.fold_left(
    ~f=
      (acc, ((_, pt_l: Point.t), (_, pt_r: Point.t)) as pair) => {
        switch (delete_pair(z0, pair)) {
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
                      switch (accept(z', tid)) {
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
                Deletions.tokens(
                  CanonicalCompletion.materialize_all(~sort=Sort.Exp, seg),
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
                        accept(z, tid)
                        /* already discharged en route */
                        |> Option.value(~default=z)
                      ),
                  ~init=Some(z'),
                  order,
                );
              let converged =
                Option.exists(final, ~f=zf =>
                  Deletions.tokens(
                    Zipper.unselect_and_zip(~erase_buffer=true, zf),
                  )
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
        }
      },
    ~init={
      a_stable: 0,
      a_shifted: 0,
      a_failed: 0,
      a_total: 0,
      r_converged: 0,
      r_seqs: 0,
    },
    closer_pairs(seg),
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

let scoreboard_tests =
  pins
  |> List.map(~f=((name, full_pin, prefix_pin)) =>
       test_case(
         name,
         `Slow,
         () => {
           let text = List.Assoc.find_exn(corpus, name, ~equal=String.equal);
           let seg = build(text);
           let full = Deletions.sweep(~root=Exp, name, seg);
           let prefix =
             Deletions.sweep(~root=Exp, ~prefix_only=true, name, seg);
           let show = Deletions.show;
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
       )
     );

let tests = [
  ("CompletionScoreboard", scoreboard_tests @ pair_tests @ accept_tests),
];
