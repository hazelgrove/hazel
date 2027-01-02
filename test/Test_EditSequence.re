open Haz3lcore;
open Web;

include EditSequence;

/* A probe survives as the surrounding program changes sort and its
   binder becomes incomplete. Check every prefix while the alias has
   no name, including the click after the list is closed. */
let unfinished_alias = {
  open QCheck.Gen;
  let+ head = oneof_list(["type else", "type in", "type else type in"]);
  [
    Edit(Paste({|let rows = [(a=1, b="x"), (a=2, b="y")] in
^^probe(rows)|})),
    Edit(Move(Start)),
  ]
  @ type_keys(head ++ " [)=>")
  @ [
    Edit(Move(Local(Right, ByToken))),
    Edit(Insert("]")),
    Edit(Move(Local(Right, ByChar))),
    Edit(Unselect),
    Edit(Move(Vertical(Down, ByChar))),
    Edit(Move(Local(Left, ByToken))),
    click(Util.Point.mk(~row=1, ~col=4)),
    Edit(Select(Smart(3, Right))),
  ];
};

let delete_probe = (probe, edit) => [
  Edit(Paste("1 + 2")),
  click(at(0)),
  Edit(Probe(probe)),
  Edit(Select(All)),
  Edit(edit),
  Undo,
  Redo,
];

/* Include structured gestures as well as the keys independently. Follow
   them with further edits, so the next key can expose a latent error. */
let gestures = {
  let across = col => [
    Edit(Paste("if true then else 1")),
    click(at(col)),
    shift(Local(Left, ByChar)),
    shift(Line(Left)),
    shift(Line(Right)),
    backspace,
  ];
  QCheck.Gen.oneof_list([
    [Edit(Insert("#")), backspace, Undo, Redo],
    type_keys("th") @ [Edit(Move(Local(Right, ByChar))), Tab],
    type_keys("[a")
    @ [left, backspace, Undo, Edit(Move(Start))]
    @ type_keys("f("),
    [
      Edit(Paste("let x = 1 in f((?)")),
      Edit(Select(PointToPoint((at(8), at(16))))),
      Edit(Insert("(")),
    ],
    type_keys("if a") @ [Edit(Select(All)), Edit(Insert("(")), Tab],
    delete_probe(ToggleManual, Insert("3")),
    delete_probe(ToggleAuto, Cut),
    across(10),
    across(11),
  ]);
};

let hashes = {
  open QCheck.Gen;
  let* s = CommentExamples.fragments;
  let* p = point(s);
  let* at_end = bool;
  let* insert =
    oneof_list([
      Edit(Insert("#")),
      Edit(Paste("#")),
      Edit(ToggleLineComment),
      Edit(Paste("x #( \")#\" + ^^probe(1)")),
      Edit(Paste("a\n^^fold(2)#")),
    ]);
  let* step =
    oneof_list([backspace, Edit(Destruct(Local(Right, ByChar))), Tab]);
  let+ more = block(~slides=false, s);
  [Edit(Paste(s)), click(p), insert, step, ...more]
  @ [
    Edit(Move(at_end ? End : Start)),
    Edit(Insert("#")),
    backspace,
    Undo,
    Redo,
  ];
};

/* Delete within a quoted token, across two, or in the fragment left
   when wrapping some of its text in the same delimiters. */
let quotes = EditorKeys.quotes;
let quoted_deletion = {
  open QCheck.Gen;
  let* q = oneof_list(quotes);
  let* text = oneof_list(["abcd", "else,=", "a.b12", "x + y", "x=>y"]);
  let prefix = q ++ text;
  let len = Token.length(prefix);
  let* lo = int_range(1, len - 2);
  let* hi = int_range(lo + 1, len - 1);
  let* backwards = bool;
  let select = (a, b) =>
    Edit(
      Select(
        PointToPoint(backwards ? (at(b), at(a)) : (at(a), at(b))),
      ),
    );
  let* (start, stop) =
    oneof_list([
      ([Edit(Paste(prefix ++ q))], hi),
      ([Edit(Paste(prefix ++ q ++ " " ++ prefix ++ q))], len + 2 + hi),
      (
        [
          Edit(Paste(prefix ++ ">=]")),
          select(len, len + 2),
          Edit(Insert(q)),
        ],
        hi,
      ),
    ]);
  let+ delete =
    oneof_list([
      backspace,
      Edit(Destruct(Local(Right, ByChar))),
      Edit(Cut),
    ]);
  start @ [select(lo, stop), delete, Edit(Destruct(Line(Left)))];
};

let histories_of = (~min_blocks=6, ~max_blocks=21, ~slide=?, ()) => {
  open QCheck.Gen;
  let* s = source(~slide?, ());
  let* initial =
    if (String.length(s) > 100) {
      return([Edit(Paste(s))]);
    } else {
      oneof_weighted([
        (9, return(type_keys(s))),
        (9, return([Edit(Paste(s))])),
        (1, gestures),
        (1, unfinished_alias),
        (3, hashes),
        (2, quoted_deletion),
      ]);
    };
  let* p = point(s);
  let+ steps =
    list_size(
      int_range(min(min_blocks, max_blocks), max_blocks),
      block(~slides=Option.is_some(slide), s),
    );
  initial @ [click(p), ...List.concat(steps)];
};

let histories = histories_of();

let stack = exn =>
  Js_of_ocaml.Js_error.of_exn(exn)
  |> Option.bind(~f=Js_of_ocaml.Js_error.stack)
  |> Option.value(~default="");

/* With edit-traces.cjs the first project frame is the caller of e.g.
   invalid_arg. Otherwise keep the JS location or the exception itself. */
let location = exn => {
  let frames = String.split_lines(stack(exn));
  switch (
    List.find(frames, ~f=line =>
      String.is_prefix(line, ~prefix="    at src/")
    )
  ) {
  | Some(line) => String.strip(line)
  | None =>
    List.find(frames, ~f=line =>
      String.is_substring(line, ~substring=".js:")
      && !
           List.exists(
             ["caml_", "at failwith ", "at invalid_arg "], ~f=substring =>
             String.is_substring(line, ~substring)
           )
    )
    |> Option.map(~f=String.strip)
    |> Option.value(~default=Exn.to_string(exn))
  };
};

/* Stop a history on its first exception. Keep drawing independent histories
   so a common failure does not hide a second one in the same seed. */
let check = (~start, ~evaluate=?, ~attempt, keys) => {
  let prefix = ref([]);
  let record = key => {
    attempt();
    prefix := [key, ...prefix^];
  };
  switch (run(~evaluate?, ~observe=start(), ~attempt=record, keys)) {
  | () => None
  | exception (Mismatch(kind, what, details)) =>
    Some(((kind, what), List.rev(prefix^), details))
  | exception e =>
    Some((
      ("crashes", location(e)),
      List.rev(prefix^),
      Exn.to_string(e) ++ "\n" ++ stack(e),
    ))
  };
};

let shrink =
  EditorKeys.shrink(
    ~paste=
      fun
      /* Only a literal paste owns clipboard text here. PasteClipboard
         reads an earlier copy and other keys have no paste to shrink. */
      | Edit(Paste(s)) => Some(s)
      | _ => None,
    ~of_paste=s =>
    Edit(Paste(s))
  );

/* Replaying a whole slide can be expensive. Stop shrinking when the
   replay budget runs out and keep the shortest prefix found so far. */
let shorten = (~check, ~max_shrinks, fault) => {
  let remaining = ref(max_shrinks);
  let rec go = ((where, keys, _) as fault) => {
    let same = smaller => {
      decr(remaining);
      check(~attempt=() => (), smaller)
      |> Option.filter(~f=((line, _, _)) => Poly.equal(where, line));
    };
    switch (
      shrink(keys)
      |> QCheck.Iter.map(same)
      |> QCheck.Iter.find(result =>
           remaining^ == 0 || Option.is_some(result)
         )
      |> Option.join
    ) {
    | None => fault
    | Some(found) => remaining^ == 0 ? found : go(found)
    };
  };
  go(fault);
};

let law =
    (
      ~quick=5,
      ~count=500,
      ~cases=histories,
      ~slow_cases=?,
      ~parts=?,
      ~max_shrinks=Int.max_value,
      ~evaluate=?,
      ~kinds=[],
      ~start=((), _, _, _, _) => (),
      name,
    ) => {
  let check = check(~start, ~evaluate?);
  let actions = QuickAndSlow.aim("actions tried");
  let counts =
    List.map(["crashes", "caret", "ids", ...kinds], ~f=k =>
      (k, QuickAndSlow.aim(k))
    );
  let aims = [actions, ...List.map(counts, ~f=snd)];
  let faults = ref([]);
  let trial = keys => {
    switch (check(~attempt=() => QuickAndSlow.reach(actions), keys)) {
    | None => ()
    | Some((where, prefix, _) as found) =>
      QuickAndSlow.reach(
        List.Assoc.find_exn(counts, fst(where), ~equal=String.equal),
      );
      let is_shorter = ((line, keys, _)) =>
        Poly.equal(line, where) && List.length(keys) <= List.length(prefix);
      if (!List.exists(faults^, ~f=is_shorter)) {
        faults :=
          [
            found,
            ...List.filter(faults^, ~f=((line, _, _)) =>
                 !Poly.equal(line, where)
               ),
          ];
      };
    };
    true;
  };
  QuickAndSlow.law(
    ~quick,
    ~count,
    ~aims,
    ~parts?,
    ~slow_cases=?
      Option.map(slow_cases, ~f=cases => QCheck.make(~print=show, cases)),
    name,
    QCheck.make(~print=show, cases),
    trial,
  )
  |> List.map(~f=((name, speed, draw)) => {
       let report = () => {
         faults := [];
         draw();
         if (!List.is_empty(faults^)) {
           let example = fault => {
             let ((kind, what), keys, details) =
               shorten(~check, ~max_shrinks, fault);
             let label = String.equal(kind, "crashes") ? "CRASH" : kind;
             let summary =
               Printf.sprintf("%s %s\n%s", label, what, show(keys));
             (summary, summary ++ "\n" ++ details);
           };
           let by_line = ((a, _, _), (b, _, _)) => Poly.compare(a, b);
           let (summaries, examples) =
             List.sort(faults^, ~compare=by_line)
             |> List.map(~f=example)
             |> List.unzip;
           let counts =
             List.map(aims, ~f=(aim: QuickAndSlow.aim) =>
               Printf.sprintf("%d %s", aim.reached, aim.what)
             )
             |> String.concat(~sep=", ");
           raise(
             QuickAndSlow.Counterexample(
               String.concat(~sep="\n", summaries),
               counts ++ "\n" ++ String.concat(~sep="\n\n", examples),
             ),
           );
         };
       };
       (name, speed, report);
     });
};

/* When an unfinished case stands in the wrong sort, the scrutinee
   can reach statics without a single rule delimiter. */
let no_rules =
  Alcotest.test_case(
    "statics for a stranded case with no rules",
    `Quick,
    () => {
      let replay = keys =>
        run(~observe=(_, _, _, _) => (), ~attempt=_ => (), keys);
      List.iter(
        [":{case", ":{case x", ":{case x end", "type case;T="],
        ~f=text => {
          replay([Edit(Paste(text))]);
          replay(type_keys(text));
        },
      );
    },
  );

let across_forms =
  Alcotest.test_case(
    "edit across delimiters and inside a module",
    `Quick,
    () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let paste = text => Edit(Paste(text));
      let play = keys =>
        run(~attempt=_ => (), ~observe=(_, _, _, _) => (), keys);
      play([
        paste("let m = {\n  let a = 1;\n\n} in m"),
        click(Util.Point.mk(~row=2, ~col=0)),
        ...type_keys("case a |"),
      ]);
      play([paste("type t = Int in "), select(13, 16), paste("")]);
      play([
        paste("xe y"),
        select(0, 1),
        Edit(Insert("(")),
        select(0, 5),
        Edit(Insert("(")),
      ]);
      play([
        paste("x y"),
        select(1, 2),
        Edit(Copy),
        select(2, 3),
        PasteClipboard,
        click(at(0)),
        PasteClipboard,
      ]);
      List.iter(
        [
          ("let x = 1 in 2", 2, 3),
          ("type t = Int in 1", 0, 1),
          ("if a then b else c", 6, 8),
          ("let x = 1 in 2", 10, 11),
          ("let x = 1 in f((?)", 8, 16),
        ],
        ~f=((s, a, b)) =>
        List.iter(["(", "[", "{"], ~f=c =>
          play([
            paste(s),
            select(a, b),
            Edit(Insert(c)),
            Edit(Unselect),
            Edit(Insert("a")),
            Undo,
            Undo,
          ])
        )
      );
    },
  );

let multiline =
  Alcotest.test_case(
    "a probe can read every row of a pasted multiline token", `Quick, () =>
    List.iter(
      ["\"\n", "\"a\nb\"", "#(abc\ndef)#", "\"a\n\nb\""],
      ~f=text => {
        let pasted = Edit(Paste(text));
        let rows = String.split(text, ~on='\n') |> List.length;
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Paste(_)) =>
                let measured =
                  Page.Update.get_editor(m.current).editor.syntax.measured;
                Alcotest.(check(int))(
                  text,
                  rows,
                  Measured.total_rows(measured),
                );
              | _ => ()
              },
          [pasted, Edit(Probe(ToggleAuto)), Undo, Redo],
        );
      },
    )
  );

let unsafe_wrap =
  Alcotest.test_case(
    "decline the line alternative to an unsafe block", `Quick, () =>
    run(
      ~attempt=_ => (),
      ~observe=
        (before, key, _, after) =>
          switch (key) {
          | Edit(Insert("#")) =>
            Alcotest.(check(bool))(
              "unbalanced selection",
              true,
              Insert.unsafe_comment_wrap(zipper(before)),
            );
            Alcotest.(check(bool))(
              "unchanged selection",
              true,
              Zipper.equal(zipper(before), zipper(after)),
            );
          /* Setup keys before the disputed "#" wrap have no wrap assertion. */
          | _ => ()
          },
      [Edit(Paste(")#")), Edit(Select(All)), Edit(Insert("#"))],
    )
  );

let split_comment =
  Alcotest.test_case(
    "delete a lone # after wrapping part of a comment",
    `Quick,
    () => {
      let play = (start, a, b, edge, delete, expected) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Destruct(_)) =>
                Alcotest.(check(string))(
                  "only the outer # on that side is removed",
                  expected,
                  Printer.of_zipper(~holes="", ~concave_holes="", zipper(m)),
                )
              | _ => ()
              },
          start
          @ [
            click(at(a)),
            shift(Point(at(b), Some(ByChar))),
            Edit(Insert("#")),
            Edit(Move(Line(edge))),
            delete,
          ],
        );
      play(
        [Edit(Paste("#(f((!  ) f((! ))#"))],
        13,
        8,
        Left,
        Edit(Destruct(Local(Right, ByChar))),
        "(f((!  #() f(()#! ))#",
      );
      play(type_keys("#(abc)#"), 3, 4, Right, backspace, "#(a#(b)#c)");
    },
  );

/* Splitting the comment exposes three spaces, the distance from
   the first opening parenthesis to the next. */
let recut_ids =
  Alcotest.test_case(
    "wrapping the end of a comment preserves the following pairs",
    `Quick,
    () => {
      let pairs = m =>
        zipper(m)
        |> Zipper.zip
        |> Segment.tiles
        |> List.filter_map(~f=t =>
             List.equal(String.equal, Tile.effective_label(t), ["(", ")"])
               ? Some(Util.Id.show(t.id)) : None
           );
      let play = selection =>
        run(
          ~attempt=_ => (),
          ~observe=
            (before, key, _, after) =>
              switch (key) {
              | Edit(Insert(_)) =>
                let ids = pairs(before);
                Alcotest.(check(int))("pairs", 2, List.length(ids));
                Alcotest.(check(list(string)))(
                  "same pairs",
                  ids,
                  pairs(after),
                );
              | _ => ()
              },
          [Edit(Paste("#(   b)#\n(1)(2)"))]
          @ selection
          @ [Edit(Insert("\""))],
        );
      play([click(at(4)), shift(Line(Right))]);
      play([Edit(Select(PointToPoint((at(6), at(4)))))]);
    },
  );

/* After accepting a case around a bare rule, break the new end.
   Pretty puts the remaining case on a line of its own. The rule
   needs another wrapper while the first case still owns its ID. */
let wrap_again =
  Alcotest.test_case(
    "a rule separated from its accepted case",
    `Quick,
    () => {
      let check_wrap = z => {
        let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
        let wrapper = () =>
          switch (
            CanonicalCompletion.for_make_term(seg).shard_records
            |> List.filter(~f=(r: CanonicalCompletion.shard_record) =>
                 List.is_empty(r.original_shards)
               )
          ) {
          | [r] => r.tile_id
          | _ => Alcotest.fail("expected a new case around the rules")
          };
        let id = wrapper();
        Alcotest.(check(bool))(
          "wrapper is fresh",
          false,
          List.mem(Segment.IDs.all(seg), id, ~equal=Util.Id.equal),
        );
        Alcotest.(check(bool))(
          "wrapper is stable",
          true,
          Util.Id.equal(id, wrapper()),
        );
      };
      let delete = Edit(Destruct(Local(Right, ByChar)));
      let play = (start, opener, closer) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) =>
              switch (key) {
              | Edit(Move(Line(Left))) => check_wrap(zipper(m))
              | _ => ()
              },
          start
          @ [
            click(at(4)),
            opener,
            Edit(ApplyCompletion(All)),
            Edit(Move(Line(Right))),
            closer,
            /* A line break after the `case`, and no indentation */
            click(at(4)),
            Edit(Insert("\n")),
            click(Util.Point.mk(~row=1, ~col=0)),
            delete,
            delete,
            delete,
            Edit(Move(Line(Left))),
            Edit(ApplyCompletion(All)),
            Undo,
            Redo,
          ],
        );
      play(type_keys("case|(="), Edit(Insert("x")), Edit(Paste("f")));
      play([Edit(Paste("case|x=>"))], backspace, backspace);
      play(
        [Edit(Paste("case|1=>0|2=>1"))],
        backspace,
        Edit(Insert("f")),
      );
    },
  );

let recut_caret =
  Alcotest.test_case(
    "A deletion keeps the caret at the cut when the fragment splits into tokens",
    `Quick,
    () => {
      let select = (a, b) => Edit(Select(PointToPoint((at(a), at(b)))));
      let caret = Alcotest.testable(Zipper.pp_caret, Zipper.equal_caret);
      let play = (q, a, b, expected, after_line) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) => {
              let z = zipper(m);
              switch (key) {
              | Edit(Destruct(Local(_))) =>
                Alcotest.(check(pair(caret, option(string))))(
                  "cut",
                  expected,
                  (z.caret, Zipper.caret_token(z)),
                )
              | Edit(Destruct(Line(_))) =>
                Alcotest.(check(string))(
                  "delete to start",
                  after_line,
                  Printer.of_zipper(~holes="", ~concave_holes="", z),
                )
              | _ => ()
              };
            },
          [
            Edit(Paste(q ++ "else,=>=]")),
            select(9, 7),
            Edit(Insert(q)),
            select(a, b),
            backspace,
            Edit(Destruct(Line(Left))),
          ],
        );
      /* Wrapping part of a line note stays inside that note. */
      List.iter(quotes, ~f=q =>
        if (Token.is_comment_delim(q)) {
          play(q, 4, 2, (Inner(1), Some("#ee,=#(>=)#]")), "e,=#(>=)#]");
          play(q, 1, 4, (Inner(0), Some("#e,=#(>=)#]")), "e,=#(>=)#]");
        } else {
          let after_line = "e,=" ++ q ++ ">=" ++ q ++ "]" ++ q;
          play(q, 4, 2, (Inner(0), Some("ee")), after_line);
          play(q, 1, 4, (Outer, Some("e")), after_line);
        }
      );
    },
  );

let put_down_over_partial_string =
  Alcotest.test_case(
    "Tab putting down a delimiter after a partial string selection stays Outer",
    `Quick,
    () => {
      let check_seq = (sel_dir: Util.Direction.t, next_dir: Util.Direction.t) =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, m) => {
              view_page(m);
              switch (key) {
              | Tab =>
                Alcotest.(check(bool))(
                  "caret stays Outer after Put_down",
                  true,
                  Zipper.equal_caret(Outer, zipper(m).caret),
                )
              | _ => ()
              };
            },
          [
            Edit(Paste("type ")),
            Edit(Paste("\"")),
            Edit(Select(Resize(Local(sel_dir, ByChar)))),
            Tab,
            Edit(Select(Resize(Local(next_dir, ByChar)))),
          ],
        );
      check_seq(Right, Left);
      check_seq(Left, Right);
    },
  );

let visible_ids = source => Util.Id.Set.of_list(Segment.IDs.all(source));

/* Each annotation must still refer to the same visible pieces.
   Two independently completed holes may have different synthetic ids. */
let same_sites = (visible, a, b) => {
  let sites = (ann: Language.IdTagged.IdTag.t) =>
    List.map(ann.ids, ~f=id =>
      Option.some_if(Util.Id.Set.mem(visible, id), id)
    );
  Language.Grammar.equal_exp_t(
    (x, y) => List.equal(Option.equal(Util.Id.equal), sites(x), sites(y)),
    a,
    b,
  );
};

let same_program = (visible, a, b) =>
  same_sites(visible, a, b)
  && Language.Equality.syntactic_with_annotations.exp(a, b);

/* Rebuild from the visible pieces, bypassing both semantic parse caches. */
let rebuild = source => {
  let (masks, completed) = Test_RoundtripFuzz.complete(source);
  MakeTerm.go_impl(~masks, completed).term;
};

/* Recheck the verified term with its own ids. A second completion of
   `:[2`, for instance, gives its missing pieces different ids. */
let recheck = (~settings, z, term) =>
  CachedStatics.init_from_term(
    ~settings,
    ~is_dynamic_term=false,
    /* Statics.mk keys its memo table on the expected type too. Give the
       same SynSwitch expectation a fresh id so this check always misses. */
    ~ana=Language.Typ.fresh(Unknown(SynSwitch)),
    ~probe_ids=CachedStatics.probe_ids_of_zipper(z),
    term,
  );

let same_marks = (cached: CachedStatics.t, fresh: CachedStatics.t) => {
  let marks = Test_Statics_Prelude.collect_errors;
  Language.Id.Map.equal(
    List.equal(Test_Statics_Prelude.equal_mark),
    marks(cached.info_map),
    marks(fresh.info_map),
  );
};

/* Even a site with no marks supplies types to the inspector. Only compare
   entries for written pieces, since statics also creates its own sites. */
let same_source_info = (visible, cached, fresh) => {
  open Language;
  let types = (info: Info.t) =>
    switch (info) {
    | InfoExp({ syn_ty, elab_syn_ty, _ }) => [syn_ty, elab_syn_ty]
    | InfoPat({ syn_ty, ty, _ }) => [syn_ty, ty]
    | InfoTyp({ ty, _ }) => [ty]
    | InfoMod({ ty, _ }) => Option.to_list(ty)
    | InfoTPat(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | InfoDrv(_)
    | Secondary(_) => []
    };
  let same = (a, b) =>
    Sort.equal(Info.sort_of(a), Info.sort_of(b))
    && List.equal(Typ.equal, types(a), types(b));
  List.for_all(Util.Id.Set.to_list(visible), ~f=id =>
    Option.equal(same, Id.Map.find(cached, id), Id.Map.find(fresh, id))
  );
};

let same_statics = (~visible, cached: CachedStatics.t, fresh: CachedStatics.t) => {
  if (!same_source_info(visible, cached.info_map, fresh.info_map)) {
    wrong("fresh", "source info", "different entries or inferred types");
  };
  if (!same_marks(cached, fresh)) {
    wrong("fresh", "marks", "different marks or sites");
  };
  if (!List.equal(Util.Id.equal, cached.warning_ids, fresh.warning_ids)) {
    wrong("fresh", "warnings", "different warning sites");
  };
  if (!same_program(visible, cached.elaborated, fresh.elaborated)) {
    wrong("fresh", "elaboration", "different from fresh statics");
  };
};

/* Stuck values must retain their operands as well as any captured environment. */
let same_value = (a, b) =>
  Test_Evaluator_Prelude.value_comparison(
    ~ignore_unknown_provenance=false,
    (),
  ).
    equal(
    a,
    b,
  );

/* A result delivered to the cell must agree with evaluation without reuse. */
let same_result = (cached, fresh) => {
  Language.ProgramResult.(
    switch (cached, fresh) {
    | (ResultOk(a), ResultOk(b)) when same_value(a.result, b.result) => ()
    /* An edit may introduce divergence. Exhausting the same step budget
       on both sides agrees only on that bounded observation. */
    | (ResultFail(Timeout), ResultFail(Timeout)) => ()
    /* A pending result or even a shared evaluator error gives no value.
       Any new outcome must fail until we define how to compare it. */
    | _ =>
      wrong("fresh", "evaluation", "the cell and a new evaluation disagree")
    }
  );
};

let timeout_agreement =
  Alcotest.test_case(
    "a timeout agrees only with another timeout",
    `Quick,
    () => {
      open Language;
      let timeout = ProgramResult.ResultFail(Timeout);
      let value =
        ProgramResult.ResultOk({
          ProgramResult.result: IdTagged.FreshGrammar.Exp.int(1),
          state: EvaluatorState.empty,
        });
      same_result(timeout, timeout);
      let rejects = (a, b) =>
        switch (same_result(a, b)) {
        | exception (Mismatch("fresh", "evaluation", _)) => ()
        | () => Alcotest.fail("a one-sided timeout passed")
        };
      rejects(timeout, value);
      rejects(value, timeout);
    },
  );

let agrees_after_key = (m: History.Model.t) => {
  let cell = Option.value_exn(scratch_cell(m));
  let settings = m.current.globals.settings.core;
  let z = zipper(m);
  let syntax = cell.editor.editor.syntax;
  if (!Poly.equal(syntax.segment, Zipper.unselect_and_zip(z))
      || !
           List.equal(
             Util.Id.equal,
             syntax.selection_ids,
             Selection.selection_ids(z.selection),
           )) {
    wrong("fresh", "syntax", Test_Editing.printer(z));
  };
  let cached = CodeEditable.Model.get_statics(cell.editor);
  let source = MakeTerm.semantic_source(z);
  let visible = visible_ids(source);
  if (!same_program(visible, cached.term, rebuild(source))) {
    wrong("fresh", "semantic term", Test_Editing.printer(z));
  };
  let fresh = recheck(~settings, z, cached.term);
  same_statics(~visible, cached, fresh);
  same_result(
    Util.Calc.get_value(cell.result.result),
    evaluate_program(~settings, ~prev=Language.IncrEval.empty, fresh),
  );
};

/* Retyping identical text changes the sites. Dropping its errors
   alone must also be observable. */
let different_observations =
  Alcotest.test_case(
    "fresh checks distinguish hole operands, visible sites and marks",
    `Quick,
    () => {
      let hole = n => {
        open Language;
        let int = IdTagged.FreshGrammar.Exp.int;
        Exp.fresh(MultiHole([Exp(int(1)), Exp(int(n))]));
      };
      Alcotest.(check(bool))(
        "same operands",
        true,
        same_value(hole(2), hole(2)),
      );
      Alcotest.(check(bool))(
        "stale operand",
        false,
        same_value(hole(2), hole(3)),
      );
      let parse = () =>
        Option.value_exn(Parser.to_zipper(~root=Exp, "1 + true"));
      let z = parse();
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let other = MakeTerm.from_zip_for_sem(parse(), ~root=Exp).term;
      let source = MakeTerm.semantic_source(z);
      let fresh = recheck(~settings=Language.CoreSettings.on, z, term);
      let again = recheck(~settings=Language.CoreSettings.on, z, term);
      Alcotest.(check(bool))(
        "independent statics maps",
        false,
        phys_equal(fresh.info_map, again.info_map),
      );
      Alcotest.(check(bool))(
        "different ids",
        false,
        same_sites(visible_ids(source), term, other),
      );
      let folded =
        Option.value_exn(Parser.to_zipper(~root=Exp, "^^fold((1, 2))"));
      let folded_term = MakeTerm.from_zip_for_sem(folded, ~root=Exp).term;
      let folded_source = MakeTerm.semantic_source(folded);
      let stale_inner =
        Language.Exp.map_term(
          ~f_exp=
            (continue, e) =>
              switch (e.term) {
              | Atom(Int(n)) when Util.Bigint.(equal(n, of_int(1))) =>
                Language.Exp.fresh(e.term)
              /* Only the inner literal changes id in this negative control. */
              | _ => continue(e)
              },
          folded_term,
        );
      Alcotest.(check(bool))(
        "different inner projector id",
        false,
        same_sites(visible_ids(folded_source), folded_term, stale_inner),
      );
      Alcotest.(check(bool))(
        "missing marks",
        false,
        same_marks(
          fresh,
          {
            ...fresh,
            info_map: CachedStatics.empty.info_map,
          },
        ),
      );
    },
  );

let different_source_info =
  Alcotest.test_case(
    "a correct value can hide stale statics at a source site",
    `Quick,
    () => {
      open Language;
      let z = Option.value_exn(Parser.to_zipper(~root=Exp, "1 + 2"));
      let visible = visible_ids(MakeTerm.semantic_source(z));
      let term = MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
      let fresh = recheck(~settings=CoreSettings.on, z, term);
      let rejects =
          (~info_map=fresh.info_map, ~elaborated=fresh.elaborated, what) => {
        let cached = {
          ...fresh,
          info_map,
          elaborated,
        };
        switch (same_statics(~visible, cached, fresh)) {
        | exception (Mismatch("fresh", part, _)) =>
          Alcotest.(check(string))("detected difference", what, part)
        | () => Alcotest.fail("missed stale " ++ what)
        };
      };
      rejects(~info_map=Statics.Map.empty, "source info");
      let info_map =
        Statics.Map.update_exp(
          Exp.rep_id(term),
          info =>
            {
              ...info,
              syn_ty: IdTagged.FreshGrammar.Typ.bool(),
            },
          fresh.info_map,
        );
      rejects(~info_map, "source info");
      let e = fresh.elaborated;
      let elaborated = {
        ...e,
        annotation: {
          ...e.annotation,
          ids: [Id.mk()],
        },
      };
      rejects(~elaborated, "elaboration");
    },
  );

let evaluates =
  Alcotest.test_case(
    "an edit after a move agrees with a fresh check",
    `Quick,
    () => {
      let expected = ref(["3", "3", "33"]);
      run(
        ~evaluate=evaluate_scratch,
        ~attempt=_ => (),
        ~observe=
          (_, _, _, after) => {
            agrees_after_key(after);
            switch (shown_value(after)) {
            | Some({ term: Atom(Int(n)), _ }) =>
              Alcotest.(check(string))(
                "shown value",
                List.hd_exn(expected^),
                Util.Bigint.to_string(n),
              );
              expected := List.tl_exn(expected^);
            | Some(_)
            | None => Alcotest.fail("the cell should show an integer")
            };
          },
        [
          Edit(Paste("1 + 2")),
          Edit(Move(Line(Left))),
          Edit(Insert("3")),
        ],
      );
      Alcotest.(check(int))("all steps", 0, List.length(expected^));
    },
  );

let wide_line_end =
  Alcotest.test_case(
    "A click can land after a wide character and the text following it",
    `Quick,
    () => {
      let rand = Stdlib.Random.State.make([|42|]);
      let points = QCheck.Gen.generate(~rand, ~n=64, point("😀x"));
      Alcotest.(check(bool))(
        "end of line",
        true,
        List.exists(points, ~f=(p: Util.Point.t) => p.col == 3),
      );
    },
  );

/* The function stands where the point's label should be, so the point's error
   mark is drawn at both. The result shows the function as a fold, which has
   the same id as the hidden `fun`: the mark must not look for the latter.
   What is drawn at the end must be that result, else nothing is tested. */
let point_before_function =
  Alcotest.test_case("a point before a function, evaluated", `Quick, () =>
    List.iter(
      [
        type_keys(".fun"),
        type_keys("fun x -> x") @ [Edit(Move(Start)), Edit(Insert("."))],
      ],
      ~f=keys => {
        let value = ref(None);
        run(
          ~evaluate=evaluate_scratch,
          ~attempt=_ => (),
          ~observe=
            (_, _, _, m) => {
              view_page(m);
              value := shown_value(m);
            },
          keys,
        );
        switch (value^) {
        | Some({
            term:
              Dot(_, { term: MultiHole([Exp({ term: Fun(_), _ })]), _ }),
            _,
          }) =>
          ()
        | Some(_)
        | None => Alcotest.fail("the result is not a point before a function")
        };
      },
    )
  );

/* An unmatched closing parenthesis can leave the ascription among its
   own parents. Inspecting the name must still present the binding. */
let inspect_unfinished_binding =
  Alcotest.test_case(
    "inspect a name before an unmatched parenthesis",
    `Quick,
    () => {
      let inspected = ref(None);
      run(
        ~attempt=_ => (),
        ~observe=
          (_, _, _, m) => {
            view_page(m);
            let cell = Option.value_exn(scratch_cell(m));
            let statics = CodeEditable.Model.get_statics(cell.editor);
            inspected := Indicated.presented_ci(zipper(m), statics.info_map);
          },
        [
          Edit(Paste("1)=")),
          Edit(Move(Start)),
          Edit(Paste("let n:Int=")),
          click(at(5)),
        ],
      );
      switch (inspected^) {
      | Some(InfoPat({ user_term: { term: Var("n"), _ }, _ })) => ()
      /* Every other inspector result, including no selection, fails:
         this click must identify exactly the pattern binding n. */
      | _ => Alcotest.fail("expected to inspect the binding of n")
      };
    },
  );

/* The source slider stands on 3. Beside `-.` the result keeps a
   slider for the promoted float, including after editing a line break. */
let slider_beside_float =
  Alcotest.test_case("a slider beside a float operator, evaluated", `Quick, () =>
    List.iter(
      [
        (
          [Edit(Paste("^^slider(3)i")), Edit(Move(Start))]
          @ type_keys("-."),
          "? -. ^^sliderf(3.0) i ?",
        ),
        (
          [
            Edit(Paste("i\n^^slider(3)")),
            Edit(Move(Point(Util.Point.mk(~row=1, ~col=0), None))),
          ]
          @ type_keys("in-."),
          "i in ? -. ^^sliderf(3.0)",
        ),
      ],
      ~f=((keys, expected)) => {
        let shown = ref("");
        run(
          ~evaluate=evaluate_scratch,
          ~attempt=_ => (),
          ~observe=
            (_, _, _, m) => {
              view_page(m);
              shown :=
                Option.value_map(
                  shown_value(m),
                  ~default="",
                  ~f=_ => {
                    let (_, editor) =
                      selectable_result(Option.value_exn(scratch_cell(m)));
                    Printer.of_zipper(~holes="?", editor.editor.state.zipper);
                  },
                );
            },
          keys,
        );
        Alcotest.(check(string))("the result", expected, shown^);
      },
    )
  );

/* Each paste checks the selectable result and the drawer on the page. */
let pasted_results = (name, examples) =>
  Alcotest.test_case(name, `Quick, () =>
    List.iter(examples, ~f=text =>
      run(
        ~evaluate=evaluate_drawer,
        ~attempt=_ => (),
        ~observe=(_, _, _, m) => check_drawer(text, m),
        [Edit(Paste(text))],
      )
    )
  );

/* A result can hold a form that nobody finished, whose operand is missing. */
let unfinished_result =
  Alcotest.test_case("a result that ends in an unfinished form", `Quick, () =>
    List.iter(
      ["} in let [= {let]", "} let [s = {let]", "+} in let c[s = { let] x"],
      ~f=text => {
        let has_result = ref(false);
        run(
          ~evaluate=evaluate_scratch,
          ~attempt=_ => (),
          ~observe=
            (_, _, _, m) => {
              view_page(m);
              has_result := Option.is_some(shown_value(m));
            },
          [Edit(Paste(text))],
        );
        Alcotest.(check(bool))(text, true, has_result^);
      },
    )
  );

/* Each use of a livelit starts from the same default model. */
let two_livelits =
  Alcotest.test_case(
    "type one livelit twice",
    `Quick,
    () => {
      let last = ref(None);
      run(
        ~attempt=_ => (),
        ~observe=
          (_, _, _, m) => {
            view_page(m);
            last := Some(zipper(m));
          },
        type_keys("^slider + ^slider "),
      );
      let parsed =
        MakeTerm.from_zip_for_sem(Option.value_exn(last^), ~root=Exp);
      Alcotest.(check(int))(
        "both expanded",
        2,
        List.length(parsed.projector_list),
      );
    },
  );

let shown_twice =
  pasted_results(
    "a result that shows one thing twice",
    ["let f = fun x -> x in (f, f)", "let t = (1, 2, 3) in (t, t)"],
  );

let holes_twice =
  pasted_results(
    "a result that shows the same hole twice",
    ["let x = ? in (x, x)", "let x = 1 2 3 in (x, x)"],
  );

/* The inner offset belongs to the comment after the expanding livelit.
   Pasting a lone hash leaves the caret outside an unfinished comment.
   Replace it by typing the opener to put the caret inside the pair. */
let livelit_comment =
  Alcotest.test_case(
    "expanding a livelit leaves the caret in the following comment",
    `Quick,
    () => {
      let play = keys =>
        run(
          ~attempt=_ => (),
          ~observe=
            (_, key, _, after) =>
              switch (key) {
              | Redo
              | Edit(Insert("x")) =>
                let z = zipper(after);
                let (left, _) = z.relatives.siblings;
                Alcotest.(check(bool))(
                  "livelit",
                  true,
                  switch (List.last(left)) {
                  | Some(Projector({ kind: Livelit, _ })) => true
                  | _ => false
                  },
                );
                Alcotest.(check(option(string)))(
                  "inside comment",
                  Some(Poly.equal(key, Redo) ? "#()#" : "#(x)#"),
                  Zipper.caret_token(z),
                );
              | _ => ()
              },
          keys @ [Undo, Redo, Edit(Insert("x"))],
        );
      List.iter(["^slider", "^emotion"], ~f=name =>
        play([
          Edit(Paste("=")),
          Edit(Paste(name ++ " #")),
          backspace,
          Edit(Insert("#")),
          Edit(Insert("(")),
        ])
      );
      /* Pasting the same selection back leaves the name in the comment. */
      let stop = Util.Point.mk(~row=1, ~col=12);
      let text = "#(ab)#\n#(^slider )#\n#(c)#";
      run(
        ~attempt=_ => (),
        ~observe=
          (_, key, _, m) =>
            switch (key) {
            | Redo
            | Edit(Insert("x")) =>
              Alcotest.(check(string))(
                "no trigger in a comment",
                Poly.equal(key, Redo) ? text : "#(ab)#\n#(^slider )#x\n#(c)#",
                Printer.of_zipper(~holes="", ~concave_holes="", zipper(m)),
              )
            | _ => () /* Check the restored paste and the next keystroke. */
            },
        [
          Edit(Paste(text)),
          Edit(Select(PointToPoint((at(2), stop)))),
          Edit(Copy),
          PasteClipboard,
          Undo,
          Redo,
          Edit(Insert("x")),
        ],
      );
    },
  );

/* A result can have a float where the source has an integer slider. */
let promoted_slider =
  Alcotest.test_case(
    "The slider displays the literal in the result",
    `Quick,
    () => {
      let has = (kind, z) =>
        Segment.exists_deep(
          Zipper.zip(z),
          ~f=
            fun
            | Projector(p) => ProjectorCore.Kind.equal(p.kind, kind)
            | Tile(_)
            | Secondary(_)
            | Grout(_) => false,
        );
      run(
        ~attempt=_ => (),
        ~evaluate=evaluate_scratch,
        ~observe=
          (_, _, _, m) => {
            view_page(m);
            Alcotest.(check(bool))("source", true, has(Slider, zipper(m)));
            Alcotest.(check(bool))(
              "result",
              true,
              Option.exists(
                scratch_cell(m),
                ~f=cell => {
                  let (_, editor) = selectable_result(cell);
                  has(SliderF, editor.editor.state.zipper);
                },
              ),
            );
          },
        [Edit(Paste("^^slider(1)>.="))],
      );
    },
  );

let select_across_pastes =
  Alcotest.test_case(
    "select across two type declarations pasted one after the other",
    `Quick,
    () =>
    run(
      ~attempt=_ => (),
      ~observe=(_, _, _, m) => view_page(m),
      [
        Edit(Paste("type A(x, y) = (x, y) in ")),
        Edit(Paste("type B(x, y) = (y, x) in 0")),
        Edit(Select(All)),
      ],
    )
  );

/* A result writes the declaration of a constructor around it where that has
   ended. A card reads its constructors as text, and the declaration is new
   syntax, which has ids of its own. */
let shows_ended_constructors =
  pasted_results(
    "a result with constructors whose declarations have ended",
    [
      /* Both the fold and B are printed from the ended declaration. */
      "(type T=B+^^fold(1) in B)",
      ")) in\nlet card: (+Spades, +Jack) = ^^card((Spades, Jack)) in",
      "let (bad, Result) = (type t = Error(?) + Ok(?) in Ok)(1) in ?",
    ],
  );

/* A fold may share the id of the outer function. Even a second function
   inside that fold needs its own id. */
let fold_identity =
  Alcotest.test_case(
    "only the function represented by a fold shares its id",
    `Quick,
    () => {
      let code =
        AtOnce.zipper("fun x -> fun y -> x") |> Zipper.unselect_and_zip;
      let syntax = Segment.parenthesize(~sort=Exp, code);
      let folded = piece => {
        let p = ProjectorCore.mk(~id=Piece.id(piece), Fold, syntax, "");
        Zipper.unzip([Piece.Projector(p)]);
      };
      switch (List.filter(code, ~f=p => !Piece.is_secondary(p))) {
      | [outer, inner, body] =>
        check_ids(~result=true, folded(outer));
        List.iter([inner, body], ~f=p =>
          switch (check_ids(~result=true, folded(p))) {
          | exception (Mismatch("ids", _, _)) => ()
          | () =>
            Alcotest.fail("fold took the id of " ++ Printer.of_segment([p]))
          }
        );
      | _ => Alcotest.fail("expected the two functions and their body")
      };
    },
  );

/* The distinct shards of a partly assembled let share one tile id. */
let shared_shards = () => {
  switch (Haz3lcore.Parser.to_segment(~root=Exp, "let x = 1 in 0")) {
  | Some([Tile(t), ..._]) =>
    let seen = check_segment_ids(Tile.disassemble(t));
    Alcotest.(check(int))(
      "three shards",
      3,
      List.length(Hashtbl.find_multi(seen, t.id)),
    );
  | _ => Alcotest.fail("expected a let tile")
  };
};

let probe_history = (name, probe, edit, has_probe: Refractors.t => bool) =>
  Alcotest.test_case(name, `Quick, () =>
    run(
      ~attempt=_ => (),
      ~observe=
        (_, key, _, m) => {
          let present = has_probe(zipper(m).refractors);
          switch (key) {
          | Edit(Select(All))
          | Undo => Alcotest.(check(bool))("probe present", true, present)
          | Redo => Alcotest.(check(bool))("probe gone", false, present)
          | Edit(a) when Poly.equal(a, edit) =>
            Alcotest.(check(bool))("probe gone", false, present)
          | Edit(Paste(_) | Move(_) | Probe(_)) => ()
          | Tab
          | PasteClipboard
          | Edit(_) =>
            /* delete_probe only emits the setup, edit, undo and redo steps above. */
            Alcotest.fail("unexpected step in probe_history")
          };
        },
      delete_probe(probe, edit),
    )
  );

let tests = (
  "Edit Sequence",
  [
    Alcotest.test_case("a let split into shards", `Quick, shared_shards),
    probe_history("type over a manual probe", ToggleManual, Insert("3"), r =>
      !List.is_empty(r.manuals)
    ),
    probe_history("cut an automatic probe", ToggleAuto, Cut, r =>
      !Util.Id.Map.is_empty(r.multis.ids)
    ),
    no_rules,
    across_forms,
    multiline,
    unsafe_wrap,
    split_comment,
    recut_ids,
    wrap_again,
    put_down_over_partial_string,
    select_across_pastes,
    evaluates,
    timeout_agreement,
    different_observations,
    different_source_info,
    wide_line_end,
    point_before_function,
    shown_twice,
    recut_caret,
    livelit_comment,
    promoted_slider,
    shows_ended_constructors,
    slider_beside_float,
    unfinished_result,
    two_livelits,
    inspect_unfinished_binding,
    ...law(
         /* Every key evaluates and renders a whole page. Keep the quick
            history short, and exercise full slides in the 500 long runs. */
         ~quick=1,
         ~parts=20,
         ~cases=
           histories_of(
             ~min_blocks=2,
             ~max_blocks=4,
             ~slide=slide_slice(~max_lines=4),
             (),
           ),
         ~slow_cases=histories_of(~slide=slide_source, ()),
         ~max_shrinks=60,
         ~evaluate=evaluate_scratch,
         ~start=((), _, _, _, after) => view_page(after),
         "No sequence of edits raises",
       ),
  ]
  @ law(
      ~quick=0,
      ~count=75,
      ~parts=5,
      ~max_shrinks=20,
      ~kinds=["fresh"],
      ~evaluate=evaluate_scratch,
      ~start=((), _, _, _, after) => agrees_after_key(after),
      "every key agrees with a fresh check and evaluation",
    )
  @ [fold_identity, holes_twice],
);
