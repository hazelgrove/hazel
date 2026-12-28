open Haz3lcore;
open IncrementalCheck;
module Fuzz = Test_RoundtripFuzz;

/* Local indentation must see exactly the unfinished tiles in a whole walk. */
let reformat_source = (z, syntax, segment) => {
  let incomplete =
    Segment.incomplete_tiles_deep(segment)
    |> List.map(~f=(t: Tile.t) => t.id)
    |> Id.Set.of_list;
  let snapshot = LocalReformat.snapshot(~enabled=true, ~syntax, z);
  require(
    "unfinished tiles before local indentation",
    Option.exists(snapshot, ~f=ids =>
      Id.Set.equal(incomplete, Id.Set.of_list(Id.Map.keys(ids)))
    ),
  );
};

/* Without statics, the ghost finishes the delimiter that whole completion
   anchors at the left token. A selection suppresses the ghost. */
let delimiter_offer = (~root, z: Zipper.t, source, insertions) => {
  let expected =
    switch (z.caret, List.last(fst(z.relatives.siblings)), z.selection.mode) {
    | (_, _, Normal) when !Selection.is_empty(z.selection) => None
    | (Outer, Some(Tile(t)), _) =>
      List.find_map(insertions, ~f=(i: CanonicalCompletion.insertion) =>
        switch (i.side, i.delimiters, Tile.single_token(t)) {
        | (Right, [{ typed_len: Some(_), text, _ }, ..._], Some(prefix))
            when Id.equal(t.id, i.adjacent_id) =>
          String.chop_prefix(text, ~prefix)
        | _ => None
        }
      )
    | _ => None
    };
  let offered =
    TyDi.set_buffer(~root, ~seg=source, ~ci=None, z)
    |> Option.bind(~f=TyDi.get_unparsed_buffer);
  Alcotest.(
    check(
      option(string),
      "delimiter offered from the whole read",
      expected,
      offered,
    )
  );
};

/* From a warm editor, compare every read used in a patch to a whole
   read on the pieces the zipper now contains. In particular, none of
   the IDs (including those in nested term maps) are normalized away. */
let check_and_draw =
    (~root, ~settings=?, ~info_map=?, z: Zipper.t, syntax: CachedSyntax.t) => {
  Option.iter(Test_SelectionEdits.caret_fault(z), ~f=why =>
    Alcotest.fail(why)
  );
  let segment = Zipper.unselect_and_zip(z);
  require("syntax root", Sort.equal(root, syntax.root));
  require(
    "selection ids",
    same(Selection.selection_ids(z.selection), syntax.selection_ids),
  );
  require("segment", same(segment, syntax.segment));
  require(
    "missing shards",
    same(Segment.global_missing_shards(segment), syntax.missing_shards),
  );
  reformat_source(z, syntax, segment);
  let expected = whole(~root, segment);
  let parsed = MakeTerm.program(~root, segment);
  records_agree("program", expected, parsed);
  records_agree(
    "syntax",
    expected,
    {
      term: parsed.term,
      terms: syntax.terms,
      term_data: syntax.term_data,
      projectors: syntax.projectors,
      projector_list: syntax.projector_list,
    },
  );
  /* Compare the preview to a whole completion before using its exact
     hole IDs in the independent parse of the semantic input. */
  let source = MakeTerm.semantic_source(z);
  /* Only the matching zipper may use the fast path. An unparsed hint
     belongs to display alone. In all cases check completion below. */
  let (relatives, selection, _) = syntax.zipped;
  let current =
    phys_equal(relatives, z.relatives) && phys_equal(selection, z.selection);
  switch (CachedSyntax.semantic_source(z, syntax), z.selection.mode) {
  | (Some(_), Buffer(Unparsed)) =>
    Alcotest.fail("semantic source includes an unparsed hint")
  | (Some(s), _) => require("cached source", same(source, s))
  | (None, Buffer(Unparsed)) => ()
  | (None, _) => require("cache missed its own zipper", !current)
  };
  {
    let (semantic, snapshot) =
      MakeTerm.from_zip_for_sem_with_completion(z, ~root);
    require("semantic source", same(source, snapshot.source));
    require(
      "semantic root",
      Sort.equal(snapshot.root, Segment.root_sort(root)),
    );
    let preview = CanonicalCompletion.for_editor(~root, source);
    require("preview", same(snapshot.completed, preview.completed_seg));
    let differences =
      Test_CompletionLaw.agrees_with_whole(~root, source, preview);
    if (!List.is_empty(differences)) {
      Alcotest.fail(String.concat(~sep="\n", differences));
    };
    delimiter_offer(~root, z, source, preview.insertions);
    let masks = CanonicalCompletion.masks_of_records(preview.shard_records);
    records_agree(
      "completed",
      whole(~root, ~masks, snapshot.completed),
      semantic,
    );
  };

  let buffer_ids =
    Selection.is_buffer(z.selection) ? syntax.selection_ids : [];
  check_drawn(
    ~settings?,
    ~info_map?,
    ~shapes=syntax.shape_map,
    ~rows=syntax.refractor_rows,
    ~term_data=syntax.term_data,
    ~buffer_ids,
    "editor",
    segment,
    syntax.measured,
  );
};

let check = (~root, ~settings=?, ~info_map=?, z, syntax) =>
  ignore(check_and_draw(~root, ~settings?, ~info_map?, z, syntax));

let load = Fuzz.load;

/* An unavailable command is a legitimate draw in a random history.
   A scripted edit must actually reach the requested state. */
let required_action = (~root, z, a) =>
  switch (Test_Editing.perform_one(~root, ~settings=Fuzz.settings, a, z)) {
  | Ok(next) => next
  | Error(err) =>
    Alcotest.failf(
      "%s failed: %s",
      Action.show(a),
      Action.Failure.show(err),
    )
  };

/* Compare local remolding and regrouting to the old entire pass on
   the same state, including the caret and all old IDs. During this
   second read regrout can allocate new grouts and give back the spaces
   a grout owed, each with its own fresh ID. Compare their positions
   and shapes, and require a distinct id for every new piece. This is
   unnecessary in the editor comparison above, which uses one edit. */
let check_normalization = (~root, direction, z: Zipper.t) => {
  let z =
    Selection.is_empty(z.selection)
      ? z : Zipper.normalize_and_destroy_selection(z, ~root);
  let original =
    List.fold(
      Segment.ids(Zipper.zip(z)),
      ~init=Id.Set.empty,
      ~f=Id.Set.add,
    );
  let marker = Id.mk();
  let without_fresh_ids = z => {
    let used = ref(Id.Set.empty);
    let rename = id => {
      require(
        "distinct fresh grout and space ids",
        !Id.equal(id, Id.invalid) && !Id.Set.mem(used^, id),
      );
      used := Id.Set.add(used^, id);
      marker;
    };
    Zipper.MapPiece.go(
      fun
      | Grout(g) when !Id.Set.mem(original, g.id) => [
          Grout({
            ...g,
            id: rename(g.id),
          }),
        ]
      | Secondary(w)
          when Secondary.is_space(w) && !Id.Set.mem(original, w.id) => [
          Secondary({
            ...w,
            id: rename(w.id),
          }),
        ]
      | p => [p],
      z,
    );
  };
  let local = Zipper.remold_regrout(direction, z, ~root);

  let global = Zipper.remold(z, ~root) |> Zipper.regrout(direction);

  require(
    "normalization",
    same(without_fresh_ids(local), without_fresh_ids(global)),
  );
};

let recalculate = (~root, z, old: CachedSyntax.t) =>
  CachedSyntax.calculate(
    ~root,
    ~show_implicit_quantifiers=old.shape_show_implicit_quantifiers,
    z,
    PageStatics.empty,
    Id.Map.empty,
    CachedSyntax.mark_old(old),
  );

/* Keep every observation, even an unavailable command or just a move.
   In an otherwise idle history, require a real edit too. Replacing a
   selected 7 with 7 can leave the text identical, so type an 8 then. */
let exercise_edits = (~root, ~observe, ~edit, extra, programs, case) => {
  let initial = ref(None);
  let changed = ref(false);
  let inspect = (action, z) => {
    observe(action, z);
    if (! changed^) {
      let text =
        Test_SelectionEdits.source_text(MakeTerm.semantic_source(z));
      switch (initial^) {
      | None => initial := Some(text)
      | Some(before) => changed := !String.equal(text, before)
      };
    };
  };
  let (_, z) =
    Fuzz.edited(~root, ~load, ~observe=inspect, programs, ~edit, case);
  if (! changed^) {
    QuickAndSlow.reach(extra);
    let type_digit = (z, key) => {
      let next = required_action(~root, z, key);
      inspect(Some(key), next);
      next;
    };
    let next = type_digit(z, Insert("7"));
    if (! changed^) {
      ignore(type_digit(next, Insert("8")));
    };
    require("an edit changed the source", changed^);
  };
};

let after_edits = (~root) => {
  let programs = Fuzz.item_programs(~root);
  let extra = QuickAndSlow.aim("histories needed an extra digit");
  QuickAndSlow.law(
    ~aims=[extra],
    /* A drawn edit can expand to an entire word. Bound only quick histories. */
    ~quick=2,
    ~count=250,
    ~slow_cases=Fuzz.edits_of(programs),
    "after each edit, syntax, positions and drawn lines agree with a whole read at "
    ++ Sort.show(root),
    Fuzz.edits_of(~steps=2, programs),
    ((start, left, _) as case) => {
      /* A layout can be read for the first time after later edits have
         reused its chunks. Keep the first snapshot unobserved until then. */
      let cache = M.Incr.mk_cache();
      let first = ref(None);
      let previous: ref(option(CachedSyntax.t)) = ref(None);
      let path = ref([]);
      let observe = (action, z) => {
        Option.iter(action, ~f=a => path := [a, ...path^]);
        try({
          let syntax =
            switch (previous^) {
            | None => CachedSyntax.init(~root, z)
            | Some(old) => recalculate(~root, z, old)
            };
          let measured =
            M.Incr.of_segment(
              ~root,
              ~cache,
              syntax.segment,
              Id.Map.empty,
              Id.Map.empty,
            );
          if (Option.is_none(first^)) {
            first := Some((syntax.segment, measured));
          } else {
            layout_agrees(
              "without drawers",
              M.of_segment(syntax.segment, Id.Map.empty, Id.Map.empty),
              measured,
            );
          };
          check(~root, z, syntax);
          check_normalization(
            ~root,
            Int.equal((left + List.length(path^)) mod 2, 0) ? Left : Right,
            z,
          );
          previous := Some(syntax);
        }) {
        | exn =>
          QCheck.Test.fail_reportf(
            "%s\n%d tokens left, then %s\n%s\n%s",
            programs[start],
            left,
            String.concat(
              ~sep=", ",
              List.map(List.rev(path^), ~f=Action.show),
            ),
            EditingPrelude.print_seg(Zipper.zip(z)),
            Exn.to_string(exn),
          )
        };
      };
      exercise_edits(
        ~root,
        ~observe,
        ~edit=n => [Fuzz.wide_action_of(n)],
        extra,
        programs,
        case,
      );
      let (seg, measured) =
        Option.value_exn(first^, ~message="no initial layout");
      layout_agrees(
        "earlier snapshot",
        M.of_segment(seg, Id.Map.empty, Id.Map.empty),
        measured,
      );
      true;
    },
  );
};
/* The whole mold and hole passes change nothing in code that an edit has
   settled. [check_normalization] cannot see a place that the edit left
   stale: both of its sides start from the code after the edit, and settle
   that place themselves. */
let require_settled = (~root, z: Zipper.t) => {
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  /* Typing order checks the same fixed point on text entered one
     key at a time. Here we start from a loaded program and a warm cache. */
  switch (Test_TypingOrder.unsettled(~root, seg)) {
  | None => ()
  | Some(Stale_molds) => Alcotest.fail("molds")
  | Some(_) => Alcotest.fail("holes")
  };
};

/* Beside the usual edits, the text on which the mold of something further
   off depends: an `=`, a `;`, an opener without its closer, a comment, and a
   keyword or its prefix at the start of a line. */
let settling_edit = {
  let texts = [|
    "= ",
    "; ",
    "(",
    ")",
    "{",
    "}",
    ": ",
    ",",
    "| ",
    "=>",
    "-> ",
    "#c#",
    "\n",
    "\n  ",
    "\nth",
    "th",
    "te",
    "el",
    "then ",
    "else ",
    "in ",
    "end",
    "let ",
    "type ",
    "module ",
    "fun ",
    "if ",
    "case ",
  |];
  n =>
    n mod 2 == 0
      ? Fuzz.wide_edit(n / 2)
      : texts[n / 2 mod Array.length(texts)]
        |> String.to_list
        |> List.map(~f=c => Action.Insert(String.of_char(c)));
};

let settled = (~root) => {
  let programs = Array.append(Fuzz.forms, Fuzz.item_programs(~root));
  let extra = QuickAndSlow.aim("histories needed an extra digit");
  QuickAndSlow.law(
    ~aims=[extra],
    /* A drawn edit can expand to an entire word. Bound only quick histories. */
    ~quick=2,
    ~count=600,
    ~slow_cases=Fuzz.edits_of(programs),
    "after each edit, whole mold and hole passes change nothing at "
    ++ Sort.show(root),
    Fuzz.edits_of(~steps=2, programs),
    ((start, left, _) as case) => {
      let observe = (action, z) =>
        try(require_settled(~root, z)) {
        | exn =>
          QCheck.Test.fail_reportf(
            "%s\n%d tokens left, after %s\n%s\n%s",
            programs[start],
            left,
            Option.value_map(action, ~default="loading", ~f=Action.show),
            EditingPrelude.print_seg(Zipper.zip(z)),
            Exn.to_string(exn),
          )
        };
      exercise_edits(
        ~root,
        ~observe,
        ~edit=settling_edit,
        extra,
        programs,
        case,
      );
      true;
    },
  );
};

/* A gap before a projector goes when the unfinished form above it gets its
   separator, as before any operand. When it stayed, every read of the program
   raised Nonconvex_segment. */
let projector_after_open_form = () =>
  List.iter(
    ["if a\n", "case x\n| 1 => 2\n", "(1\n"],
    ~f=source => {
      let root = Sort.Mod;
      let z =
        List.fold(
          List.map(String.to_list(source), ~f=c =>
            Action.Insert(String.of_char(c))
          )
          @ [Paste("^^slider(42)")],
          ~init=Zipper.init(),
          ~f=required_action(~root),
        );
      let syntax = CachedSyntax.init(~root, z);
      require(
        "a projector was pasted",
        !List.is_empty(syntax.projector_list),
      );
      check(~root, z, syntax);
    },
  );

/* Edits that change the mold of something else than what they touch. Each
   has the code, where the caret goes, the edit, and then the completed code. */
let settled_cases = {
  let typed = text =>
    List.map(String.to_list(text), ~f=c =>
      Action.Insert(String.of_char(c))
    );
  let case = (name, root, source, (row, col), edit, completed) =>
    Alcotest.test_case(
      name,
      `Quick,
      () => {
        let step = (z, a) => {
          let z = Test_Editing.syntax_edit(~root, z, a);
          require_settled(~root, z);
          z;
        };
        let z = List.fold(typed(source), ~init=Zipper.init(), ~f=step);
        let caret = Action.Move(Point(Util.Point.mk(~row, ~col), None));
        let z = List.fold([caret, ...edit], ~init=z, ~f=step);
        let (seg, _) =
          MakeTerm.semantic_segment(~root, MakeTerm.semantic_source(z));
        Alcotest.(check(string))(
          "completed",
          completed,
          EditingPrelude.print_seg(seg),
        );
      },
    );
  let delete = Action.Destruct(Local(Right, ByChar));
  [
    /* A label is one by its `=`, on whichever line that is. */
    case(
      "an = typed on the line after a label",
      Exp,
      "(a\n1)",
      (1, 0),
      typed("="),
      "(a\n=  1)",
    ),
    case(
      "the = deleted from the line after a label",
      Exp,
      "(a\n= 1)",
      (1, 2),
      [delete],
      "(a \n   1)",
    ),
    /* A mid-form keyword's prefix is a name only where it starts its line. */
    case(
      "a comment typed before th at the start of a line",
      Exp,
      "x\nth 2",
      (1, 0),
      typed("#c#"),
      "x\n#c#th 2",
    ),
    /* The first `;` ends a member's unfinished name, and what follows it is
       the next member, unless it is between the members of a signature. */
    case(
      "the name of a module with an open signature",
      Mod,
      "module M : { let x : Int; let y : Int",
      (0, 8),
      typed("N"),
      "module MN : { let x : Int; let y : Int}=?",
    ),
    case(
      "a member after one with an open parenthesis in its name",
      Mod,
      "let f(x; let y = 2",
      (0, 18),
      typed("3"),
      "let f(x)=?; let y = 23",
    ),
    case(
      "an = cut from behind it, after a ; in the name",
      Mod,
      "let b; = 1",
      (0, 9),
      [Select(Resize(Local(Left, ByToken))), Cut],
      "let b=?;  1",
    ),
    /* A `let` that has lost its `in` is a member, also where the selection
       that took the `in` ends inside a later form. */
    case(
      "an in deleted with part of the call after it",
      Mod,
      "let f = 1 in f(2)",
      (0, 10),
      [
        Select(Resize(Line(Right))),
        Select(Resize(Local(Left, ByChar))),
        delete,
      ],
      "let f = (1 )",
    ),
    /* A signature's `let` is no name, also when the letters before it were one.
       Only its mold is at issue, and not where completion puts the `=`. */
    case(
      "a let typed where a signature has a type",
      Exp,
      "module M : { module N : { type T; let x : T le } }",
      (0, 47),
      typed("t"),
      "module M : { module N : { type T=?; let x : T  let? } }=?in?",
    ),
    case(
      "a semicolon ends a member name but leaves its if open",
      Mod,
      "let if;1\n",
      (1, 0),
      typed("t"),
      "let?= if?;1 \ntthen?else?",
    ),
  ];
};

/* A delimiter can change the highlighting of an earlier member.
   Only nodes whose visible output changes need to be replaced. */
let only_changed_lines = (source, nodes, next) => {
  require("at least one line", !List.is_empty(nodes));
  List.iter2_exn(nodes, next, ~f=(old, now) =>
    if (!phys_equal(old, now)) {
      let before = Nodes.unsafe_convert_exn(old);
      if (same(before, Nodes.unsafe_convert_exn(now))) {
        QCheck.Test.fail_reportf(
          "%s\nunchanged line drawn again: %s",
          source,
          Nodes.to_string_html(before),
        );
      };
    }
  );
};

/* A stray closer takes the preceding members into its operand. Neither
   this edit nor the next digit needs to read those members again. */
let stray_closer = (~root) => {
  let expected = Sort.equal(root, Mod) ? 1 : 2;
  let exercise = (case, closer) => {
    let (source, move, keys) = Fuzz.stray_closer(~root, ~closer, case);
    let z = required_action(~root, load(~root, source), move);
    let step = ((z, old: CachedSyntax.t, nodes), a) => {
      let fallback = MakeTerm.Incr.fell_back^;
      let z = required_action(~root, z, a);
      require(
        "the edit took effect",
        !same(old.segment, Zipper.unselect_and_zip(z)),
      );
      let count = MakeTerm.Incr.full_analyzed^;
      let built = M.Incr.built^;
      let syntax = recalculate(~root, z, old);
      let analyzed = MakeTerm.Incr.full_analyzed^ - count;
      let measured = M.Incr.built^ - built;
      let next = check_and_draw(~root, z, syntax);
      only_changed_lines(source, nodes, next);
      require("only one chunk measured", measured == 1);
      let extra = MakeTerm.Incr.fell_back^ - fallback;
      if (extra > 0 || !Int.equal(analyzed, expected)) {
        QCheck.Test.fail_reportf(
          "%s\n%s: %d fallback(s), %d items read",
          EditingPrelude.print_seg(syntax.segment),
          Action.show(a),
          extra,
          analyzed,
        );
      };
      (z, syntax, next);
    };
    let first = CachedSyntax.init(~root, z);
    switch (move) {
    | Move(Point(target, _)) =>
      require(
        "at the chosen member",
        same(target, Zipper.Caret.point(first.measured, z)),
      )
    | _ => Alcotest.fail("expected a move to the member")
    };
    let nodes = check_and_draw(~root, z, first);
    ignore(List.fold(keys, ~init=(z, first, nodes), ~f=step));
  };
  let closers = [")", "]", "}"];
  /* One short edit sequence in quick runs. Try all three delimiters
     in each full case, including edits before and between members. */
  let quick =
    QCheck.Gen.(
      map(
        n => ((0, 0, n, false), [List.nth_exn(closers, n mod 3)]),
        int_bound(8),
      )
    );
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    ~slow_cases=
      QCheck.(
        pair(
          quad(int_bound(3), int_bound(3), int_bound(8), bool),
          always(closers),
        )
      ),
    "a stray closer rereads just the member and its enclosing level at "
    ++ Sort.show(root),
    QCheck.make(quick),
    ((case, delimiters)) => {
      List.iter(delimiters, ~f=exercise(case));
      true;
    },
  );
};

/* One edit can keep the identity of a piece while changing the way
   adjacent operators group. Include a shift from a secondary, too. */
let operators =
  QuickAndSlow.law(
    ~quick=6,
    ~count=90,
    "changed operators and shifted whitespace keep the whole grouping",
    QCheck.(triple(bool, int_bound(5), int_bound(9))),
    ((module_root, index, n)) => {
      let root = module_root ? Sort.Mod : Exp;
      let ops = [|"+", "*", "-", "==", "++", "<"|];
      /* Keeping + must still shift the following tokens. */
      let spaces = index == 0 ? 1 + n mod 2 : n mod 3;
      let start = CorpusUtil.seg_of(~root, "1 + 2 * 3");
      let replacement =
        EditingPrelude.find_tiles(
          t => Tile.has_label(t, [ops[index]]),
          CorpusUtil.seg_of(~root, "1 " ++ ops[index] ++ " 2"),
        )
        |> List.hd_exn;
      let previous = (start, Id.Map.empty, Id.Map.empty);
      ignore(check_program(~root, "operators before", start));
      let next =
        Zipper.MapPiece.of_segment(
          fun
          | Tile(t) when Tile.has_label(t, ["+"]) =>
            List.init(spaces, ~f=_ =>
              Piece.Secondary(Secondary.mk_space(Id.mk()))
            )
            @ [
              Tile({
                ...replacement,
                id: t.id,
              }),
            ]
          | p => [p],
          start,
        );
      require("changed operator or spacing", !same(start, next));
      ignore(check_program(~root, ~previous, "operators after", next));
      true;
    },
  );

/* Projector shapes, drawer heights and suggestion ranges change even
   when the underlying segment stays physically the same. Vary them
   separately, including on the closing shard of a split module. */
let presentation =
  QuickAndSlow.law(
    ~quick=3,
    ~count=80,
    "resizing displays and moving suggestions preserves the whole text and every position",
    QCheck.(triple(bool, int_bound(5), int_bound(300))),
    ((module_root, cols, n)) => {
      let root = module_root ? Sort.Mod : Exp;
      let source =
        "module M = {\n  let x = ^^slider(42);\n  #漢#\n\n  let y = ^^fold(1)\n}"
        ++ (module_root ? ";\nM.y" : " in\nM.y");
      let seg = CorpusUtil.seg_of(~root, source);
      let parsed = whole(~root, seg);
      let projector =
        List.find_exn(parsed.projector_list, ~f=id =>
          Poly.equal(Id.Map.find_exn(parsed.projectors, id).kind, Slider)
        );
      let outer = Piece.id(List.hd_exn(seg));
      let others = List.tl_exn(Segment.ids(seg));
      let member = List.nth_exn(others, n mod List.length(others));
      let heights = 1 + n mod 3;
      let z = Zipper.unzip(seg);
      let original = CachedSyntax.init(~root, z);
      /* Discard the previous frame's statics. Its display sizes can
         change even though we keep the same program. */
      let refresh = (shape_map, refractor_rows) => {
        let measured = M.program(~root, seg, shape_map, refractor_rows);
        let sources = {
          ...original.sources,
          statics:
            PageStatics.local(
              Id.Map.singleton(projector, Test_ProbeDrawer.statics),
            ),
        };
        let syntax =
          recalculate(
            ~root,
            z,
            {
              ...original,
              sources,
              shape_map,
              refractor_rows,
              measured,
            },
          );
        layout_agrees("refreshed sizes", original.measured, syntax.measured);
      };
      let cache = M.Incr.mk_cache();
      let draw =
          (
            ~buffer_ids=[],
            ~rows=Id.Map.empty,
            ~shapes=Id.Map.empty,
            ~settings=settings,
            ~font_metrics=font_metrics,
            (),
          ) => {
        let m = M.Incr.of_segment(~root, ~cache, seg, shapes, rows);
        ignore(
          check_drawn(
            ~shapes,
            ~rows,
            ~buffer_ids,
            ~term_data=parsed.term_data,
            ~settings,
            ~font_metrics,
            "presentation",
            seg,
            m,
          ),
        );
      };
      let shape = (vertical): ProjectorCore.Shape.t => {
        horizontal: cols + 1,
        vertical,
      };
      let tab = Id.Map.singleton(projector, shape(Tab(heights)));
      let block = Id.Map.singleton(projector, shape(Block(heights)));
      let rows = Id.Map.of_list([(outer, heights), (member, heights + 1)]);
      refresh(block, original.refractor_rows);
      refresh(original.shape_map, rows);
      draw();
      draw(~shapes=tab, ());
      draw(~shapes=block, ());
      draw(~shapes=block, ~rows, ());
      let wide =
        Web.FontMetrics.{
          ...font_metrics,
          col_width: font_metrics.col_width +. 2.0,
        };
      draw(~shapes=block, ~rows, ~font_metrics=wide, ());
      draw(~shapes=block, ~rows, ~buffer_ids=Segment.ids(seg), ());
      draw(~shapes=block, ~rows, ~buffer_ids=[outer], ());
      draw(~shapes=block, ~rows, ());
      draw(
        ~shapes=block,
        ~rows,
        ~settings={
          ...settings,
          secondary_icons: !settings.secondary_icons,
        },
        (),
      );
      draw();
      true;
    },
  );

let splices =
  QuickAndSlow.law(
    ~quick=3,
    ~count=25,
    "normalization after a splice in a child or ancestor",
    QCheck.(pair(int_bound(4), bool)),
    ((n, left)) => {
      let dir = left ? Util.Direction.Left : Right;
      List.iter(
        Fuzz.splices(n, dir),
        ~f=check_normalization(~root=Exp, dir),
      );
      true;
    },
  );

/* Reusing a syntax with the very same pieces must still respect
   the root under which those pieces are now read. */
let change_root = () => {
  let seg = CorpusUtil.seg_of("1; 2");
  let z = Zipper.unzip(seg);
  let first = CachedSyntax.init(~root=Exp, z);
  let second = recalculate(~root=Mod, z, first);
  check(~root=Mod, z, second);
  check(~root=Exp, z, recalculate(~root=Exp, z, second));
  /* A single item retains the same anchor when its root changes. */
  let seg = CorpusUtil.seg_of("x");
  let (_, cache) = MakeTerm.Incr.go_incr(~root=Mod, seg);
  let (parsed, _) =
    MakeTerm.Incr.go_incr(~root=Exp, ~previous=Option.value_exn(cache), seg);
  records_agree("expression root", whole(~root=Exp, seg), parsed);
  require(
    "remold as a pattern",
    same(
      Segment.remold(~owed=[], seg, Pat),
      Siblings.zip(Siblings.remold(~owed=[], (seg, []), Pat)),
    ),
  );
};

/* Drive the same history and statics debounce as the page. Restore
   the snapshot both before and after the delayed result arrives.
   Every draw competes for the same chunk cache, as it does in one
   editor when undo takes it back to an earlier program. */
let history = {
  module H = Test_Undo;
  module D = Web.CodeWithStatics.StaticsDebounce;
  let calculate = (~refresh, ~is_edited, m) => {
    D.force_on_next := refresh;
    let m =
      Web.History.Update.calculate(
        ~schedule_action=_ => (),
        ~dynamics=false,
        ~is_edited,
        m,
      );
    let { editor, statics, dynamics, _ }: Web.CodeWithStatics.Model.t =
      Web.Page.Update.get_editor(m.current);
    let z = editor.state.zipper;
    let info_map = statics.info_map;
    let settings = m.current.globals.settings;
    let root = editor.root;
    let fresh =
      CachedSyntax.mk(
        ~root,
        ~show_implicit_quantifiers=settings.core.show_implicit_quantifiers,
        ~info_map=PageStatics.of_cache(statics),
        ~dyn_map=dynamics,
        z,
      );
    require(
      "projector shapes",
      Id.Map.equal(same, fresh.shape_map, editor.syntax.shape_map),
    );
    require(
      "display rows",
      Id.Map.equal(
        Int.equal,
        fresh.refractor_rows,
        editor.syntax.refractor_rows,
      ),
    );
    check(~root, ~settings, ~info_map, z, editor.syntax);
    m;
  };
  /* History restores every source id. A provisional TyDi suffix belongs
     to the check and can disappear while the restored text is pending.
     [check] above still compares every displayed piece, suffix included. */
  let segment = (m: Web.History.Model.t) =>
    MakeTerm.semantic_source(
      Web.Page.Update.get_editor(m.current).editor.state.zipper,
    );
  let step = (~refresh=false, m, action) => {
    let updated = H.update(m, action);
    calculate(~refresh, ~is_edited=updated.is_edit, updated.model);
  };
  let edit = (~refresh=false, m, action: Action.t) =>
    step(~refresh, m, Globals(ActiveEditor(action)));
  let refresh = calculate(~refresh=true, ~is_edited=false);
  let programs = Fuzz.item_programs(~root=Exp);
  let examples = [|
    "table-api-properties-nrows.hz",
    "table-api-access-subcomponents-getrow.hz",
  |];
  let paste = i =>
    i < Array.length(programs)
      ? programs[i]
      : CorpusUtil.repo_file(
          "hazel-programs/docs/b2t2/" ++ examples[i - Array.length(programs)],
        );
  let roundtrip = (prior, current) => {
    let back = step(current, H.undo);
    require("undo restores ids", same(segment(prior), segment(back)));
    let again = step(back, H.redo);
    require("redo restores ids", same(segment(current), segment(again)));
    again;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=36,
    "paste, undo and redo still agree when statics arrive late",
    QCheck.(
      pair(
        int_bound(Array.length(programs) + Array.length(examples) - 1),
        int_bound(999),
      )
    ),
    ((index, n)) => {
      let saved = D.force_on_next^;
      Exn.protect(
        ~finally=
          () => {
            /* Cancel the outstanding debounce even after a failed comparison. */
            D.force_on_next := true;
            ignore(D.consume(~is_edited=false, ~schedule_refresh=() => ()));
            D.force_on_next := saved;
          },
        ~f=
          () => {
            let head = "let x = " ++ string_of_int(n);
            let source = head ++ " in\n" ++ paste(index);
            let start = edit(~refresh=true, H.mk_model(), Paste("0"));
            let start = edit(start, Select(All));
            let editor = (m: Web.History.Model.t) =>
              Web.Page.Update.get_editor(m.current);
            let before = editor(start).statics;
            let pending = edit(start, Paste(source));
            let pasted = editor(pending);
            let z = pasted.editor.state.zipper;
            /* A new probe changes what the evaluator must capture. That
               paste bypasses debounce, even with the same settings. */
            if (CachedStatics.probes_differ(z, before)) {
              require(
                "checked new probes",
                !CachedStatics.outdated(pasted.statics)
                && !CachedStatics.probes_differ(z, pasted.statics)
                && !phys_equal(before.info_map, pasted.statics.info_map),
              );
            } else {
              require(
                "statics pending",
                phys_equal(before.info_map, pasted.statics.info_map),
              );
            };
            require(
              "paste changed the code",
              !same(segment(start), segment(pending)),
            );
            let ready = roundtrip(start, pending) |> refresh;
            require(
              "late statics arrived",
              !phys_equal(before.info_map, editor(ready).statics.info_map),
            );
            ignore(roundtrip(start, ready));
            /* Edit a definition without changing its anchor. A cache keyed
               by the ID alone would now display the old digit. */
            let at =
              edit(
                ready,
                Move(
                  Point(
                    {
                      row: 0,
                      col: String.length(head),
                    },
                    None,
                  ),
                ),
              );
            let typed = edit(at, Insert("7"));
            require(
              "key changed the pasted program",
              !same(segment(at), segment(typed)),
            );
            ignore(roundtrip(at, typed) |> refresh);
            true;
          },
      );
    },
  );
};

/* Reserving the larger of the minimum and the reported height from
   scratch must give the same layout. A report after close reserves nothing. */
let proof_height = (~root, z, id, old: CachedSyntax.t, (minimum, reported)) => {
  let key = CachedSyntax.Proofs([id]);
  let live = n => minimum == 0 ? [] : [(key, n)];
  let drawers =
    CachedSyntax.live_drawers(live(minimum), old.drawers)
    |> CachedSyntax.resize(key, reported);
  let next =
    CachedSyntax.calculate(
      ~root,
      ~show_implicit_quantifiers=false,
      z,
      PageStatics.empty,
      Id.Map.empty,
      old,
    )
    |> CachedSyntax.with_drawers(z, drawers);
  let cold = CachedSyntax.init(~root, z);
  let rows = live(max(minimum, reported));
  let fresh =
    CachedSyntax.with_drawers(
      z,
      CachedSyntax.live_drawers(rows, cold.drawers),
      cold,
    );
  require(
    "live drawers",
    Id.Map.equal(Int.equal, next.refractor_rows, fresh.refractor_rows),
  );
  layout_agrees("drawer positions", fresh.measured, next.measured);
  check(~root, z, next);
  next;
};

let drawers = {
  let root = Sort.Exp;
  let programs =
    Array.map(Fuzz.item_programs(~root), ~f=s =>
      "theorem two = 2 == 2 in\n" ++ s
    );
  let extra = QuickAndSlow.aim("drawer histories needed an extra digit");
  QuickAndSlow.law(
    ~quick=1,
    ~count=35,
    ~aims=[extra],
    "reported proof heights agree with a fresh layout across edits and close",
    Fuzz.edits_of(programs),
    ((_, left, _) as case) => {
      let prev = ref(None);
      let observe = (_, z: Zipper.t) => {
        let (id, syntax) =
          switch (prev^) {
          | None =>
            let s = CachedSyntax.init(~root, z);
            (Piece.id(List.hd_exn(s.segment)), s);
          | Some((id, old)) => (id, recalculate(~root, z, old))
          };
        if (Option.is_none(prev^)) {
          require(
            "the initial proof has a site",
            Id.Map.mem(syntax.term_data, id),
          );
        };
        let heights =
          Option.is_none(prev^)
            ? [(2, 0), (1, 3 + left mod 4), (0, 7), (2, 1)]
            : [(1 + left mod 3, 0)];
        prev :=
          Some((
            id,
            List.fold(heights, ~init=syntax, ~f=proof_height(~root, z, id)),
          ));
      };
      exercise_edits(
        ~root,
        ~observe,
        ~edit=n => [Fuzz.wide_action_of(n)],
        extra,
        programs,
        case,
      );
      true;
    },
  );
};

/* Read the drawers back from the editor that would be mounted. A sample's
   height is the limit on its scrolling wrapper. A trace has one title and
   as many rows as its visible code, or a height reported after layout. */
module Drawn = {
  module C = Web.CellEditor;
  module H = Virtual_dom_test_helpers.Node_helpers;
  let settings = Web.Settings.Model.init;
  let calc = (~mode=AutoProbe.Off, ~edited=true, ~tail_probe=false, ce) =>
    C.Update.calculate(
      ~settings=Language.CoreSettings.on,
      ~drawers=true,
      ~tail_probe,
      ~autoprobe_mode=mode,
      ~is_edited=edited,
      ~statics_mode=Force,
      ~queue_worker=None,
      ~stitch=Fn.id,
      ce,
    );
  let start = (~mode=?, z) =>
    calc(~mode?, C.Model.mk(Editor.Model.mk(z, ~root=Exp)));
  let update = (a, ce) =>
    C.Update.update(~mode=Editable, ~settings, a, ce).model;
  let act = (~mode=?, a, ce) =>
    calc(
      ~mode?,
      ~edited=Action.is_program_edit(a),
      update(MainEditor(Perform(a)), ce),
    );
  let view = ce =>
    C.View.view(
      ~globals=Web.Globals.Model.init(~settings, ()),
      ~signal=_ => Ui_effect.Ignore,
      ~inject=_ => Ui_effect.Ignore,
      ~selected=Some(MainEditor),
      ~mode=Editable,
      ~lines=true,
      ~cull=false,
      ~result_kind=`StatusLine,
      ce,
    )
    |> H.unsafe_convert_exn;
  let style = node =>
    Test_ProbeDrawer.attribute(node, "style") |> Option.value_exn;
  /* inner_text normalizes whitespace, including the newlines whose
     number matters here. */
  let rec breaks = (node: H.t) =>
    switch (node) {
    | Text(s) => String.count(s, ~f=Char.equal('\n'))
    | Element({ children, _ }) => List.sum((module Int), children, ~f=breaks)
    | Widget => 0
    };
  let projector_row = p => {
    let top =
      Stdlib.Scanf.sscanf(
        style(p), "position: absolute; left: %fpx; top: %fpx;", (_, y) =>
        y
      );
    let height = Web.FontMetrics.init.row_height;
    let row = Float.iround_nearest_exn(top /. height);
    require(
      "projector is on its row",
      Float.(abs(top -. of_int(row) *. height) < 0.001),
    );
    row;
  };

  /* A drawer starts one row below its source line, including any
     intervening space that the preceding drawers already occupy. */
  let mounted = (node, selector) =>
    H.select(node, ~selector=".refractors .projector")
    |> List.concat_map(~f=p =>
         H.select(p, ~selector)
         |> List.map(~f=d => {
              let offset =
                Stdlib.Scanf.sscanf(
                  style(d),
                  "position: absolute; top: %fpx;",
                  Fn.id,
                );
              require(
                "immediately below its owner",
                Float.(
                  abs(offset -. Web.FontMetrics.init.row_height) < 0.001
                ),
              );
              (projector_row(p), d);
            })
       );

  let inspect = (~step=0, ~proof=0, ce: C.Model.t) => {
    let node = view(ce);
    let m = ce.editor.editor.syntax.measured;
    let numbers = Measured.line_numbers(m);
    let expected = Array.create(~len=List.length(numbers), 0);
    mounted(node, ".below-wrapper:not(.program-value)")
    |> List.iter(~f=((r, drawer)) => {
         let titles = H.select(drawer, ~selector=".steps-bar") |> List.length;
         let n =
           if (titles == 0) {
             let (_, suffix) = String.lsplit2_exn(style(drawer), ~on='(');
             Stdlib.Scanf.sscanf(suffix, "%d", Fn.id);
           } else {
             /* Ignore code in hover cards, which has no chunks. */
             let trace =
               List.length(H.select(drawer, ~selector=".step-display"))
               + List.sum(
                   (module Int),
                   H.select(drawer, ~selector=".step-display .code-chunk"),
                   ~f=breaks,
                 );
             let measured =
               Option.is_some(
                 H.select_first(drawer, ~selector=".steps-drawer"),
               )
                 ? step : proof;
             max(measured, titles + trace);
           };
         expected[r] = max(expected[r], n);
       });
    /* Empty rows have no line number. A later line or the end of the
       document closes the gap; no drawable here means a gap of zero. */
    let rec check = (r, lines) =>
      switch (lines) {
      | [] => ()
      | [None, ..._] => Alcotest.fail("drawer above the first line")
      | [Some(_), ...rest] =>
        let (gap, rest) = List.split_while(rest, ~f=Option.is_none);
        let actual = List.length(gap);
        if (actual != expected[r]) {
          Alcotest.failf(
            "row %d: drew %d but reserved %d in %s",
            r,
            expected[r],
            actual,
            C.Model.to_string(ce),
          );
        };
        check(r + actual + 1, rest);
      };
    check(0, numbers);
    let syntax = ce.editor.editor.syntax;
    layout_agrees(
      "whole layout",
      Measured.of_segment(
        syntax.segment,
        syntax.shape_map,
        syntax.refractor_rows,
      ),
      m,
    );
  };
  let samples = (ce: C.Model.t, id) =>
    Id.Map.find(Web.EvalResult.Model.dynamics(ce.result), id)
    |> Option.value(~default=[])
    |> List.map(~f=Language.Sample.ref_of_sample);
  let sample = (ce, id) => List.hd(samples(ce, id));
  let show = (~mode=?, span, ce) =>
    act(~mode?, Probe(ShowSteps(span)), ce);
  /* The drawer and editable syntax space braces differently. The lexer
     keeps the spelling and order of every token, including string contents. */
  let tokens = text => {
    let buffer = Lexing.from_string(text);
    MenhirParser.Lexer.reset();
    let rec read = acc =>
      switch (MenhirParser.Lexer.token(buffer)) {
      | MenhirParser.Parser.EOF => List.rev(acc)
      | _ => read([Lexing.lexeme(buffer), ...acc])
      };
    read([]);
  };

  /* The last line has exactly one value, equal to an unprobed evaluation. */
  let displayed_value = src => {
    let z = Test_TailProbe.zipper(src);
    let (expected, _) = Test_TailProbe.evaluate(z);
    let ce =
      C.Model.mk(Editor.Model.mk(z, ~root=Exp)) |> calc(~tail_probe=true);
    let drawn = mounted(view(ce), ".below-wrapper.program-value");
    let numbers = Measured.line_numbers(ce.editor.editor.syntax.measured);
    let values =
      List.concat_map(drawn, ~f=((row, wrapper)) =>
        H.select(wrapper, ~selector=".value")
        |> List.map(~f=v =>
             (List.nth_exn(numbers, row), tokens(H.inner_text(v)))
           )
      );
    let last = 1 + String.count(src, ~f=Char.equal('\n'));
    Alcotest.(
      check(int, "one program drawer", 1, List.length(drawn));
      check(
        list(pair(option(int), list(string))),
        "value and last line",
        [(Some(last), tokens(QCheck_Util.show_core_exp(expected)))],
        values,
      )
    );
    true;
  };

  let repeated_sample = z => {
    let sites = Fuzz.drawer_sites(z);
    let (_, probes) = Test_TailProbe.evaluate(Fuzz.probes(z, sites));
    List.find_map(sites, ~f=id =>
      switch (Id.Map.find(probes, id)) {
      | Some([a, b, ..._]) => Some((id, a, b))
      | _ => None
      }
    )
    |> Option.value_exn(~message="no probe with two calls");
  };

  let height = (ce: C.Model.t, span) => {
    let d = Option.value_exn(ce.editor.editor.syntax.drawers.steps);
    require(
      "steps of the selected call",
      Language.Sample.equal_span_ref(d.content, span),
    );
    d.measured_rows;
  };

  /* A delayed measurement belongs only to the call whose steps were measured. */
  let delayed_resize = src => {
    let z = Test_TailProbe.zipper(src);
    let (id, a, b) = repeated_sample(z);
    let first = Language.Sample.ref_of_sample(a);
    let second = Language.Sample.ref_of_sample(b);
    require(
      "two different calls",
      !Language.Sample.equal_span_ref(first, second),
    );
    let open_ = start(Fuzz.probes(z, [id])) |> show(first);
    let report: C.Update.t = DrawerRows(Steps(first), 17);
    let measured = update(report, open_);
    require(
      "the first call accepts its height",
      height(measured, first) == 17,
    );
    let next = show(second, measured);
    require("a new call starts unmeasured", height(next, second) == 0);
    let current = update(DrawerRows(Steps(second), 8), next);
    require(
      "the current call accepts its height",
      height(current, second) == 8,
    );
    let late = update(report, current);
    require("ignore the previous call", height(late, second) == 8);
    require(
      "the second stepper is drawn",
      List.length(H.select(view(late), ~selector=".steps-drawer")) == 1,
    );
    inspect(~step=8, late);
    true;
  };

  /* Breaking a line of proofs in two also changes the drawer that kept
     the first theorem's id. Its former height belongs to neither half. */
  let split_proofs = () => {
    let first = "theorem a = true in ";
    let ce = start(Test_TailProbe.zipper(first ++ "theorem b = true in\n1"));
    let groups = (ce: C.Model.t) => ce.editor.editor.syntax.drawers.proofs;
    let (id, both) = List.hd_exn(Id.Map.to_alist(groups(ce)));
    require("two proofs in one drawer", List.length(both.content) == 2);
    let report: C.Update.t = DrawerRows(Proofs(both.content), 15);
    let height = ce => Id.Map.find_exn(groups(ce), id).measured_rows;
    let measured = update(report, ce);
    require("both together accept their height", height(measured) == 15);
    let at =
      act(Test_Editing.move_point(~col=String.length(first), ()), measured);
    let split = act(Insert(Token.linebreak), at);
    require("one drawer per line", Id.Map.length(groups(split)) == 2);
    require("a single proof starts unmeasured", height(split) == 0);
    let late = update(report, split);
    require("ignore the old group", height(late) == 0);
    inspect(late);
  };

  let retried =
    QuickAndSlow.aim("subsets with no samples, also tried all sites");

  /* Keep the empty display as a case and also require a call to open.
     Choose among all samples of each site in source order. */
  let call = ((src, mask, k)) => {
    let z = Test_TailProbe.zipper(src);
    let sites = Fuzz.drawer_sites(z);
    let from_sites = ids => {
      let ce = start(Fuzz.probes(z, ids));
      (ce, List.concat_map(ids, ~f=id => samples(ce, id)));
    };
    let chosen =
      List.filteri(sites, ~f=(i, _) => mask land 1 lsl (i mod 30) != 0);
    let (ce, spans) =
      switch (from_sites(chosen)) {
      | (ce, []) =>
        inspect(ce);
        QuickAndSlow.reach(retried);
        from_sites(sites);
      | found => found
      };
    require("a sample to open", !List.is_empty(spans));
    (ce, List.nth_exn(spans, k mod List.length(spans)));
  };

  let measured_steps = (ce, span, step) => {
    let opened = show(span, ce);
    let taller = update(DrawerRows(Steps(span), step), opened);
    require("live step height", height(taller, span) == step);
    require(
      "one visible step drawer",
      List.length(H.select(view(taller), ~selector=".steps-drawer")) == 1,
    );
    (opened, taller);
  };

  /* An open call takes the measured rows. Its report cannot reopen it. */
  let random = ((_, _, k) as case) => {
    let (ce, span) = call(case);
    let step = 5 + k mod 7;
    let (opened, taller) = measured_steps(ce, span, step);
    inspect(~step, taller);
    switch (k mod 3) {
    | 0 => ()
    | 1 => inspect(opened)
    | _ =>
      let closed = act(Probe(HideSteps), taller);
      let late = update(DrawerRows(Steps(span), step), closed);
      require(
        "no steps after close",
        Option.is_none(late.editor.editor.syntax.drawers.steps),
      );
      inspect(late);
    };
    true;
  };
  /* The editor resolves competing manual probes before a pass. Exercise
     the layout and view also on the input to that resolution: several
     probes ending on the very same tile, each with its run's samples. */
  let together = (z, ce: C.Model.t): C.Model.t => {
    let (statics, probes, _) = Test_TailProbe.with_samples(z);
    let info_map = PageStatics.of_cache(statics);
    let ed = ce.editor.editor;
    let syntax =
      CachedSyntax.calculate(
        ~root=Exp,
        ~show_implicit_quantifiers=false,
        z,
        info_map,
        probes,
        ed.syntax,
      );
    let dynamics =
      Util.Calc.get_saved(None, ce.result.dynamics) |> Option.value_exn;
    {
      editor: {
        ...ce.editor,
        statics,
        dynamics: probes,
        editor: {
          ...ed,
          syntax,
          state: {
            ...ed.state,
            zipper: z,
          },
        },
      },
      result: {
        ...ce.result,
        dynamics:
          Calculated(
            Some({
              ...dynamics,
              probe_map: probes,
            }),
          ),
      },
    };
  };
  let shared = ((n, k)) => {
    let src =
      "theorem a = 1 == 1 in\nlet x = " ++ Int.to_string(n) ++ " in\nx + 1";
    let z = Test_TailProbe.zipper(src);
    let s = CachedSyntax.init(~root=Exp, z);
    let a = Piece.id(List.hd_exn(s.segment));
    let plus = Option.value_exn(AutoProbePerform.tail_id(s));
    let last =
      snd(Option.value_exn(TermData.extreme_ids(plus, s.term_data)));
    let all = Fuzz.probes(z, [a, plus, last]);
    List.iter(
      [a, plus, last],
      ~f=id => {
        let ce = start(Fuzz.probes(z, [id]));
        if (Id.equal(id, a)) {
          inspect(ce);
        };
        let span =
          switch (sample(ce, id)) {
          | Some(span) => span
          | None =>
            Alcotest.failf(
              "no sample on %s, %d probes",
              Test_TailProbe.text(s, id),
              List.length(ce.editor.editor.state.zipper.refractors.manuals),
            )
          };
        let step = 6 + k mod 7;
        let both =
          show(span, ce)
          |> update(DrawerRows(Steps(span), step))
          |> update(DrawerRows(Proofs([a]), 4));
        inspect(~step, ~proof=4, together(all, both));
      },
    );
    true;
  };
  /* A source edit ends stepping. An old height arriving afterwards
     must neither mount a drawer nor keep its reservation. */
  let edit_open_call = (span, before, key) => {
    let text = (ce: C.Model.t) =>
      Test_SelectionEdits.source_text(
        MakeTerm.semantic_source(ce.editor.editor.state.zipper),
      );
    let h = height(before, span);
    require("steps were measured when editing", h > 0);
    let edited = act(key, before);
    require(
      "edit changed the source",
      !String.equal(text(edited), text(before)),
    );
    require(
      "steps close on edit",
      Option.is_none(edited.editor.editor.syntax.drawers.steps),
    );
    let late = update(DrawerRows(Steps(span), h + 1), edited);
    require(
      "no late step reservation",
      Option.is_none(late.editor.editor.syntax.drawers.steps),
    );
    require(
      "no drawn steps after editing",
      List.is_empty(H.select(view(late), ~selector=".steps-drawer")),
    );
    late;
  };

  /* Edit an evaluated program with live samples. Compare with a new
     editor opened from the resulting zipper, without any saved drawers. */
  let edit = ((src, mask, k)) => {
    let z = Test_TailProbe.zipper(src);
    let ids =
      Fuzz.drawer_sites(z)
      |> List.filteri(~f=(i, _) => mask land 1 lsl (i mod 30) != 0);
    let ce = start(Fuzz.probes(z, ids));
    let at = act(Move(End), ce);
    let before =
      List.fold(List.init(k mod 5, ~f=Fn.id), ~init=at, ~f=(ce, _) =>
        act(Move(Local(Left, ByToken)), ce)
      );
    let next = act(Insert(k mod 2 == 0 ? " " : "0"), before);
    let fresh = start(next.editor.editor.state.zipper);
    let syntax = next.editor.editor.syntax;
    require(
      "drawers after an edit",
      Id.Map.equal(
        Int.equal,
        syntax.refractor_rows,
        fresh.editor.editor.syntax.refractor_rows,
      ),
    );
    layout_agrees(
      "edited with samples",
      fresh.editor.editor.syntax.measured,
      syntax.measured,
    );
    inspect(next);
    true;
  };
  /* Removing measured steps must leave an unchanged proof at its own height. */
  let keep_proof = () => {
    let z = Test_TailProbe.zipper("theorem a = true in\n1");
    let syntax = CachedSyntax.init(~root=Exp, z);
    let site =
      List.find_exn(Fuzz.drawer_sites(z), ~f=id =>
        String.equal(Test_TailProbe.text(syntax, id), "1")
      );
    let ce = start(Fuzz.probes(z, [site]));
    let span = Option.value_exn(sample(ce, site));
    let proofs = (ce: C.Model.t) => ce.editor.editor.syntax.drawers.proofs;
    let (id, proof) = List.hd_exn(Id.Map.to_alist(proofs(ce)));
    let (_, tall) = measured_steps(ce, span, 11);
    let both = update(DrawerRows(Proofs(proof.content), 8), tall);
    inspect(~step=11, ~proof=8, both);
    let late = edit_open_call(span, act(Move(End), both), Insert("0"));
    require(
      "unchanged proof keeps its height",
      Id.Map.find_exn(proofs(late), id).measured_rows == 8,
    );
    inspect(~proof=8, late);
  };

  let columns = () => {
    let z =
      Test_TailProbe.zipper(
        "let a = 2 + 3 in theorem two = 1 + 1 == 2 in\na",
      );
    let syntax = CachedSyntax.init(~root=Exp, z);
    let id =
      List.find_exn(Fuzz.drawer_sites(z), ~f=id =>
        String.equal(Test_TailProbe.text(syntax, id), "2 + 3")
      );
    let ce = start(Fuzz.probes(z, [id]));
    let span = Option.value_exn(sample(ce, id));
    let open_ = show(span, ce);
    let columns = ce =>
      H.select(view(ce), ~selector=".below-wrapper.shared-line")
      |> List.length;
    Alcotest.(check(int, "steps and proof side by side", 2, columns(open_)));
    inspect(open_);
    let closed = act(Probe(HideSteps), open_);
    inspect(update(DrawerRows(Steps(span), 12), closed));
  };
  let moving = n => {
    let z =
      Test_TailProbe.zipper(
        "let x = " ++ Int.to_string(n) ++ " + 2 in\nlet y = 1 + 2 in\nx + y",
      );
    let at = (col, ce) =>
      act(
        ~mode=Caret,
        Move(
          Point(
            {
              row: 0,
              col,
            },
            None,
          ),
        ),
        ce,
      );
    let ce = start(~mode=Caret, z) |> at(9);
    let auto = (ce: C.Model.t) =>
      ce.editor.editor.state.zipper.refractors.multis.ephemerals |> Id.Map.keys;
    let span = List.find_map(auto(ce), ~f=sample(ce)) |> Option.value_exn;
    let shown = show(~mode=Caret, span, ce);
    require(
      "an auto probe steps",
      Option.is_some(
        H.select_first(view(shown), ~selector=".steps-drawer"),
      ),
    );
    inspect(shown);
    let moved = act(~mode=Caret, Move(End), shown);
    require(
      "probe moved",
      !List.mem(auto(moved), span.probe_id, ~equal=Id.equal),
    );
    require(
      "stepper left with its probe",
      Option.is_none(moved.result.probe_steps),
    );
    inspect(moved);
    true;
  };
};
let drawn =
  QuickAndSlow.law(
    ~quick=1,
    ~count=25,
    ~aims=[Drawn.retried],
    "the tallest visible drawer determines every gap",
    Fuzz.drawer_cases,
    Drawn.random,
  )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=8,
      "steps and proofs sharing a term or end tile",
      QCheck.(pair(int_bound(9), int_bound(99))),
      Drawn.shared,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=6,
      "stepping follows the presence of the auto probe",
      QCheck.int_bound(10),
      Drawn.moving,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "after an edit visible samples and proofs leave the same gaps as a fresh editor",
      Fuzz.drawer_cases,
      Drawn.edit,
    );

/* Removing the equals can leave signature braces in expression position.
   The module items wrapping them must keep their IDs across reads. */
let deleted_equals = () => {
  let root = Sort.Mod;
  let z =
    Test_Editing.caret_at(
      ~root,
      "module M : { let x : Int } ¦= { let x = 1 }; M.x",
    );
  let old = CachedSyntax.init(~root, z);
  let z = required_action(~root, z, Destruct(Local(Right, ByChar)));
  Alcotest.(check(string))(
    "deleted equals",
    "module M : { let x : Int }  { let x = 1 }; M.x",
    Test_SelectionEdits.source_text(MakeTerm.semantic_source(z)),
  );
  let syntax = recalculate(~root, z, old);
  check(~root, z, syntax);
};

/* The general edit generator starts at most 24 tokens from the end.
   Jump directly into the definition, then check every frame, including
   one that needs completion. */
let after_token = (z, needle) => {
  let tile =
    EditingPrelude.find_tiles(
      t => Tile.has_label(t, [needle]),
      Zipper.zip(z),
    )
    |> List.hd_exn;
  Move.jump_to_side_of_id(Right, z, tile.id) |> Option.value_exn;
};

/* Every point selection here copies the exact text to be replaced,
   keeps its endpoints and leaves the source as it was. */
let selected_range =
    (
      expected,
      old: CachedSyntax.t,
      z: Zipper.t,
      syntax: CachedSyntax.t,
      anchor,
      focus,
    ) => {
  let text = Test_SelectionEdits.source_text;
  let copied = Zipper.trim_selected_text(z, text(z.selection.content));
  Alcotest.(check(string))(
    "selected body",
    Option.value_exn(expected),
    copied,
  );
  require(
    "anchor",
    same(Some(anchor), Zipper.selection_anchor_point(syntax.measured, z)),
  );
  require("focus", same(focus, Zipper.Caret.point(syntax.measured, z)));
  require(
    "selection keeps the source",
    String.equal(text(old.segment), text(syntax.segment)),
  );
};

let draw_edits = (~previous=?, ~selected=?, z, actions) => {
  let root = Sort.Exp;
  let before =
    Option.value_or_thunk(previous, ~default=() =>
      CachedSyntax.init(~root, z)
    );
  check(~root, z, before);
  List.fold(
    actions,
    ~init=(z, before),
    ~f=((z, old), action) => {
      let z = EditorWork.perform(z, [action]);
      let syntax = recalculate(~root, z, old);
      switch ((action: Action.t)) {
      | Select(PointToPoint((anchor, focus))) =>
        selected_range(selected, old, z, syntax, anchor, focus)
      /* All other actions drawn here must change the program. */
      | _ =>
        require(
          "edit changed the definition",
          !same(old.segment, syntax.segment),
        )
      };
      check(~root, z, syntax);
      check_normalization(~root, Left, z);
      List.iter(
        Test_CompletionLaw.completion(~root, MakeTerm.semantic_source(z)),
        ~f=why =>
        QCheck.Test.fail_report(why)
      );
      (z, syntax);
    },
  );
};

let inside = (shape, n, slow, (index, digit)) => {
  let root = Sort.Exp;
  let source = EditorWork.definition(shape, n);
  let z = load(~root, source);
  let needle = EditorWork.literal(index);
  let z = after_token(z, needle);
  let more: list(Action.t) =
    /* Pasting against the numeral can join the let to it and leave
       a bare in among the pieces of the case. */
    if (Poly.equal(shape, EditorWork.LocalRules) && !slow) {
      [Paste("let y = 2 in\ny")];
    } else {
      slow ? [Destruct(Local(Left, ByChar)), Insert("(")] : [];
    };
  ignore(draw_edits(z, [Action.Insert(string_of_int(digit)), ...more]));
  true;
};

/* Every long definition gets an edit at each edge and one in its
   interior. Keep the short examples to one random position. */
let at_sites = (~edges, n, holds) => {
  let index = edges ? QCheck.int_range(1, n - 2) : QCheck.int_bound(n - 1);
  let edits = QCheck.pair(index, QCheck.int_bound(9));
  (
    edits,
    ((i, digit)) =>
      List.for_all(edges ? [0, i, n - 1] : [i], ~f=j => holds((j, digit))),
  );
};

let definitions =
  List.concat_map(
    EditorWork.definitions,
    ~f=shape => {
      let law = (speed_level, n, count) => {
        let slow = Poly.equal(speed_level, `Slow);
        let (sites, property) =
          at_sites(~edges=slow, n, inside(shape, n, slow));
        QCheck_alcotest.to_alcotest(
          ~speed_level,
          QCheck.Test.make(
            ~count,
            ~name=
              Printf.sprintf(
                "edit inside one %s of %d lines",
                EditorWork.name(shape),
                n,
              ),
            sites,
            property,
          ),
        );
      };
      [law(`Quick, 3, 1), law(`Slow, 160, 1)];
    },
  );

/* Keep both module anchors and the member head across the edits.
   The general walk from the end rarely reaches a local binding here. */
type local_edit =
  | Head
  | Unfinished
  | Broken
  | ClosingComment
  | Replace;
let local_edits = (edit, n, (index, digit)) => {
  let root = Sort.Exp;
  let member = EditorWork.member_function(n);
  let source =
    "module M = {\nmodule N = {\n" ++ member ++ ";\nlet g = 1\n}\n} in 0";
  let z = load(~root, source);
  let digit = string_of_int(digit);
  let number = EditorWork.literal(index);
  let contains = (z, token) =>
    !
      List.is_empty(
        EditingPrelude.find_tiles(
          t => Tile.has_label(t, [token]),
          Zipper.zip(z),
        ),
      );
  let at = (row, col) =>
    EditorWork.perform(
      z,
      [
        Move(
          Point(
            {
              row,
              col,
            },
            None,
          ),
        ),
      ],
    );
  switch (edit) {
  | ClosingComment =>
    /* The last member's trailing comment can share the brace's line. */
    ignore(draw_edits(at(n + 5, 0), [Insert("#"), Insert(digit)]))
  | Head =>
    let name = "x" ++ string_of_int(index);
    let (z, _) = draw_edits(after_token(z, name), [Insert(digit)]);
    require("edited a local head", contains(z, name ++ digit));
  | Unfinished =>
    let (z, _) =
      draw_edits(
        after_token(z, number),
        [Destruct(Local(Left, ByToken))],
      );
    require("deleted a local value", !contains(z, number));
  | Broken =>
    /* Changing "in" into a name leaves a missing operator in the
       member, where the enclosing module determines its precedence. */
    let row = n + 2;
    let col = String.length(List.nth_exn(String.split_lines(source), row));
    let (z, _) = draw_edits(at(row, col), [Insert(digit)]);
    require("changed the last in", contains(z, "in" ++ digit));
  | Replace =>
    let select = (row, col) =>
      Action.Select(
        PointToPoint((
          {
            row: 3,
            col: 2,
          },
          {
            row,
            col,
          },
        )),
      );
    let body = EditorWork.local_body(n);
    let (single, previous) =
      draw_edits(~selected=body, z, [select(n + 3, 3), Insert(digit)]);
    let assert_source = (name, expected, z) =>
      Alcotest.(check(string))(
        name,
        expected,
        Test_SelectionEdits.source_text(MakeTerm.semantic_source(z)),
      );
    assert_source(
      "removed just the locals",
      String.substr_replace_first(source, ~pattern=body, ~with_=digit),
      single,
    );
    let (again, _) =
      draw_edits(
        ~previous,
        ~selected=digit,
        single,
        [select(3, 3), Paste(body)],
      );
    /* Only new lines are reindented by Paste. Here they are inside
       two modules and a function, for six spaces on each such line. */
    let pasted =
      String.substr_replace_all(body, ~pattern="\n  ", ~with_="\n      ");
    assert_source(
      "restored the entire chain",
      String.substr_replace_first(source, ~pattern=body, ~with_=pasted),
      again,
    );
  };
  true;
};

let nested_edits =
  List.concat_map(
    [
      (Head, "edit a local head"),
      (Unfinished, "leave a local definition unfinished"),
      (Replace, "replace a chain and restore it"),
      (Broken, "turn the last in into a name"),
      (ClosingComment, "comment on the closing line"),
    ],
    ~f=((edit, description)) => {
      let law = (speed_level, n) => {
        let edges =
          Poly.equal(speed_level, `Slow)
          && (
            switch (edit) {
            | Head
            | Unfinished => true
            | Replace
            | Broken
            | ClosingComment => false
            }
          );
        let (sites, property) = at_sites(~edges, n, local_edits(edit, n));
        QCheck_alcotest.to_alcotest(
          ~speed_level,
          QCheck.Test.make(
            ~count=1,
            ~name=
              Printf.sprintf(
                "%s inside two modules (%d locals)",
                description,
                n,
              ),
            sites,
            property,
          ),
        );
      };
      [law(`Quick, 3), law(`Slow, 160)];
    },
  );

/* Wrapping just "let" leaves "=" and "in" as two pieces of one tile,
   on either side of the lines between them. */
let wrap_let = shape => {
  let root = Sort.Exp;
  let z = load(~root, EditorWork.definition(shape, 3));
  let start: Action.t =
    Move(
      Point(
        {
          row: 0,
          col: 0,
        },
        None,
      ),
    );
  let z = EditorWork.perform(z, [start]);
  let edits: list(Action.t) = [
    Select(Resize(Local(Right, ByToken))),
    Insert("("),
  ];
  ignore(
    List.fold(
      edits,
      ~init=(z, CachedSyntax.init(~root, z)),
      ~f=((z, old), action) => {
        let z = EditorWork.perform(z, [action]);
        let syntax = recalculate(~root, z, old);
        check(~root, z, syntax);
        (z, syntax);
      },
    ),
  );
};
let wrapped_lets =
  List.map(EditorWork.definitions, ~f=shape =>
    Alcotest.test_case(
      "wrap the let of one " ++ EditorWork.name(shape), `Quick, () =>
      wrap_let(shape)
    )
  );

/* On joining a member, every adopted id must point into the whole term. */
let inline_collections = () =>
  Array.iter(
    Fuzz.inline_collections,
    ~f=src => {
      let root = Sort.Mod;
      ignore(check_program(~root, src, CorpusUtil.seg_of(~root, src)));
    },
  );

/* Changing the first member of a saved literal preserves the entries
   of the others, even if the editor rebuilt the list of pieces. */
let saved_members = () => {
  let read = ((root, src)) => {
    let z = Test_Editing.caret_at(~root, src);
    let before = MakeTerm.semantic_source(z);
    let z =
      Test_Editing.act_exn(
        ~root,
        ~statics=CachedStatics.empty,
        z,
        Insert("x"),
      );
    let source = MakeTerm.semantic_source(z);
    require(
      "inserted x before 1",
      String.is_substring(CorpusUtil.text_of(source), ~substring="x1;"),
    );
    let (program, masks) = MakeTerm.semantic_segment(~root, source);
    let (initial, cache) = MakeTerm.Incr.go_incr(~root, before);
    records_agree("before " ++ src, whole(~root, before), initial);
    let previous = Option.value_exn(cache);
    let (warm, _) = MakeTerm.Incr.go_incr(~root, ~previous, ~masks, program);
    records_agree("after " ++ src, whole(~root, ~masks, program), warm);
  };
  List.iter(
    [
      (Sort.Mod, "let a={¦1;2}"),
      (Mod, "module A={¦1;2}"),
      (Exp, "let a={¦1;2} in 0"),
      (Exp, "module A={¦1;let y=2} in 0"),
    ],
    ~f=read,
  );
};

let tests = (
  "IncrementalLaw",
  [Alcotest.test_case("deleted module equals", `Quick, deleted_equals)]
  @ after_edits(~root=Exp)
  @ after_edits(~root=Mod)
  @ settled(~root=Exp)
  @ settled(~root=Mod)
  @ settled_cases
  @ [
    Alcotest.test_case(
      "a projector on the line after an unfinished form",
      `Quick,
      projector_after_open_form,
    ),
  ]
  @ operators
  @ drawers
  @ drawn
  @ [
    Alcotest.test_case(
      "one line with a proof and a stepper",
      `Quick,
      Drawn.columns,
    ),
  ]
  @ presentation
  @ splices
  @ stray_closer(~root=Exp)
  @ stray_closer(~root=Mod)
  @ history
  @ definitions
  @ nested_edits
  @ wrapped_lets
  @ [
    Alcotest.test_case(
      "an edit closes measured steps and keeps the proof height",
      `Quick,
      Drawn.keep_proof,
    ),
    Alcotest.test_case("adopted ids in a member", `Quick, inline_collections),
  ]
  @ [
    Alcotest.test_case("new root, same pieces", `Quick, change_root),
    Alcotest.test_case("reloaded member list", `Quick, saved_members),
  ]
  @ [
    Alcotest.test_case("a late height after switching calls", `Quick, () =>
      require(
        "late height",
        Drawn.delayed_resize("let f = fun x -> x in (f(1), f(2))"),
      )
    ),
    Alcotest.test_case(
      "a late height after splitting a line of proofs",
      `Quick,
      Drawn.split_proofs,
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=20,
      "steps ignore a delayed height from a different call of the same probe",
      QCheck.make(~print=Fn.id, Fuzz.drawer_calls),
      Drawn.delayed_resize,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=35,
      "the value drawn under the last line agrees with an unprobed evaluation",
      Fuzz.drawer_programs,
      Drawn.displayed_value,
    ),
);
