open Haz3lcore;
open IncrementalCheck;
module Fuzz = Test_RoundtripFuzz;

/* From a warm editor, compare every read used in a patch to a whole
   read on the pieces the zipper now contains. In particular, none of
   the IDs (including those in nested term maps) are normalized away. */
let check =
    (~root, ~settings=?, ~info_map=?, z: Zipper.t, syntax: CachedSyntax.t) => {
  /* The next delete in either direction must have a character there. */
  switch (z.caret, z.selection.content) {
  | (Inner(i), []) =>
    require(
      "caret is inside its token",
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        i >= 0 && i + 1 < Token.length(t)
      ),
    )
  | _ => ()
  };
  let segment = Zipper.unselect_and_zip(z);
  require("segment", same(segment, syntax.segment));
  require(
    "missing shards",
    same(Segment.global_missing_shards(segment), syntax.missing_shards),
  );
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
  /* Check the semantic parse too, using the *same* completion to retain
     its newly allocated grout IDs. The choice of where to complete is
     tested independently by Test_CompletionLaw. */
  let source = MakeTerm.semantic_source(z);
  Option.iter(CachedSyntax.semantic_source(z, syntax), ~f=s =>
    require("cached source", same(source, s))
  );
  {
    let (semantic, snapshot) =
      MakeTerm.from_zip_for_sem_with_completion(z, ~root);
    require("semantic source", same(source, snapshot.source));
    let (_, masks) = MakeTerm.semantic_segment(~root, source);
    records_agree(
      "completed",
      whole(~root, ~masks, snapshot.completed),
      semantic,
    );
  };

  let buffer_ids =
    Selection.is_buffer(z.selection) ? syntax.selection_ids : [];
  ignore(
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
    ),
  );
};

let load = Fuzz.load;

/* Compare local remolding and regrouting to the old entire pass on
   the same state, including the caret and all old IDs. During this
   second read regrout can allocate new grouts and give back the spaces
   a grout owed, each with its own fresh ID. Compare their positions
   and shapes. This narrower exception is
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
  let without_fresh_ids =
    Zipper.MapPiece.go(
      fun
      | Grout(g) when !Id.Set.mem(original, g.id) => [
          Grout({
            ...g,
            id: Id.invalid,
          }),
        ]
      | Secondary(w)
          when Secondary.is_space(w) && !Id.Set.mem(original, w.id) => [
          Secondary({
            ...w,
            id: Id.invalid,
          }),
        ]
      | p => [p],
    );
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
    Id.Map.empty,
    Id.Map.empty,
    CachedSyntax.mark_old(old),
  );

let after_edits = (~root) => {
  let programs = Fuzz.item_programs(~root);
  QuickAndSlow.law(
    ~quick=3,
    ~count=250,
    "after each edit, syntax, positions and drawn lines agree with a whole read at "
    ++ Sort.show(root),
    Fuzz.edits_of(programs),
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
      ignore(
        Fuzz.edited(
          ~root,
          ~load,
          ~observe,
          programs,
          ~edit=n => [Fuzz.wide_action_of(n)],
          case,
        ),
      );
      Option.iter(first^, ~f=((seg, measured)) =>
        layout_agrees(
          "earlier snapshot",
          M.of_segment(seg, Id.Map.empty, Id.Map.empty),
          measured,
        )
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
  QuickAndSlow.law(
    ~quick=5,
    ~count=600,
    "after each edit, whole mold and hole passes change nothing at "
    ++ Sort.show(root),
    Fuzz.edits_of(programs),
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
      ignore(
        Fuzz.edited(
          ~root,
          ~load,
          ~observe,
          programs,
          ~edit=settling_edit,
          case,
        ),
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
          ~f=Fuzz.apply_at(~root),
        );
      check(~root, z, CachedSyntax.init(~root, z));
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
  ];
};

/* A stray closer takes the preceding members into its operand. Neither
   this edit nor the next digit needs to read those members again. */
let stray_closer = (~root) => {
  let expected = Sort.equal(root, Mod) ? 1 : 2;
  let exercise = (case, closer) => {
    let (source, move, keys) = Fuzz.stray_closer(~root, ~closer, case);
    let z = Fuzz.apply_at(~root, load(~root, source), move);
    let step = ((z, old), a) => {
      let fallback = MakeTerm.Incr.fell_back^;
      let before = z;
      let z = Fuzz.apply_at(~root, z, a);
      require("the edit took effect", !phys_equal(before, z));
      let count = MakeTerm.Incr.full_analyzed^;
      let syntax = recalculate(~root, z, old);
      let analyzed = MakeTerm.Incr.full_analyzed^ - count;
      check(~root, z, syntax);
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
      (z, syntax);
    };
    ignore(
      List.fold(keys, ~init=(z, CachedSyntax.init(~root, z)), ~f=step),
    );
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=30,
    "a stray closer rereads just the member and its enclosing level at "
    ++ Sort.show(root),
    QCheck.(quad(int_bound(3), int_bound(3), int_bound(8), bool)),
    case => {
      List.iter([")", "]", "}"], ~f=exercise(case));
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
            List.init(n mod 3, ~f=_ =>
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
          statics: Id.Map.singleton(projector, Test_ProbeDrawer.statics),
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
        ~info_map,
        ~dyn_map=dynamics,
        ~elaborated=Some(statics.elaborated),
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
  let segment = (m: Web.History.Model.t) =>
    Web.Page.Update.get_editor(m.current).editor.syntax.segment;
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
            let info = (m: Web.History.Model.t) =>
              Web.Page.Update.get_editor(m.current).statics.info_map;
            let before = info(start);
            let pending = edit(start, Paste(source));
            require("statics pending", phys_equal(before, info(pending)));
            require(
              "paste changed the code",
              !same(segment(start), segment(pending)),
            );
            let ready = roundtrip(start, pending) |> refresh;
            require(
              "late statics arrived",
              !phys_equal(before, info(ready)),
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

/* A resize does not mark the syntax old. Exercise that path as well
   as the ordinary edits, including edits that remove the theorem. */
/* Removing the equals can leave signature braces in expression position.
   The module items wrapping them must keep their IDs across reads. */
let deleted_equals = () => {
  let root = Sort.Mod;
  let z =
    Fuzz.position(
      load(~root, "module M : { let x : Int } = { let x = 1 }; M.x"),
      18,
    );
  let old = CachedSyntax.init(~root, z);
  let z = Fuzz.apply_at(~root, z, Destruct(Local(Right, ByChar)));
  let syntax = recalculate(~root, z, old);
  check(~root, z, syntax);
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
  @ presentation
  @ splices
  @ stray_closer(~root=Exp)
  @ stray_closer(~root=Mod)
  @ history
  @ [Alcotest.test_case("new root, same pieces", `Quick, change_root)],
);
