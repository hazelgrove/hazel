open Haz3lcore;
open IncrementalCheck;
module Fuzz = Test_RoundtripFuzz;

/* Wrapping only "let" in { } can strand "=" and "in" as two
   pieces with the same ID, both missing an opener. On 48b5a4045d
   Tile.reassemble then asserts even in the whole completer. Only
   the completed parse has no reference in this case. Keep checking
   the edit, raw syntax, positions and drawn lines. */
let has_completion = (~root, source) => {
  let open_left =
    Segment.incomplete_tiles_deep(source)
    |> List.filter_map(~f=(tile: Tile.t) =>
         Tile.l_shard(tile) > 0 ? Some(tile.id) : None
       );
  !List.contains_dup(open_left, ~compare=Id.compare)
  || (
    switch (CanonicalCompletion.complete_segment_deep(~sort=root, source)) {
    | exception (Assert_failure((file, _, _)))
        when String.is_suffix(file, ~suffix="Tile.re") =>
      false
    | _ => true
    }
  );
};

/* From a warm editor, compare every read used in a patch to a whole
   read on the pieces the zipper now contains. In particular, none of
   the IDs (including those in nested term maps) are normalized away. */
let check =
    (~root, ~settings=?, ~info_map=?, z: Zipper.t, syntax: CachedSyntax.t) => {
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
  if (has_completion(~root, source)) {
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

/* The editor loader restores a trailing hole where a fragment needs
   one. Keep even a final blank line and start the moves at the end. */
let load = (~root, src) => {
  let z =
    PersistentZipper.parse_text(~root, ~source="random edits", src ++ "\n")
    |> Option.value_exn;
  {
    ...Zipper.unzip(Zipper.zip(z)),
    refractors: z.refractors,
  };
};

/* Compare local remolding and regrouting to the old entire pass on
   the same state, including the caret and all old IDs. During this
   second read regrout can allocate new grouts, each with its own fresh
   ID. Compare their positions and shapes. This narrower exception is
   unnecessary in the editor comparison above, which uses one edit. */
let check_normalization = (~root, direction, z: Zipper.t) => {
  let z =
    Selection.is_empty(z.selection)
      ? z : Zipper.normalize_and_destroy_selection(z);
  let original =
    List.fold(
      Segment.ids(Zipper.zip(z)),
      ~init=Id.Set.empty,
      ~f=Id.Set.add,
    );
  let without_fresh_grout =
    Zipper.MapPiece.go(
      fun
      | Grout(g) when !Id.Set.mem(original, g.id) => [
          Grout({
            ...g,
            id: Id.invalid,
          }),
        ]
      | p => [p],
    );
  let local =
    Grout.keeping_owed_space(() =>
      Zipper.remold_regrout(direction, z, ~root)
    );
  let global =
    Grout.keeping_owed_space(() =>
      Zipper.remold(z, ~root) |> Zipper.regrout(direction)
    );
  require(
    "normalization",
    same(without_fresh_grout(local), without_fresh_grout(global)),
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
      true;
    },
  );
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
      let z = Fuzz.apply_at(~root, z, a);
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

let draw_edits = (~previous=?, z, actions) => {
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
      | Select(_) => ()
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

let definitions =
  List.concat_map(
    EditorWork.definitions,
    ~f=shape => {
      let law = (speed_level, n, count) =>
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
            QCheck.(pair(int_bound(n - 1), int_bound(9))),
            inside(shape, n, Poly.equal(speed_level, `Slow)),
          ),
        );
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
    let (single, previous) =
      draw_edits(z, [select(n + 3, 3), Insert(digit)]);
    require("removed all locals", !contains(single, number));
    let body = EditorWork.local_body(n);
    let (again, _) =
      draw_edits(~previous, single, [select(3, 3), Paste(body)]);
    require("restored the local bindings", contains(again, number));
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
      let law = (speed_level, n) =>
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
            QCheck.(pair(int_bound(n - 1), int_bound(9))),
            local_edits(edit, n),
          ),
        );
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

let tests = (
  "IncrementalLaw",
  after_edits(~root=Exp)
  @ after_edits(~root=Mod)
  @ operators
  @ presentation
  @ splices
  @ stray_closer(~root=Exp)
  @ stray_closer(~root=Mod)
  @ history
  @ definitions
  @ nested_edits
  @ wrapped_lets
  @ [Alcotest.test_case("new root, same pieces", `Quick, change_root)],
);
