open Alcotest;
open Haz3lcore;
open IncrementalCheck;
open Poly;

let single_edit = (~root: Sort.t, source, needle, repl, ()) => {
  let seg = CorpusUtil.seg_of(~root, source);
  let (edited, found) =
    CorpusUtil.edit_token(~keep_id=true, ~needle, ~repl, seg);
  check(bool, "edited " ++ needle, true, found);
  let fallback = MakeTerm.Incr.fell_back^;
  let before = check_program(~root, "before", seg);
  let analyzed = MakeTerm.Incr.full_analyzed^;
  let measured = M.Incr.built^;
  let skeletons = MakeTerm.Incr.skels_kept^;
  let previous = (seg, Id.Map.empty, Id.Map.empty);
  let after = check_program(~root, ~previous, "after", edited);
  check(int, "no fallback", fallback, MakeTerm.Incr.fell_back^);
  check(
    int,
    "one item and its enclosing module, if any",
    Sort.equal(root, Exp) ? 2 : 1,
    MakeTerm.Incr.full_analyzed^ - analyzed,
  );
  check(
    int,
    "unchanged level skeletons",
    Sort.equal(root, Exp) ? 2 : 1,
    MakeTerm.Incr.skels_kept^ - skeletons,
  );
  check(int, "one chunk measured", 1, M.Incr.built^ - measured);
  check(bool, "other chunks", true, List.length(after) > 2);
  check(
    int,
    "one chunk redrawn",
    1,
    List.fold2_exn(before, after, ~init=0, ~f=(n, a, b) =>
      phys_equal(a, b) ? n : n + 1
    ),
  );
  check(
    bool,
    "the parse is shared",
    true,
    phys_equal(
      MakeTerm.program(~root, edited),
      MakeTerm.program(~root, ~previous=seg, edited),
    ),
  );
};

let buffer_shrinks_and_grows = () => {
  let root = Sort.Exp;
  let seg = CorpusUtil.seg_of(~root, "let a = 1 in\nlet b = 2 in\na + b");
  let term_data = whole(~root, seg).term_data;
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  let measured =
    M.Incr.of_segment(~root, ~cache=M.Incr.mk_cache(), seg, shapes, rows);
  let items = ItemSpans.completion_slices(seg);
  List.iter(
    ~f=
      n => {
        let buffer_ids = Segment.ids(List.concat(List.take(items, n)));
        check_html(
          "first " ++ string_of_int(n) ++ " items",
          measured,
          whole_view(~buffer_ids, ~shapes, ~rows, ~term_data, seg),
          chunked_view(~buffer_ids, ~shapes, ~rows, ~term_data, measured),
        );
      },
    [3, 2, 1, 2, 3, 0, 3],
  );
};

let complete_programs = () =>
  List.iter(CorpusUtil.edge_programs, ~f=((name, src)) =>
    ignore(check_program(~root=Exp, name, CorpusUtil.seg_of(src)))
  );

let check_incomplete = programs =>
  List.iter(
    programs,
    ~f=((name, src)) => {
      let seg = Option.value_exn(CorpusUtil.typed_seg(src), ~message=name);
      ignore(check_program(~root=Exp, name, seg));
    },
  );

let (unfinished_forms, unfinished_nested) =
  List.split_n(
    CorpusUtil.incomplete_programs,
    List.length(CorpusUtil.incomplete_programs) / 2,
  );

/* A comment above a blank line is already in an earlier chunk when
   the member's let chain begins. Neither partition may emit it again. */
let member_trivia = () =>
  List.iter(
    [Sort.Exp, Sort.Mod],
    ~f=root => {
      let close = Sort.equal(root, Mod) ? "};\nM.a" : "} in\nM.a";
      let source =
        "module M = {\n  let a = 1;\n  #note#\n\n  let d = 4 in\n  a + d\n"
        ++ close;
      ignore(
        check_program(~root, source, CorpusUtil.seg_of(~root, source)),
      );
    },
  );

/* A neighboring member can change the sort at a separator without
   changing the measured chunk. Exercise the view before the next statics. */
let nested_sort = () => {
  let seg =
    CorpusUtil.seg_of("module A = {\n  let a = 1;\n  let b = 2\n} in\nA.b");
  let term_data = whole(~root=Exp, seg).term_data;
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  let measured = M.program(~root=Exp, seg, shapes, rows);
  let before = chunked_view(~shapes, ~rows, ~term_data, measured);
  let id = List.hd_exn(EditingPrelude.find_tiles(Tile.is_semi, seg)).id;
  let d = Id.Map.find_exn(term_data, id);
  let term_data =
    Id.Map.set(
      term_data,
      ~key=id,
      ~data={
        ...d,
        sort: Pat,
      },
    );
  /* A second view sees the new sort first. The original view still
     has to notice the change when it is next shown. */
  ignore(
    chunked_view(~owner=Some(7), ~shapes, ~rows, ~term_data, measured),
  );
  let expected = whole_view(~shapes, ~rows, ~term_data, seg);
  let after = chunked_view(~shapes, ~rows, ~term_data, measured);
  check(
    bool,
    "a changed class",
    true,
    List.exists2_exn(before, after, ~f=(a, b) => !phys_equal(a, b)),
  );
  check_html("separator", measured, expected, after);
};

/* Force the fallback on a *completed* segment too. Reading its shards
   without the original masks would make the open tile appear complete. */
let forced_fallback = (~root, ()) => {
  let seg = CorpusUtil.typed_zipper(~root, "(1") |> Zipper.unselect_and_zip;
  let (completed, masks) = MakeTerm.semantic_segment(~root, seg);
  check(bool, "nonempty shard mask", false, Id.Map.is_empty(masks));
  let expected = whole(~root, ~masks, completed);
  check(
    bool,
    "the mask changes the term",
    false,
    same(expected.term, whole(~root, completed).term),
  );
  /* The same complete pieces can be read once with a missing-delimiter
     mask and once as written. A hit on the unmasked item's key alone
     would lose the incomplete annotation. */
  let unmasked = MakeTerm.program(~root, completed);
  let masked =
    MakeTerm.program(~root, ~previous=completed, ~masks, completed);
  records_agree("changing the mask", expected, masked);
  records_agree(
    "written again",
    unmasked,
    MakeTerm.program(~root, completed),
  );
  let (_, previous) = MakeTerm.Incr.go_incr(~root, ~masks, completed);
  let (written, _) = MakeTerm.Incr.go_incr(~root, ~previous?, completed);
  records_agree("removing the mask", whole(~root, completed), written);
  let check_fallback = (~masks=?, seg) => {
    let before = MakeTerm.Incr.fell_back^;
    let (parsed, _) = MakeTerm.Incr.go_incr(~root, ~masks?, seg);
    check(bool, "fell back", true, MakeTerm.Incr.fell_back^ > before);
    records_agree("fallback", whole(~root, ~masks?, seg), parsed);
  };
  MakeTerm.Incr.refuse_join := Some(root);
  Stdlib.Fun.protect(
    ~finally=() => MakeTerm.Incr.refuse_join := None,
    () => {
      check_fallback(seg);
      check_fallback(~masks, completed);
    },
  );
};

/* The pieces of [b)] do not change when the preceding member goes.
   The closer now reads b itself, not the sequence of members. */
let first_member = () => {
  let root = Sort.Mod;
  let both =
    CorpusUtil.typed_zipper(~root, "let a = 1; let b = 2)")
    |> Zipper.unselect_and_zip;
  let members = ItemSpans.keyed(ItemSpans.top(~root, both));
  check(int, "two members", 2, List.length(members));
  let last = snd(List.last_exn(members));
  let count = MakeTerm.Incr.fell_back^;
  ignore(
    List.fold(
      [both, last, both],
      ~init=None,
      ~f=(previous, seg) => {
        let (parsed, next) = MakeTerm.Incr.go_incr(~root, ~previous?, seg);
        records_agree(
          "moving into or out of first place",
          whole(~root, seg),
          parsed,
        );
        next;
      },
    ),
  );
  check(int, "always joined", count, MakeTerm.Incr.fell_back^);
};

/* A bad join must not charge the next key for a second read of every
   definition. Exercise the transition both into and out of fallback. */
let keep_members = () => {
  let run = (root, source) => {
    let initial = CorpusUtil.seg_of(~root, source);
    let step = (previous, needle, repl, seg, refuse) => {
      let (seg, found) =
        CorpusUtil.edit_token(~keep_id=true, ~needle, ~repl, seg);
      check(bool, "changed the middle member", true, found);
      let before = MakeTerm.Incr.full_analyzed^;
      let count = MakeTerm.Incr.fell_back^;
      MakeTerm.Incr.refuse_join := refuse ? Some(Mod) : None;
      let (parsed, next) =
        Stdlib.Fun.protect(
          ~finally=() => MakeTerm.Incr.refuse_join := None,
          () => MakeTerm.Incr.go_incr(~root, ~previous?, seg),
        );
      check(
        int,
        "refused joins",
        refuse ? 1 : 0,
        MakeTerm.Incr.fell_back^ - count,
      );
      check(
        int,
        "read one member and any enclosing shell",
        Sort.equal(root, Mod) ? 1 : 2,
        MakeTerm.Incr.full_analyzed^ - before,
      );
      records_agree("members", whole(~root, seg), parsed);
      (next, seg);
    };
    let (_, previous) = MakeTerm.Incr.go_incr(~root, initial);
    let (previous, seg) = step(previous, "22", "220", initial, true);
    let (previous, seg) = step(previous, "220", "221", seg, true);
    let (previous, seg) = step(previous, "221", "222", seg, false);
    ignore(step(previous, "222", "223", seg, false));
  };
  let body = "let a = 11; let b = 22; let c = 33";
  run(Mod, body);
  run(Exp, "module M = { " ++ body ++ " } in M.b");
};

/* A member separator is a binary node. The order used to send actions
   to its two projectors is not the order of a chain of let ... in. */
let member_projectors = () => {
  let pair = "^^slider(1); ^^fold(2)";
  List.iter(
    [
      (Sort.Mod, pair),
      (Exp, "module M = { " ++ pair ++ " } in M"),
      (Mod, pair ++ "; ^^slider(3); ^^slider(4)"),
    ],
    ~f=((root, src)) => {
      let seg = CorpusUtil.seg_of(~root, src);
      let parsed = whole(~root, seg);
      check(
        bool,
        "several projectors",
        true,
        List.length(parsed.projector_list) >= 2,
      );
      records_agree(src, parsed, MakeTerm.program(~root, seg));
    },
  );
};

let continuation = () => {
  let source = "1; x = 2";
  let seg = CorpusUtil.typed_zipper(source) |> Zipper.unselect_and_zip;
  let before = MakeTerm.Incr.fell_back^;
  ignore(check_program(~root=Exp, source, seg));
  check(int, "a joint parse, no fallback", before, MakeTerm.Incr.fell_back^);
};

let broken_member = () => {
  let root = Sort.Mod;
  let src = "let a 1";
  let seg = CorpusUtil.typed_zipper(~root, src) |> Zipper.unselect_and_zip;
  ignore(check_program(~root, src, seg));
};

/* A broken member's ID belongs to a different term once the body has
   more than one member. Keep the child and its IDs across that change. */
let broken_body = () => {
  let root = Sort.Mod;
  let typed = s =>
    CorpusUtil.typed_zipper(~root, s) |> Zipper.unselect_and_zip;
  let seg = typed("module M = { : }");
  ignore(check_program(~root, "single colon", seg));
  let prefix =
    typed("let x = 1; 2") |> ItemSpans.completion_slices |> List.hd_exn;
  let more =
    Zipper.MapPiece.of_segment(
      fun
      | Tile({ form: Compound(ModBody), children: [body], _ } as t) => [
          Tile({
            ...t,
            children: [prefix @ body],
          }),
        ]
      | p => [p],
      seg,
    );
  check(bool, "a new sibling", false, same(seg, more));
  ignore(
    check_program(
      ~root,
      ~previous=(seg, Id.Map.empty, Id.Map.empty),
      "with a sibling",
      more,
    ),
  );
};

/* The equals keeps its ID when the selection around it is wrapped.
   This puts two pieces of the same tile on different levels. */
let wrapped_middle = () => {
  let root = Sort.Exp;
  let z = CorpusUtil.typed_zipper("let x = 1 in 2");
  let after =
    Test_Editing.perform(
      z,
      [
        Move(
          Point(
            {
              row: 0,
              col: 9,
            },
            None,
          ),
        ),
        Select(Resize(Line(Left))),
        Select(Resize(Local(Right, ByToken))),
        Insert("["),
      ],
    );
  let seg = Zipper.unselect_and_zip(after);
  check(
    string,
    "the middle is inside the list",
    "let[ x = 1] in 2",
    EditingPrelude.print_seg(seg),
  );
  ignore(check_program(~root, "wrapped middle", seg));
  let (completed, masks) = MakeTerm.semantic_segment(~root, seg);
  records_agree(
    "completed middle",
    whole(~root, ~masks, completed),
    MakeTerm.program(~root, ~masks, completed),
  );
};

/* An unchanged last line becomes an internal line. Only the final
   chunk gets the trailing row and the zero-width text marker. */
let last_row = () => {
  let root = Sort.Mod;
  let segment = CorpusUtil.seg_of(~root, "let a = 1;\nlet b = 2");
  let prefix = List.take_while(segment, ~f=p => !Piece.is_linebreak(p));
  let break = List.find_exn(segment, ~f=Piece.is_linebreak);
  let first = prefix @ [break];
  let cache = M.Incr.mk_cache();
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  List.iter(
    [first, segment, first],
    ~f=seg => {
      let m = M.Incr.of_segment(~root, ~cache, seg, shapes, rows);
      ignore(
        check_drawn(
          ~shapes,
          ~rows,
          ~buffer_ids=[],
          ~term_data=TermData.empty,
          "final line",
          seg,
          m,
        ),
      );
    },
  );
};

/* The syntax's source can be reused only for the same zipper inputs.
   An unparsed buffer is drawn but not submitted to semantics. */
let source = () => {
  let z = CorpusUtil.typed_zipper("1");
  let syntax = CachedSyntax.init(~root=Exp, z);
  let other = CorpusUtil.typed_zipper("2");
  let hint = [Piece.Secondary(Secondary.mk(Id.mk(), "#x#"))];
  let with_buffer = {
    ...z,
    selection: Selection.mk_buffer(Unparsed, hint),
  };
  let cached = CachedSyntax.semantic_source(z, syntax);
  require(
    "own zipper reuses exactly its segment",
    Option.exists(cached, ~f=phys_equal(syntax.segment)),
  );
  let check_source = (z, s) =>
    require(
      "stale or provisional segment must not be reused",
      Option.is_none(CachedSyntax.semantic_source(z, s)),
    );
  check_source(other, syntax);
  check_source(with_buffer, CachedSyntax.init(~root=Exp, with_buffer));
  check_source(
    {
      ...z,
      selection: Selection.mk(hint),
    },
    syntax,
  );
  check_source(
    z,
    {
      ...syntax,
      segment: Zipper.zip(other),
    },
  );
};

/* In a derivation the parser assigns a single mold to several sorts.
   Statics can arrive after a first render of exactly the same pieces. */
let refined = () => {
  let root = Sort.Drv(Exp);
  let z = CorpusUtil.typed_zipper(~root, "[] |- A /\\ B");
  let syntax = CachedSyntax.init(~root, z);
  let draw = info_map =>
    check_drawn(
      ~shapes=syntax.shape_map,
      ~rows=syntax.refractor_rows,
      ~buffer_ids=[],
      ~term_data=syntax.term_data,
      ~info_map,
      "derivation",
      syntax.segment,
      syntax.measured,
    );
  let before = draw(Id.Map.empty);
  let after =
    draw(
      Test_Statics_Prelude.statics(MakeTerm.from_zip_for_sem(z, ~root).term),
    );
  require(
    "judgement highlighted",
    !List.for_all2_exn(before, after, ~f=phys_equal),
  );
};

/* The same inferred type can be shown under either setting. */
let quantifiers = () => {
  let seg =
    CorpusUtil.seg_of("let id : poly a -> a -> a = fun x -> x in id")
    |> Zipper.MapPiece.of_segment(
         fun
         | Tile({ form: Compound(Poly), _ } as t) => [
             Tile({
               ...t,
               id: Id.mk_implicit(),
             }),
           ]
         | p => [p],
       );
  check(
    bool,
    "implicit tile",
    true,
    List.exists(Segment.ids(seg), ~f=Id.is_implicit),
  );
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  let measured = M.program(~root=Exp, seg, shapes, rows);
  let term_data = whole(~root=Exp, seg).term_data;
  List.iter(
    [true, false, true],
    ~f=show_implicit_quantifiers => {
      let settings = {
        ...settings,
        core: {
          ...settings.core,
          show_implicit_quantifiers,
        },
      };
      ignore(
        check_drawn(
          ~shapes,
          ~rows,
          ~settings,
          ~buffer_ids=[],
          ~term_data,
          "implicit poly",
          seg,
          measured,
        ),
      );
    },
  );
};

/* A drawn shard has no children. Compare the reuse decision to the
   complete record the chunk displays. Keep the ID through each edit. */
let changed_shards = () => {
  let t: Tile.t = {
    id: Id.mk(),
    form: Compound(ModBody),
    sort: Exp,
    shards: [0, 1],
    children: [],
  };
  let old = M.Shard(t, 0);
  List.iter(
    [
      (
        "form",
        M.Shard(
          {
            ...t,
            form: Compound(Parens),
          },
          0,
        ),
      ),
      (
        "sort",
        Shard(
          {
            ...t,
            sort: Typ,
          },
          0,
        ),
      ),
      (
        "shards",
        Shard(
          {
            ...t,
            shards: [0],
          },
          0,
        ),
      ),
      ("position", Shard(t, 1)),
      (
        "identity",
        Shard(
          {
            ...t,
            id: Id.mk(),
          },
          0,
        ),
      ),
      (
        "unchanged",
        Shard(
          {
            ...t,
            shards: [0, 1],
          },
          0,
        ),
      ),
    ],
    ~f=((what, fresh)) =>
    check(bool, what, same(old, fresh), M.token_eq(old, fresh))
  );
};

/* Keep a live editor warm while an old one disappears. Even below
   the bound its old node should eventually be released. An explanation
   is drawn once and must not occupy a cache slot or age live entries. */
let chunk_lifetime = () => {
  let seg = CorpusUtil.seg_of("x");
  let term_data = whole(~root=Exp, seg).term_data;
  let (shapes, rows) = (Id.Map.empty, Id.Map.empty);
  let m = M.program(~root=Exp, seg, shapes, rows);
  let draw = owner =>
    chunked_view(~owner, ~term_data, ~shapes, ~rows, m) |> List.hd_exn;
  let gone = draw(Some(1));
  let live = draw(Some(2));
  let temporary = draw(None);
  for (_ in 1 to 32) {
    require("no retained explanation", !phys_equal(temporary, draw(None)));
  };
  require("only stable views count", phys_equal(gone, draw(Some(1))));
  for (_ in 1 to 32) {
    require("active editor", phys_equal(live, draw(Some(2))));
  };
  require("old editor released", !phys_equal(gone, draw(Some(1))));
};

let tests = (
  "IncrementalSyntax",
  [
    test_case("keep the members of a failed join", `Quick, keep_members),
    test_case("a member becomes first", `Quick, first_member),
    test_case("a wrapped equals inside a let", `Quick, wrapped_middle),
    test_case("an unchanged last line", `Quick, last_row),
    test_case("the zipper for the semantic source", `Quick, source),
    test_case("the implicit poly setting changes", `Quick, quantifiers),
    test_case("a module body absorbs a lone colon", `Quick, broken_body),
    test_case("a broken member keeps its own term", `Quick, broken_member),
    test_case("a cut in a left operand", `Quick, continuation),
    test_case("projectors in different members", `Quick, member_projectors),
    test_case(
      "the comment above a member's let chain",
      `Quick,
      member_trivia,
    ),
    test_case("refined derivation sorts", `Quick, refined),
    test_case("a nested separator changes sort", `Quick, nested_sort),
    test_case(
      "fallback keeps masks at Exp",
      `Quick,
      forced_fallback(~root=Exp),
    ),
    test_case(
      "fallback keeps masks at Mod",
      `Quick,
      forced_fallback(~root=Mod),
    ),
    test_case(
      "edit a definition in a module",
      `Quick,
      single_edit(
        ~root=Exp,
        "module A = {\n  let a = 11;\n  let b = 22;\n  let c = 33\n} in\nmodule B = {\n  let d = 44;\n  let e = 55\n} in\nA.b",
        "22",
        "220",
      ),
    ),
    test_case(
      "edit the middle member of a file",
      `Quick,
      single_edit(
        ~root=Mod,
        "let a = 11;\nlet b = 22;\nlet c = 33",
        "22",
        "220",
      ),
    ),
    test_case(
      "a suggestion shrinks and grows back",
      `Quick,
      buffer_shrinks_and_grows,
    ),
    test_case("complete programs", `Quick, complete_programs),
    test_case("unfinished forms", `Quick, () =>
      check_incomplete(unfinished_forms)
    ),
    test_case("unfinished nested programs", `Quick, () =>
      check_incomplete(unfinished_nested)
    ),
    test_case("only keep chunks for active editors", `Quick, chunk_lifetime),
    test_case(
      "a changed number of spaces in a hole",
      `Quick,
      () => {
        let hole = (spaces): Segment.t => [
          Grout(Grout.mk(~spaces, Convex)),
        ];
        let kept = EditIdentity.reuse(hole(1), hole(3));
        check(
          string,
          "replacement text",
          "   ",
          Printer.of_segment(~holes="", kept),
        );
      },
    ),
    test_case("a changed shard under the same id", `Quick, changed_shards),
  ],
);
