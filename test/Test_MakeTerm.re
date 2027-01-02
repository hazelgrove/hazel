/**
 * This file contains tests to validate the `MakeTerm` module's ability to convert
 * zippers into expressions.
 */
open Alcotest;
module Fresh = Language.IdTagged.FreshGrammar;
let exp_typ =
  testable(
    Fmt.using(Language.Exp.show, Fmt.string),
    Language.Exp.fast_equal,
  );

let parse_exp = (s: string) => {
  switch (Haz3lcore.Parser.to_term(s, ~root=Exp)) {
  | Some(e) => e
  | None => Alcotest.fail("Failed to parse expression: " ++ s)
  };
};
let exp_check = (expected, actual) =>
  check(exp_typ, actual, expected, parse_exp(actual));

/* The ids of the tiles of [seg], those in tiles and projectors included. */
let rec tile_ids = (seg: Haz3lcore.Segment.t): list(Util.Id.t) =>
  List.concat_map(
    ~f=
      (p: Haz3lcore.Piece.t) =>
        switch (p) {
        | Tile(t) => [t.id, ...List.concat_map(~f=tile_ids, t.children)]
        | Projector(pr) => tile_ids([pr.syntax])
        | Grout(_)
        | Secondary(_) => []
        },
    seg,
  );

/* `terms` has, for each tile's id under which [term] has a term, a term of one
   of the sorts [term] has there: the parse can turn a piece it has registered
   into a term of another sort, as it does with a stray `?` between module
   items. Terms can share an id, as a module's item does that is an
   expression. */
let terms_have_right_sorts =
    (~tiles, terms: Haz3lcore.TermMap.t, term: Language.Exp.t): bool => {
  open Language;
  let sort: Any.t => string =
    fun
    | Exp(_) => "Exp"
    | Pat(_) => "Pat"
    | Typ(_) => "Typ"
    | TPat(_) => "TPat"
    | Rul(_) => "Rul"
    | Drv(_) => "Drv"
    | Mod(_) => "Mod"
    | Sig(_) => "Sig"
    | Hyp(_) => "Hyp"
    | MPat(_) => "MPat"
    | Label(_) => "Label"
    | Any(_) => "Any";
  let sorts = ref(Util.Id.Map.empty);
  let see = (wrap, continue, tm) => {
    let any = wrap(tm);
    List.iter(Any.ids(any), ~f=id =>
      sorts := Util.Id.Map.add_multi(sorts^, ~key=id, ~data=sort(any))
    );
    continue(tm);
  };
  let _: Exp.t =
    Exp.map_term(
      ~f_exp=see(e => Grammar.Exp(e)),
      ~f_pat=see(p => Grammar.Pat(p)),
      ~f_typ=see(t => Grammar.Typ(t)),
      ~f_tpat=see(tp => Grammar.TPat(tp)),
      ~f_mod=see(m => Grammar.Mod(m)),
      ~f_sig=see(s => Grammar.Sig(s)),
      ~f_hyp=see(h => Grammar.Hyp(h)),
      ~f_mpat=see(mp => Grammar.MPat(mp)),
      ~f_label=see(l => Grammar.Label(l)),
      term,
    );
  Util.Id.Map.for_alli(sorts^, ~f=(~key as id, ~data as sorts) =>
    switch (Util.Id.Map.find(terms, id)) {
    /* The walk does not enter judgments. An edit can leave one half of a tile
       in a judgment and the other outside it, both with the tile's id. */
    | Some(Drv(_)) =>
      List.length(List.filter(tiles, ~f=Util.Id.equal(id))) > 1
    | Some(registered) =>
      List.mem(sorts, sort(registered), ~equal=String.equal)
    /* a term the parse built itself, which has no tile */
    | None => !List.mem(tiles, id, ~equal=Util.Id.equal)
    }
  );
};

/* What is wrong with the parse of [seg]: which outputs, ids included, a second
   parse does not repeat (terms the parse builds itself get ids derived from the
   pieces they wrap), at which sorts MakeTerm.skel_of reuses a skeleton that
   is not the one Segment.skel makes, and whether `terms` has another sort of
   term than the parse. */
let parse_faults = (~masks=?, seg: Haz3lcore.Segment.t): list(string) => {
  module Levels = Haz3lcore.Segment.SecondaryCollection;
  let a = Haz3lcore.MakeTerm.go_impl(~masks?, seg);
  let b = Haz3lcore.MakeTerm.go_impl(~masks?, seg);
  let levels: Levels.levels = Stdlib.Hashtbl.create(16);
  let _: Levels.secondary_map = Levels.collect(~levels, seg);
  let reuse_is_right = sort =>
    Stdlib.Hashtbl.fold(
      (_, l: Levels.level, right) =>
        right
        && (
          Option.is_none(l.skel)
          || Poly.equal(
               Haz3lcore.MakeTerm.skel_of(~sort, l),
               Haz3lcore.Segment.skel(~sort, l.seg),
             )
        ),
      levels,
      true,
    );
  [
    ("term", Poly.equal(a.term, b.term)),
    ("terms", Poly.equal(a.terms, b.terms)),
    (
      "terms at their sorts",
      terms_have_right_sorts(~tiles=tile_ids(seg), a.terms, a.term),
    ),
    ("term_data", Poly.equal(a.term_data, b.term_data)),
    ("projectors", Poly.equal(a.projectors, b.projectors)),
    ("projector_list", Poly.equal(a.projector_list, b.projector_list)),
  ]
  @ List.map(Language.Sort.all, ~f=sort =>
      ("skel at " ++ Language.Sort.show(sort), reuse_is_right(sort))
    )
  |> List.filter_map(~f=((what, right)) => right ? None : Some(what));
};

/* Programs with what the parse builds or reads in its own way: items of modules
   and signatures, some of them stray or without a `;`, kids of another sort,
   projectors and judgments */
let programs =
  Array.append(
    Test_RoundtripFuzz.label_programs,
    [|
      "{ let x = 1; type T = Int; module M = { let y = 2 }; ?; 1abc }",
      "{ let x = 1 let y = 2 }",
      "{ let x = 1 ? let y = 2 }",
      "{ type t = Int 1abc type u = Bool }",
      "{ let x = 1; Int }",
      "1 : w { x } + 2",
      "{ let x = 1 1 @@ 2 }",
      "let s : { let x : Int; type T = Int; ?; 1abc } = ? in s",
      "let s : { let x : Int let y : Int } = ? in s",
      "let s : { let x : Int; (a=1) } = ? in s",
      "let l : [(e=Int)] = [d=3] in fun (1=x) -> if ? then l else x",
      "let b = ^^check(true) in (x=^^fold(1 + 2))",
      "{ let x = 1 ^^check(true) }",
      "of_jdmt |- A end",
      "of_prop !A end",
      "of_ctx [A] end",
    |],
  );
/* Completion leaves every hole in place, at every depth: regrouting all that it
   gives changes nothing. */
let completion_faults = seg => {
  open Haz3lcore;
  let concave = Nib.Shape.concave();
  let regrouted = Segment.regrout((concave, concave), seg);
  if (Segment.equal(seg, regrouted)) {
    [];
  } else {
    let show =
      Printer.of_segment(~holes="?", ~concave_holes="⧖", ~refractors=[]);
    [
      "completion left a hole out of place: "
      ++ show(seg)
      ++ " regrouts to "
      ++ show(regrouted),
    ];
  };
};

/* `Segment.exists_deep` finds every tile, in whichever child of whichever tile
   it stands. Gives the tiles of [seg] that it misses. */
let tiles_missed = (seg: Haz3lcore.Segment.t): list(string) => {
  open Haz3lcore;
  /* a walk of all levels that is not `exists_deep` */
  let tiles = ref([]);
  let _: Segment.t =
    Segment.map_deep(
      level => {
        tiles :=
          List.filter_map(
            level,
            ~f=
              fun
              | Piece.Tile(t) => Some(t)
              | _ => None,
          )
          @ tiles^;
        level;
      },
      seg,
    );
  List.filter_map(tiles^, ~f=(t: Tile.t) =>
    Segment.exists_deep(~f=p => Id.equal(Piece.id(p), t.id), seg)
      ? None : Some(String.concat(~sep=" ", Tile.label(t)))
  );
};

/* The memo uses structural comparison (including ids). Replaying one
   renaming makes equal keys without relying on physical sharing. A single
   accidental collision is possible, so retry with independent ids. */
let check_zipper_hash = (z: Haz3lcore.Zipper.t) => {
  let hash = Haz3lcore.MakeTerm.zipper_hash;
  let renaming = ref(Util.Id.Map.empty);
  let copy = EditorWork.fresh_copy(~renaming, z);
  let replay = EditorWork.fresh_copy(~renaming, z);
  Poly.equal(copy, replay)
  && hash(copy) == hash(replay)
  && (
    List.is_empty(Haz3lcore.Zipper.zip(z))
    || hash(z) != hash(copy)
    || hash(z) != hash(EditorWork.fresh_copy(z))
  );
};

/* Compare a single insertion or deletion with its starting state.
   Require changed text and a different adjacent piece id or token.
   Caret moves and edits that restore the text are exempt. */
let edit_changes_hash = (z: Haz3lcore.Zipper.t, action) => {
  open Haz3lcore;
  let after = Test_RoundtripFuzz.apply(z, action);
  let neighbors = (z: Zipper.t) =>
    Tuple2.map(
      Siblings.neighbors(z.relatives.siblings),
      ~f=Option.map(~f=p => (Piece.id(p), Piece.token_of(p))),
    );
  let distinct = (a, b) =>
    MakeTerm.zipper_hash(a) != MakeTerm.zipper_hash(b);
  Poly.equal(neighbors(z), neighbors(after))
  || String.equal(
       Test_SelectionEdits.text(z),
       Test_SelectionEdits.text(after),
     )
  || distinct(z, after)
  /* Retry an accidental collision, keeping shared ids shared. */
  || {
    let renaming = ref(Util.Id.Map.empty);
    let copy = EditorWork.fresh_copy(~renaming);
    distinct(copy(z), copy(after));
  };
};

/* Moving the caret between two interior offsets of a multi-character token
   changes only [caret] while leaving siblings, selection and ancestors equal;
   the hash must still distinguish the two zippers. */
let inner_caret_changes_hash = (z: Haz3lcore.Zipper.t) => {
  open Haz3lcore;
  let apply = Test_RoundtripFuzz.apply;
  let token =
    apply(apply(apply(z, Insert("1")), Insert("2")), Insert("3"));
  let before = apply(token, Move(Local(Left, ByChar)));
  let after = apply(before, Move(Local(Left, ByChar)));
  let distinct = (a, b) =>
    MakeTerm.zipper_hash(a) != MakeTerm.zipper_hash(b);
  /* In incomplete code the insertions need not form a single token. */
  Poly.equal(before.caret, after.caret)
  || distinct(before, after)
  /* Retry an accidental collision, keeping shared ids shared. */
  || {
    let renaming = ref(Util.Id.Map.empty);
    let copy = EditorWork.fresh_copy(~renaming);
    distinct(copy(before), copy(after));
  };
};

let fuzz_zipper_hash = {
  open Haz3lcore;
  open Test_RoundtripFuzz;
  let starts =
    Array.append([|"1", "()", "[]", "( )"|], Test_SelectionEdits.programs);
  QuickAndSlow.law(
    ~quick=4,
    ~parts=13,
    ~count=500,
    "equal zippers hash alike, fresh programs and local edits separate",
    edits_of(starts),
    case => {
      let (_, z) = edited(starts, case);
      /* Empty tokens like () need not open a level. Also empty the
         current level explicitly to exercise a bare enclosing tile. */
      let empty =
        ZipperBase.update_siblings(
          _ => ([], []),
          {
            ...z,
            selection: Selection.empty,
            caret: Outer,
          },
        );
      /* Leave a prefix before the edit even on a one-token program. */
      let at_end = Zipper.unzip(Zipper.unselect_and_zip(z));
      let after_space = apply(at_end, Insert(" "));
      check_zipper_hash(z)
      && check_zipper_hash(apply(z, Select(All)))
      && check_zipper_hash(empty)
      && inner_caret_changes_hash(after_space)
      && edit_changes_hash(after_space, Insert("1"))
      && edit_changes_hash(z, Insert("1"))
      && edit_changes_hash(z, Destruct(Local(Left, ByChar)))
      && edit_changes_hash(z, Destruct(Local(Right, ByChar)));
    },
  );
};

let fuzz_parse =
  QuickAndSlow.law(
    ~quick=5,
    ~count=800,
    "editor-action fuzz: completion is regrouted and parsing reuses the right skeletons",
    Test_RoundtripFuzz.label_edits(programs),
    ((start, _, _) as case) => {
      let (actions, z) = Test_RoundtripFuzz.edited(programs, case);
      let (masks, seg) =
        Test_RoundtripFuzz.complete(
          Haz3lcore.Zipper.unselect_and_zip(~erase_buffer=true, z),
        );
      switch (completion_faults(seg) @ parse_faults(~masks, seg)) {
      | [] => true
      | faults =>
        QCheck.Test.fail_reportf(
          "%s, after %s: `%s` failed checks: %s",
          programs[start],
          Test_RoundtripFuzz.show_actions(actions),
          EditingPrelude.print_seg(seg),
          String.concat(~sep=", ", faults),
        )
      };
    },
  );

/* As they are, and as typed: only edit states reach some cross-sort tiles, as in
   `?:1(`, where [1] and the parens' kid each take a cross-sort hole */
let programs_parse_right = () =>
  List.iter(
    [
      "let f = fun (a=x, y) -> case x | 1 => [y] | _ => [] end in\nlet t : (Int, [Bool]) = (1, [true]) in\ntype T = Int + Bool in f(t)",
      "?:1(",
      "{ ? !!! 1 }",
      "{ let x = 1 let y = 2 }",
      "1 : { let a let b }",
      ...Array.to_list(programs),
    ],
    ~f=s => {
      /* Each character typed has the statics of all before it made. The quick
         run types the short programs, and reads the long ones only at once. */
      if (!QuickAndSlow.is_quick_run || String.length(s) <= 24) {
        let typed =
          Haz3lcore.Zipper.unselect_and_zip(
            ~erase_buffer=true,
            Test_RoundtripFuzz.type_string("typed: " ++ s, s),
          );
        let (masks, completed) = Test_RoundtripFuzz.complete(typed);
        check(
          list(string),
          "typed: " ++ s,
          [],
          parse_faults(~masks, completed),
        );
      };
      switch (Haz3lcore.Parser.to_segment(~root=Exp, s)) {
      | Some(seg) => check(list(string), s, [], parse_faults(seg))
      | None => Alcotest.fail("Failed to parse: " ++ s)
      };
    },
  );

let small_segments = n =>
  List.init(n, ~f=i =>
    Haz3lcore.Parser.to_segment(
      ~root=Exp,
      "(" ++ Int.to_string(i) ++ ", [2])",
    )
    |> Option.value_exn
  );
/* A lesson draws all its blocks of code each time: none may push another out
   of the memo table */
let small_parses_are_kept = () => {
  let segs = small_segments(20);
  let parses = () => List.map(segs, ~f=seg => Haz3lcore.MakeTerm.go(seg));
  check(
    bool,
    "the same parses again",
    true,
    List.for_all2_exn(parses(), parses(), ~f=phys_equal),
  );
  /* ( 0 , _ [ 2 ] ) without the closers: a tile is one piece */
  let has_more = n =>
    Haz3lcore.Segment.has_more_pieces(~than=n, List.hd_exn(segs));
  check(
    list(bool),
    "counts the pieces inside tiles",
    [true, false],
    [has_more(5), has_more(6)],
  );
};

/* Complete semantic parses share the syntax parse under the same
   small/large split. Printing separately retains the exact layout. */
let semantic_parses_share_bound = () => {
  /* Small zippers, with caret moved inside `(...)` so ancestors are non-empty */
  let small_zips =
    List.init(
      20,
      ~f=i => {
        let z =
          Haz3lcore.Parser.to_zipper(
            ~root=Exp,
            "(" ++ Int.to_string(i) ++ ", [2])",
          )
          |> Option.value_exn;
        Option.value(
          Haz3lcore.Zipper.move(Util.Direction.Left, z),
          ~default=z,
        );
      },
    );
  let sem = z => Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
  let first_pass = List.map(small_zips, ~f=sem);
  let second_pass = List.map(small_zips, ~f=sem);
  check(
    bool,
    "20 small semantic parses stay cached",
    true,
    List.for_all2_exn(first_pass, second_pass, ~f=phys_equal),
  );
  check(
    bool,
    "complete semantic parses share source, with layout only in the source parse",
    true,
    List.for_all2_exn(
      small_zips,
      first_pass,
      ~f=(z, r) => {
        let (r', comp) =
          Haz3lcore.MakeTerm.from_zip_for_sem_with_completion(z, ~root=Exp);
        let written = Haz3lcore.MakeTerm.go(comp.source);
        let has_layout = e =>
          Test_Statics_Secondary.has_secondary(Language.Exp.sexp_of_t(e));
        phys_equal(r, r')
        && phys_equal(comp.completed, comp.source)
        && phys_equal(r, Haz3lcore.MakeTerm.for_syntax(comp.source))
        && Language.Equality.syntactic.exp(r'.term, written.term)
        && has_layout(written.term)
        && !has_layout(r'.term);
      },
    ),
  );
  /* Large zippers (>1000 pieces): "(0 + 1 + ... + 399)" has >1500 pieces,
     parsed once via FastParse and varied by replacing the leading token inside
     the parens (non-empty ancestors). */
  let base_zip = {
    let seg =
      Haz3lcore.FastParse.of_text(
        ~root=Exp,
        "("
        ++ String.concat(~sep=" + ", List.init(400, ~f=Int.to_string))
        ++ ")",
      )
      |> Option.value_exn;
    let z = Haz3lcore.Zipper.unzip(~direction=Right, seg);
    Option.value(Haz3lcore.Zipper.move(Util.Direction.Left, z), ~default=z);
  };
  let large_zips =
    List.init(
      9,
      ~f=i => {
        let (l, r) = base_zip.relatives.siblings;
        let tok =
          Haz3lcore.Piece.mk_tile(
            Haz3lcore.Form.classify_label(
              Haz3lcore.Sort.Exp,
              [Int.to_string(i + 1000)],
            ),
            [],
          );
        let l' =
          switch (List.rev(l)) {
          | [_, ...rest_rev] => List.rev([tok, ...rest_rev])
          | [] => [tok]
          };
        {
          ...base_zip,
          relatives: {
            ...base_zip.relatives,
            siblings: (l', r),
          },
        };
      },
    );
  let large_first = List.map(large_zips, ~f=sem);
  /* Check the last 8 before touching the evicted first one */
  check(
    bool,
    "last 8 large semantic parses stay cached",
    true,
    List.for_all2_exn(
      List.tl_exn(large_zips), List.tl_exn(large_first), ~f=(z, r) =>
      phys_equal(sem(z), r)
    ),
  );
  check(
    bool,
    "9th large semantic parse evicts the 1st",
    false,
    phys_equal(sem(List.hd_exn(large_zips)), List.hd_exn(large_first)),
  );
};

/* The parse of a completed program says which of its tiles were unfinished;
   a projector's syntax parsed after it has none of them */
let masks_end_with_parse = () => {
  let seg = Haz3lcore.Parser.to_segment(~root=Exp, "(1)") |> Option.value_exn;
  let mask: Language.IdTagged.IdTag.incomplete_mask = {
    present: [0],
    prefixes: [],
  };
  let masks =
    Haz3lcore.Id.Map.singleton(Haz3lcore.Piece.id(List.hd_exn(seg)), mask);
  let unfinished = (e: Language.Exp.t) =>
    List.length(e.annotation.incomplete);
  check(
    int,
    "in the parse",
    1,
    unfinished(Haz3lcore.MakeTerm.go_impl(~masks, seg).term),
  );
  switch (Haz3lcore.MakeTerm.for_projection(seg)) {
  | Some(Exp(e)) => check(int, "after it", 0, unfinished(e))
  | _ => Alcotest.fail("expected an expression")
  };
};

/* A parse that raises ends as one that returns: the unfinished tiles it was
   told of do not reach a projector's syntax parsed after it */
let masks_end_with_failed_parse = () => {
  let seg = Haz3lcore.Parser.to_segment(~root=Exp, "(1)") |> Option.value_exn;
  let mask: Language.IdTagged.IdTag.incomplete_mask = {
    present: [0],
    prefixes: [],
  };
  let masks =
    Haz3lcore.Id.Map.singleton(Haz3lcore.Piece.id(List.hd_exn(seg)), mask);
  /* No pieces have no skeleton */
  switch (Haz3lcore.MakeTerm.go_impl(~masks, [])) {
  | exception Haz3lcore.Skel.Nonconvex_segment => ()
  | _ => Alcotest.fail("expected the parse to raise")
  };
  switch (Haz3lcore.MakeTerm.for_projection(seg)) {
  | Some(Exp(e)) =>
    check(int, "after it", 0, List.length(e.annotation.incomplete))
  | _ => Alcotest.fail("expected an expression")
  };
};

/* The secondary map of a whole-program parse ends with it: a projector's
   unpadded syntax parsed afterward must not inherit surrounding whitespace
   from the enclosing parse. */
let secondary_ends_with_parse = () => {
  let padded =
    Haz3lcore.Parser.to_segment(~root=Exp, "   1   ") |> Option.value_exn;
  let inner = List.filter(padded, ~f=p => !Haz3lcore.Piece.is_secondary(p));
  let sec_counts = (e: Language.Exp.t) => {
    let (before, after) = e.annotation.secondary;
    (List.length(before), List.length(after));
  };
  check(
    pair(int, int),
    "in the parse",
    (3, 3),
    sec_counts(Haz3lcore.MakeTerm.go_impl(padded).term),
  );
  switch (Haz3lcore.MakeTerm.for_projection(inner)) {
  | Some(Exp(e)) =>
    check(pair(int, int), "after it", (0, 0), sec_counts(e))
  | _ => Alcotest.fail("expected an expression")
  };
};

/* A `|`…`=>` tile asked for at Mod: Rule has rows only at Rul and
   Drv(Exp), so classify_label stamps (Compound(Rule), Sort.Any). */
let rule_at_mod = () =>
  Haz3lcore.Piece.mk_tile(
    Haz3lcore.Form.classify_label(Haz3lcore.Sort.Mod, ["|", "=>"]),
    [[Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)]],
  );

/* That rule tile flanked by operands, as a case's Rul child is. */
let rule_seg = () => [
  Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex),
  rule_at_mod(),
  Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex),
];

let tile_at = (sort: Haz3lcore.Sort.t, label: list(string), kids) =>
  Haz3lcore.Piece.mk_tile(Haz3lcore.Form.classify_label(sort, label), kids);
let hole_seg = () => [Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)];
/* Brackets of a form with one kid at its own sort, molded at [sort] around a
   hole: put where another sort is expected, the kid parses at [sort] and so
   reaches MakeTerm's cross-sort kid arm */
let bracket_at = (form: Haz3lcore.Form.family, sort: Haz3lcore.Sort.t) =>
  Haz3lcore.Piece.mk_tile((Compound(form), sort), [hole_seg()]);
let mod_cls =
  testable(
    Fmt.using(Language.Mod.show_cls, Fmt.string),
    Language.Mod.equal_cls,
  );
let sig_cls =
  testable(
    Fmt.using(Language.Sig.show_cls, Fmt.string),
    Language.Sig.equal_cls,
  );
let any_sort_tag = (a: Language.Any.t): string =>
  switch (a) {
  | Exp(_) => "Exp"
  | Pat(_) => "Pat"
  | Typ(_) => "Typ"
  | TPat(_) => "TPat"
  | Rul(_) => "Rul"
  | Drv(_) => "Drv"
  | Mod(_) => "Mod"
  | Sig(_) => "Sig"
  | Hyp(_) => "Hyp"
  | MPat(_) => "MPat"
  | Label(_) => "Label"
  | Any(_) => "Any"
  };
let concrete_sorts: list((Haz3lcore.Sort.t, string)) = [
  (Exp, "Exp"),
  (Pat, "Pat"),
  (Typ, "Typ"),
  (TPat, "TPat"),
  (Rul, "Rul"),
  (Drv(Exp), "Drv"),
  (Mod, "Mod"),
  (Sig, "Sig"),
  (MPat, "MPat"),
  (Hyp, "Hyp"),
  (Label, "Label"),
];

/* Parse [seg] at Exp, checking that two parses agree */
let parse_seg = (seg: Haz3lcore.Segment.t): Language.Exp.t => {
  check(list(string), "parse faults", [], parse_faults(seg));
  Haz3lcore.MakeTerm.go_impl(seg).term;
};

/* [bracket] as a let's pattern: `let bracket = ? in ?` */
let in_let_pat = bracket =>
  parse_seg([
    tile_at(Exp, ["let", "=", "in"], [[bracket], hole_seg()]),
    ...hole_seg(),
  ]);

/* [bracket] as a type alias's definition: `type ? = bracket in ?` */
let in_alias_def = bracket =>
  parse_seg([
    tile_at(Exp, ["type", "=", "in"], [hole_seg(), [bracket]]),
    ...hole_seg(),
  ]);

/* Removing the t releases the equals sign. The remaining in still owns it. */
let copy_across_caret = () => {
  open Haz3lcore;
  let move = (dir, n) =>
    List.init(n, ~f=_ => Action.Move(Local(dir, ByChar)));
  let z =
    EditorWork.perform(
      EditorWork.zipper_of("let x = 1 in x"),
      move(Left, 11) @ [Destruct(Local(Left, ByChar)), ...move(Right, 5)],
    );
  let complete = z =>
    CanonicalCompletion.for_make_term(Zipper.zip(z)).completed_seg;
  let (l, r) = z.relatives.siblings;
  check(string, "left", "le x =", Test_RoundtripFuzz.print_g(l));
  check(string, "right", " 1 in x", Test_RoundtripFuzz.print_g(r));
  let expected = complete(z);
  check(
    string,
    "owner took back =",
    "let x = 1 in x",
    Test_RoundtripFuzz.print_g(expected),
  );
  let check_copy = (name, z) =>
    check(
      EditingPrelude.segment,
      name,
      expected,
      complete(EditorWork.fresh_copy(z)),
    );
  check_copy("caret after =", z);
  check_copy(
    "selected =",
    EditorWork.perform(z, [Select(Resize(Local(Left, ByChar)))]),
  );
};

let tests =
  Fresh.(
    "MakeTerm",
    Exp.[
      test_case(
        "A copy of a program that lost its `let` is read as the original",
        `Quick,
        () => {
          open Haz3lcore;
          let step = (action, z) => Test_RoundtripFuzz.apply(z, action);
          let read = z => MakeTerm.from_zip_for_sem(z, ~root=Exp).term;
          let z =
            EditorWork.zipper_of("let x = 1 in x")
            |> step(Move(Start))
            |> Fn.apply_n_times(~n=4, step(Destruct(Local(Right, ByChar))));
          /* The caret in turn before, between and after the `=` and `in`. */
          ignore(
            List.fold(
              List.range(0, 10),
              ~init=z,
              ~f=(z, i) => {
                check(
                  Alcotest.bool,
                  Printf.sprintf("%d steps from the start", i),
                  true,
                  Language.Exp.fast_equal(
                    read(z),
                    read(EditorWork.fresh_copy(z)),
                  ),
                );
                step(Move(Local(Right, ByChar)), z);
              },
            ),
          );
        },
      ),
      test_case(
        "A fresh copy keeps the owner across the caret",
        `Quick,
        copy_across_caret,
      ),
      test_case(
        "Two inner offsets in 123 hash differently",
        `Quick,
        () => {
          open Haz3lcore;
          let move = z =>
            Test_RoundtripFuzz.apply(z, Move(Local(Left, ByChar)));
          let before = move(EditorWork.zipper_of("123"));
          let after = move(before);
          let moved = {
            ...before,
            caret: after.caret,
          };
          check(
            Alcotest.bool,
            "only the caret moved",
            true,
            Poly.equal(moved, after),
          );
          let hash = MakeTerm.zipper_hash;
          check(
            Alcotest.bool,
            "hash sees the move",
            false,
            hash(before) == hash(after),
          );
        },
      ),
      test_case(
        "An unknown operator starts an expression item",
        `Quick,
        () => {
          exp_check(
            parse_exp("{ ? === type e = ?; 1 }"),
            "{ === type e = ?; 1 }",
          );
          exp_check(
            parse_exp("1 : { let x; ? === let y }"),
            "1 : { let x; === let y }",
          );
          exp_check(parse_exp("{ ? === 1 }"), "{ === 1 }");
          exp_check(parse_exp("1 : { ? === 1 }"), "1 : { === 1 }");
          exp_check(parse_exp("{ ? + 1 }"), "{ + 1 }");
          exp_check(parse_exp("1 : { ? + 1 }"), "1 : { + 1 }");
        },
      ),
      /* The fuzz's few quick cases rarely leave a hole inside a child: these
         do, a signature closed late and operators missing inside a list and a
         definition. */
      test_case(
        "Completion leaves every hole in place",
        `Quick,
        () => {
          open Haz3lcore;
          let check_completed = (name, z) => {
            let (_, seg) =
              Test_RoundtripFuzz.complete(
                Zipper.unselect_and_zip(~erase_buffer=true, z),
              );
            Alcotest.(
              check(list(string), name, [], completion_faults(seg))
            );
          };
          let source = "let t : { let a : (b=Int); type T = (c=Int) } = ? in t";
          let (_, z) =
            Test_RoundtripFuzz.edit_program(source, ~left=9, [Insert("}")]);
          check_completed(source, z);
          List.iter(
            ["[f ^^probe(1 + 2), ", "let y = f ^^probe(1 + 2) in let "],
            ~f=text => {
              /* after every key */
              let _: Zipper.t =
                String.fold(
                  text,
                  ~init=Zipper.init(),
                  ~f=(z, c) => {
                    let z =
                      Test_RoundtripFuzz.apply(
                        z,
                        Insert(String.make(1, c)),
                      );
                    check_completed(text, z);
                    z;
                  },
                );
              ();
            },
          );
        },
      ),
      test_case("A search of all levels misses no tile", `Quick, () =>
        List.iter(Array.to_list(programs), ~f=text =>
          switch (Haz3lcore.Parser.to_segment(~root=Exp, text)) {
          | Some(seg) =>
            Alcotest.(check(list(string), text, [], tiles_missed(seg)))
          | None => Alcotest.fail("Failed to parse: " ++ text)
          }
        )
      ),
      test_case("Integer Literal", `Quick, () => exp_check(int(0), "0")),
      /* Text over 100 characters is parsed in pieces split at whitespace; a
         split must not separate a type's `...` from its operand. */
      test_case("A long ascription parses as a short one does", `Quick, () =>
        List.iter(
          ~f=
            n => {
              let text = String.make(n, 'y') ++ " : (a=Int) ... B";
              exp_check(parens(parse_exp(text)), "(" ++ text ++ ")");
            },
          /* Either side of the 100-character cut at each blank. */
          QuickAndSlow.is_quick_run
            ? [84, 85, 88, 89, 96, 97, 98, 99] : List.range(80, 101),
        )
      ),
      /* Test_ParserPieces finds wrong splits, but not that text is split too
         late or not at all, which is only slow. The bar is the split. */
      test_case("Where long text is split", `Quick, () =>
        List.iter(
          ~f=
            text => {
              let print =
                Haz3lcore.Printer.of_segment(
                  ~holes="",
                  ~concave_holes="",
                  ~refractors=[],
                );
              let typed =
                String.substr_replace_all(text, ~pattern="|", ~with_="");
              let z =
                Option.value_exn(
                  Haz3lcore.Parser.to_zipper(~root=Exp, typed),
                );
              check(
                Alcotest.string,
                text,
                text,
                switch (Haz3lcore.Parser.split_settled(~root=Exp, z)) {
                | None => print(Haz3lcore.Zipper.unselect_and_zip(z))
                | Some((settled, z)) =>
                  print(settled)
                  ++ "|"
                  ++ print(Haz3lcore.Zipper.unselect_and_zip(z))
                },
              );
            },
          [
            /* after a tile that expects an operand */
            "let a = 1 in| ",
            "let a = 1 in #( comment )#| ",
            "a + |^^fold(b) ",
            "^^fold(a) |^^fold(b) ",
            "a : ^^fold(b) ^^fold(c) ",
            /* before the last operand */
            "f (1) |f (1) ",
            "a; |1 ",
            "a; |b c ",
            /* but not before a name that an `=` can still follow, if only at
               the start of a text would that make it a label */
            "a; ",
            "a; b ",
            "a |b c ",
            "a; |b + c ",
            "a, |b ",
            /* not inside what is not complete, */
            "a;| (b; c; ",
            "a;| let b = c; ",
            /* nor where a type can follow */
            "a : b c ",
            "a; |b : (c) ... d ",
          ],
        )
      ),
      test_case("Float literal", `Quick, () =>
        exp_check(float(2.000000), "2.000000")
      ),
      test_case("Empty Hole", `Quick, () => exp_check(empty_hole(), "?")),
      /* A token no sort reads ends no run: the items around it keep an
       * expression's sorts, and `;` inside parens stays a sequence. */
      test_case(
        "Unknown token starts a module item: applied to a type", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_exp(int(1)),
            Mod.mod_exp(parse_exp({|^w^ @< (^_^) >|})),
            Mod.mod_exp(int(2)),
          ]),
          {|{ 1; ^w^ @< (^_^) >; 2 }|},
        )
      ),
      test_case(
        "A hole split off a module item stands alone",
        `Quick,
        () => {
          exp_check(parse_exp("{ module B = w; ? }"), "{ module B = w ? }");
          exp_check(parse_exp("{ let x = 1; ^w^ }"), "{ let x = 1 ^w^ }");
        },
      ),
      test_case("An unknown operator stays in one expression item", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp("x === y"))]),
          "{ x === y }",
        )
      ),
      test_case("Parenthesized sequence as a module item", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|(9; 8)|}))]),
          {|{ (9; 8) }|},
        )
      ),
      /* An expression item reads as it does anywhere else: what follows its
       * first tile is remolded at the sort that tile leads into, so a binder
       * is a pattern. */
      test_case("Module item: function over a pair", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_exp(parse_exp({|fun (x, y) -> x + y|})),
            Mod.mod_exp(int(3)),
          ]),
          {|{ fun (x, y) -> x + y; 3 }|},
        )
      ),
      test_case("Module item: function with a typed binder", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_exp(parse_exp({|fun x : Int -> x|})),
            Mod.mod_exp(int(3)),
          ]),
          {|{ fun x : Int -> x; 3 }|},
        )
      ),
      /* A missing type is a hole, and `-` after it subtracts, as `+` adds. */
      test_case("Subtraction after a missing type", `Quick, () =>
        exp_check(parse_exp("1 : ? - 2"), "1 : - 2")
      ),
      /* An operator none of whose molds fits, for want of an operand before
       * it, is still the one it is after a written hole. */
      test_case("Operator after a missing type or pattern", `Quick, () =>
        List.iter(
          ~f=((bare, written)) => exp_check(parse_exp(written), bare),
          [
            ("1 : .a", "1 : ?.a"),
            ("1 : ..a", "1 : ?..a"),
            ("fun (=a) -> 1", "fun (?=a) -> 1"),
          ],
        )
      ),
      /* A form keeps the sorts it has on its own where it was molded as
       * something else while being typed: in the pattern of an unfinished
       * `fun`, or as an item of a signature. */
      test_case(
        "A form in an odd place reads as on its own",
        `Quick,
        () => {
          open Haz3lcore;
          let read = text =>
            Option.value_exn(Parser.to_segment(text, ~root=Exp));
          let rec holds = (form: Piece.t, seg: Segment.t): bool =>
            List.exists(seg, ~f=(p: Piece.t) =>
              EditingPrelude.equal_piece(form, p)
              || (
                switch (p) {
                | Tile(t) => List.exists(t.children, ~f=holds(form))
                | Grout(_)
                | Secondary(_)
                | Projector(_) => false
                }
              )
            );
          List.iter(
            ~f=
              ((form, text)) =>
                Alcotest.(check(bool))(
                  form ++ " in " ++ text,
                  true,
                  holds(List.hd_exn(read(form)), read(text)),
                ),
            [
              ("case x | y => z end", "fun case x | y => z end"),
              ("(9; 8)", "1 : { (9; 8) }"),
            ],
          );
        },
      ),
      /* What follows a delimiter no rule reads fits its right side: `(x)`
       * after `->` is an operand, with no hole before it. */
      test_case(
        "Parens after a stray arrow in a case",
        `Quick,
        () => {
          let text = "case 1 -> (x) end";
          let seg =
            Option.value_exn(Haz3lcore.Parser.to_segment(text, ~root=Exp));
          Alcotest.(check(string))(
            "no hole",
            text,
            Haz3lcore.Printer.of_segment(~holes="?", ~refractors=[], seg),
          );
        },
      ),
      test_case("Free Variable", `Quick, () => exp_check(var("x"), "x")),
      test_case("Variable with prime", `Quick, () =>
        exp_check(var("x'"), "x'")
      ),
      test_case("Variable with double prime", `Quick, () =>
        exp_check(var("x''"), "x''")
      ),
      test_case("Constructor with prime", `Quick, () =>
        exp_check(constructor("Some'", None), "Some'")
      ),
      test_case("Type alias with prime", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("T'"),
            Typ.int(),
            let_(Pat.asc(Pat.var("x"), Typ.var("T'")), int(3), var("x")),
          ),
          "type T' = Int in
let x : T' = 3 in
x",
        )
      ),
      test_case("Parenthesized Expression", `Quick, () =>
        exp_check(parens(int(0)), "(0)")
      ),
      /* An unknown token's item is an expression, so a `:` after it is an
       * ascription. */
      test_case("Unknown token starts a module item: ascribed", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|^w^:(^_^)|}))]),
          {|{ ^w^:(^_^) }|},
        )
      ),
      test_case("Floating operation", `Quick, () =>
        exp_check(bin_op(Float(Plus), float(1.0), float(2.0)), "1. +. 2.")
      ),
      test_case("Let Expression", `Quick, () =>
        exp_check(let_(Pat.var("x"), int(1), var("x")), "let x = 1 in x")
      ),
      test_case(
        "A missing operator stays inside the function body in a module",
        `Quick,
        () =>
        check(
          Alcotest.list(Alcotest.string),
          "no free variables",
          [],
          Language.Exp.free_vars(parse_exp("{let x=fun a -> 1 a}")),
        )
      ),
      /* `case`'s `| =>` molds as an expression's inside `{ }`. */
      test_case("Case as a module item", `Quick, () =>
        exp_check(
          module_([Mod.mod_exp(parse_exp({|case _ | _ => 1 end|}))]),
          {|{ case _ | _ => 1 end }|},
        )
      ),
      test_case("Function Application", `Quick, () =>
        exp_check(ap(Forward, var("f"), var("x")), "f(x)")
      ),
      test_case("Named Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.var("f"),
            fn(Pat.var("x"), var("x"), None, None), // It seems as though the function naming happens during elaboration and not during parsing
            int(1),
          ),
          "let f = fun x -> x in 1",
        )
      ),
      test_case("Incomplete Function Definition", `Quick, () =>
        exp_check(
          let_(
            Pat.empty_hole(),
            fn(Pat.var("x"), empty_hole(), None, None),
            empty_hole(),
          ),
          "let    = fun x ->   in  ",
        )
      ),
      test_case("Constructor", `Quick, () =>
        exp_check(constructor("A", None), "A")
      ),
      test_case("Type Alias", `Quick, () =>
        exp_check(
          ty_alias(TPat.var("x"), Typ.int(), int(1)),
          "type x = Int in 1",
        )
      ),
      test_case(
        "Duplicate constructors in type alias don't become bad entries",
        `Quick,
        ()
        // turning them into bad entries led to this regression
        // https://github.com/hazelgrove/hazel/issues/1458
        =>
          exp_check(
            ty_alias(
              TPat.var("A2"),
              Typ.(
                sum([
                  Variant(
                    "A",
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                  Variant(
                    "A",
                    Language.ConstructorMap.mk_variant_ann(
                      ~ids=[Util.Id.mk()],
                      (),
                    ),
                    None,
                  ),
                ])
              ),
              empty_hole(),
            ),
            "type A2 = A + A in ?",
          )
        ),
      test_case("Singleton Labeled Tuple ascription in let", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var("x"),
              Typ.(parens(prod_entries([labeled("l", string())]))),
            ),
            parens(string("a")),
            var("x"),
          ),
          "let x : (l=String) = (\"a\") in x",
        )
      ),
      test_case("Assigning labeled tuple to variable", `Quick, () =>
        exp_check(
          let_(
            Pat.var("x"),
            parens(tuple_entries([labeled("l", int(32))])),
            let_(
              Pat.(
                asc(
                  var("y"),
                  Typ.(parens(prod_entries([labeled("l", int())]))),
                )
              ),
              var("x"),
              var("y"),
            ),
          ),
          "let x = (l=32) in
             let y : (l=Int) = x in y",
        )
      ),
      test_case("Multiple labels tuple", `Quick, () =>
        exp_check(
          parens(
            tuple_entries([
              labeled("l", int(32)),
              labeled("l2", string("")),
            ]),
          ),
          {|(l=32, l2="")|},
        )
      ),
      test_case("Multiple labels in let tuple", `Quick, () =>
        exp_check(
          let_(
            Pat.(
              asc(
                var("x"),
                Typ.(
                  parens(
                    prod_entries([
                      labeled("l", int()),
                      labeled("l2", string()),
                    ]),
                  )
                ),
              )
            ),
            parens(
              tuple_entries([
                labeled("l", int(32)),
                labeled("l2", string("")),
              ]),
            ),
            var("x"),
          ),
          {|let x : (l=Int, l2=String) = (l=32, l2="") in x|},
        )
      ),
      test_case("Unparenthesized labeled tuple element in list", `Quick, () => {
        exp_check(
          list_lit(
            ~ty=Language.Typ.unsettled,
            [tuple_entries([labeled("l", int(32))]), int(1)],
          ),
          {|[l=32, 1]|},
        )
      }),
      test_case("Malformed label in singleton tuple", `Quick, () =>
        exp_check(
          parens(tuple_entries([labeled'(Label.invalid("1"), int(3))])),
          "(1=3)",
        )
      ),
      test_case("Quoted label in tuple", `Quick, () =>
        exp_check(tuple_entries([labeled("a", int(3))]), "(`a`=3)")
      ),
      test_case("Quoted label in projection", `Quick, () =>
        exp_check(dot(empty_hole(), Label.label("a")), "?.`a`")
      ),
      test_case(
        "Quoted label with non-alpha characters",
        `Quick,
        () => {
          exp_check(dot(empty_hole(), Label.label("a-b_c")), "?.`a-b_c`");
          exp_check(
            tuple_entries([labeled(" ", int(1)), labeled("", int(2))]),
            "(` `=1, ``=2)",
          );
          exp_check(
            tuple_entries([labeled("multi word label", int(1))]),
            "(`multi word label`=1)",
          );
        },
      ),
      test_case(
        "Tuple extension and function application precedence", `Quick, () =>
        exp_check(
          tuple_extension(
            tuple([]),
            ap(
              Forward,
              var("from_lvs"),
              list_lit(~ty=Language.Typ.unsettled, []),
            ),
          ),
          {|() ... from_lvs([])|},
        )
      ),
      test_case("Quoted label in pattern", `Quick, () =>
        exp_check(
          fn(
            Pat.(tuple_entries([labeled("a", empty_hole())])),
            empty_hole(),
            None,
            None,
          ),
          {|fun (`a`=?) -> ?|},
        )
      ),
      test_case("Quoted label in type", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("t"),
            Typ.(prod_entries([labeled("a", Typ.int())])),
            empty_hole(),
          ),
          {|type t = (`a`=Int) in ?|},
        )
      ),
      test_case("Dot projection with Quoted label", `Quick, () =>
        exp_check(dot(empty_hole(), Label.label("a")), "? . `a`")
      ),
      test_case("Scientific notation floating point", `Quick, () =>
        exp_check(float(1.2e30), "1.2e30")
      ),
      test_case("Scientific notation with negative exponent", `Quick, () =>
        exp_check(float(1e-5), "1e-5")
      ),
      test_case(
        "Scientific notation with fraction and negative exponent", `Quick, () =>
        exp_check(float(2.5e-10), "2.5E-10")
      ),
      test_case("Negative exponent literal as subtraction operand", `Quick, () =>
        exp_check(
          bin_op(Float(Minus), float(1e-5), float(2.)),
          "1e-5 -. 2.",
        )
      ),
      test_case("Exponent-like variable minus int is subtraction", `Quick, () =>
        exp_check(bin_op(Int(Minus), var("_1e"), int(1)), "_1e-1")
      ),
      test_case("Name after unfinished exponent is subtraction", `Quick, () =>
        exp_check(bin_op(Int(Minus), invalid("1e"), var("x")), "1e-x")
      ),
      test_case("Letter after negative exponent is subtraction", `Quick, () =>
        exp_check(
          bin_op(Int(Minus), invalid("1e"), invalid("5a")),
          "1e-5a",
        )
      ),
      test_case("Parens after unfinished exponent are subtracted", `Quick, () =>
        exp_check(
          bin_op(Int(Minus), invalid("1e"), parens(var("x"))),
          "1e-(x)",
        )
      ),
      test_case("group_by_label flips variable to label sort", `Quick, () => {
        exp_check(
          ap(
            Forward,
            var("group_by_label"),
            tuple([
              label_lit("l"),
              list_lit(~ty=Language.Typ.unsettled, []),
            ]),
          ),
          {|group_by_label(`l`,  [])|},
        )
      }),
      test_case("Livelit name parsing", `Quick, () =>
        exp_check(livelit_name("slider"), "^slider")
      ),
      test_case("Livelit ap parsing", `Quick, () =>
        exp_check(
          ap(Forward, livelit_name("slider"), int(50)),
          "^slider(50)",
        )
      ),
      test_case("Product extension in ascription", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(
              prod_extension(
                prod_entries([labeled("a", int()), Unlabeled(string())]),
                prod_entries([labeled("b", int()), labeled("c", float())]),
              )
            ),
          ),
          "? : (a=Int, String) ... (b=Int, c=Float)",
        )
      ),
      test_case("Singleton unlabeled tuple", `Quick, () =>
        exp_check(
          tuple_entries([labeled'(Label.explicit_non_label(), int(1))]),
          "(_ = 1)",
        )
      ),
      test_case("Multiple unlabeled tuple entries", `Quick, () =>
        exp_check(
          tuple_entries([
            labeled'(Label.explicit_non_label(), int(1)),
            labeled'(Label.explicit_non_label(), int(2)),
            labeled'(Label.explicit_non_label(), int(3)),
          ]),
          "(_ = 1, _ = 2, _ = 3)",
        )
      ),
      test_case("Explicit unlabeled in type", `Quick, () =>
        exp_check(
          asc(
            empty_hole(),
            Typ.(
              prod_entries([labeled'(Label.explicit_non_label(), int())])
            ),
          ),
          "? : (_=Int)",
        )
      ),
      test_case("Explicit unlabeled in pattern", `Quick, () =>
        exp_check(
          let_(
            Pat.(
              tuple_entries([
                labeled'(Label.explicit_non_label(), var("x")),
              ])
            ),
            tuple_entries([labeled'(Label.explicit_non_label(), int(1))]),
            var("x"),
          ),
          {|let (_=x) = (_=1) in x|},
        )
      ),
      /* Module parsing tests */
      test_case("Empty module", `Quick, () =>
        exp_check(module_([]), {|{}|})
      ),
      test_case("Module with single let binding", `Quick, () =>
        exp_check(
          module_([Mod.mod_let(Pat.var("x"), int(1))]),
          {|{ let x = 1 }|},
        )
      ),
      /* The right side of a `.` is a label, not an expression. */
      test_case("Module with a projection as its last member", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(Pat.var("x"), int(1)),
            Mod.mod_exp(dot(var("x"), Label.label("a"))),
          ]),
          {|{ let x = 1; x.a }|},
        )
      ),
      /* The left side of a labeled entry's `=` is a label, not an expression. */
      test_case(
        "Module with a lone labeled entry as a member",
        `Quick,
        () => {
          exp_check(
            module_([
              Mod.mod_exp(
                tuple_entries([labeled'(Label.label("a"), int(1))]),
              ),
            ]),
            {|{ a = 1 }|},
          );
          exp_check(
            module_([
              Mod.mod_let(Pat.var("x"), int(1)),
              Mod.mod_exp(
                tuple_entries([labeled'(Label.label("a"), int(2))]),
              ),
            ]),
            {|{ let x = 1; a = 2 }|},
          );
        },
      ),
      test_case("Module with multiple bindings", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(Pat.var("x"), int(1)),
            Mod.mod_let(Pat.var("y"), int(2)),
          ]),
          {|{ let x = 1; let y = 2 }|},
        )
      ),
      test_case("Module with type alias", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_type(TPat.var("T"), Typ.int()),
            Mod.mod_let(Pat.var("x"), int(1)),
          ]),
          {|{ type T = Int; let x = 1 }|},
        )
      ),
      test_case("Module dot access", `Quick, () =>
        exp_check(
          dot(
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            Label.label("x"),
          ),
          {|{ let x = 1 }.x|},
        )
      ),
      test_case("Nested module", `Quick, () =>
        exp_check(
          module_([
            Mod.mod_let(
              Pat.var("m"),
              module_([Mod.mod_let(Pat.var("y"), int(1))]),
            ),
          ]),
          {|{ let m = { let y = 1 } }|},
        )
      ),
      test_case(
        "Signature with a module",
        `Quick,
        () => {
          let sig_typ = items => Language.Typ.fresh(Sig(Open(items)));
          exp_check(
            asc(
              int(1),
              sig_typ([
                Sig.sig_module(
                  MPat.asc(
                    MPat.var("M"),
                    sig_typ([
                      Sig.sig_let(Pat.asc(Pat.var("x"), Typ.int())),
                    ]),
                  ),
                ),
                Sig.sig_module(MPat.var("n")),
              ]),
            ),
            {|1 : { module M : { let x : Int }; module n }|},
          );
        },
      ),
      /* Note: M.x parses as Dot(Constructor("M"), Label("x")) because
         MakeTerm produces Constructor for capitalized names in expression
         position. The capitalized-to-Var fallback happens during statics. */
      test_case("Module keyword", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var("M"),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            dot(constructor("M", None), Label.label("x")),
          ),
          {|module M = { let x = 1 } in M.x|},
        )
      ),
      test_case("Module keyword lowercase", `Quick, () =>
        exp_check(
          module_exp(
            MPat.var("m"),
            module_([Mod.mod_let(Pat.var("x"), int(1))]),
            dot(var("m"), Label.label("x")),
          ),
          {|module m = { let x = 1 } in m.x|},
        )
      ),
      test_case("Module with bare expression", `Quick, () =>
        exp_check(module_([Mod.mod_exp(int(42))]), {|{ 42 }|})
      ),
      /* Multi-binder typfun: bare comma-separated and parenthesized
         binder lists both parse to a single `TypFun(TPat.Tuple([…]),
         …)`. A single parenthesized binder collapses to the bare
         tpat. */
      test_case("typfun with bare multi-binder", `Quick, () =>
        exp_check(
          typ_fun(
            TPat.tuple([TPat.var("a"), TPat.var("b")]),
            empty_hole(),
            None,
          ),
          {|typfun a, b -> ?|},
        )
      ),
      test_case("typfun with parenthesized multi-binder", `Quick, ()
        /* The parens around the binder list are preserved in the AST
           as a `Parens` wrapper around the `Tuple`, so the
           structured-editor display can round-trip them. Semantics
           (`TPat.binders_of`, `Typ.subst`, reduction) look through
           `Parens`. */
        =>
          exp_check(
            typ_fun(
              TPat.parens(TPat.tuple([TPat.var("a"), TPat.var("b")])),
              empty_hole(),
              None,
            ),
            {|typfun (a, b) -> ?|},
          )
        ),
      test_case("typfun with parenthesized single-binder", `Quick, () =>
        exp_check(
          typ_fun(TPat.parens(TPat.var("a")), empty_hole(), None),
          {|typfun (a) -> ?|},
        )
      ),
      /* Type-level type function `abs a -> body` (TypAbs), the
         prefix-binder spelling of `type T(a) = body`. */
      test_case("abs (type-level) single-binder", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("Id"),
            Typ.typ_abs(TPat.var("a"), Typ.var("a")),
            empty_hole(),
          ),
          {|type Id = abs a -> a in ?|},
        )
      ),
      test_case("abs (type-level) with multi-binder", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("Pair"),
            Typ.typ_abs(
              TPat.tuple([TPat.var("a"), TPat.var("b")]),
              Typ.prod([Typ.var("a"), Typ.var("b")]),
            ),
            empty_hole(),
          ),
          {|type Pair = abs a, b -> (a, b) in ?|},
        )
      ),
      /* Regression: the semantic term was keyed on the whole zipper, caret
       * included, so Tutorial mode, which restitches its program on every
       * calculate, reparsed it on every caret move. */
      test_case("Semantic term survives a caret move", `Quick, () =>
        switch (Haz3lcore.Parser.to_zipper(~root=Exp, "let x = 1 in x + 2")) {
        | None => Alcotest.fail("failed to parse")
        | Some(z) =>
          let moved =
            switch (Haz3lcore.Zipper.move(Util.Direction.Left, z)) {
            | Some(z) => z
            | None =>
              Option.value_exn(
                Haz3lcore.Zipper.move(Util.Direction.Right, z),
              )
            };
          check(
            Alcotest.bool,
            "the caret moved",
            false,
            Haz3lcore.Zipper.equal(moved, z),
          );
          check(
            Alcotest.bool,
            "the moved zipper reuses the term",
            true,
            phys_equal(
              Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp),
              Haz3lcore.MakeTerm.from_zip_for_sem(moved, ~root=Exp),
            ),
          );
        }
      ),
      /* Regression: parenthesizing a grout-rooted segment classifies the
       * paren tile at Sort.Any, which used to derive an op(Any, []) mold
       * (one child, empty in_) — List.nth raised in Segment.remold_tile
       * and MakeTerm's tile kids. */
      test_case(
        "Parenthesize grout-rooted segment",
        `Quick,
        () => {
          let seg = [Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)];
          let wrapped = [Haz3lcore.Segment.parenthesize(seg)];
          let _ = Haz3lcore.Segment.remold(wrapped, Haz3lcore.Sort.Exp);
          let _ = Haz3lcore.MakeTerm.go(wrapped);
          ();
        },
      ),
      /* The converse of the two tests around it: the memo key must not be so
       * coarse that an edit, or a different ~root, returns a stale term. */
      test_case("Semantic term follows the source", `Quick, () =>
        switch (
          Haz3lcore.Parser.to_zipper(~root=Exp, "let x = 1 in x + 2"),
          Haz3lcore.Parser.to_zipper(~root=Exp, "let x = 1 in x + 3"),
        ) {
        | (Some(z), Some(edited)) =>
          check(
            Alcotest.bool,
            "an edited source gives a different term",
            false,
            phys_equal(
              Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp),
              Haz3lcore.MakeTerm.from_zip_for_sem(edited, ~root=Exp),
            ),
          );
          check(
            exp_typ,
            "a different root still returns an equal term",
            Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp).term,
            Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Any).term,
          );
        | _ => Alcotest.fail("failed to parse")
        }
      ),
      /* Regression: the memo was keyed on the zipper alone, so it cached
       * a partial application and every call reran completion and
       * MakeTerm (Tutorial stitches the program on every calculate). */
      test_case("Semantic term memoized per zipper", `Quick, () =>
        switch (Haz3lcore.Parser.to_zipper(~root=Exp, "let x = 1 in x + ")) {
        | None => Alcotest.fail("failed to parse")
        | Some(z) =>
          check(
            Alcotest.bool,
            "a repeat call returns the same term",
            true,
            phys_equal(
              Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp),
              Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp),
            ),
          )
        }
      ),
      test_case("Signature with abstract type member", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var("m"),
              Typ.sig_([
                Language.Sig.fresh(SigType(TPat.var("T"), None)),
                Sig.sig_let(Pat.asc(Pat.var("x"), Typ.var("T"))),
              ]),
            ),
            module_([
              Mod.mod_type(TPat.var("T"), Typ.int()),
              Mod.mod_let(Pat.var("x"), int(1)),
            ]),
            var("m"),
          ),
          {|let m : { type T; let x : T } = { type T = Int; let x = 1 } in m|},
        )
      ),
      test_case("Signature with only an abstract type member", `Quick, () =>
        exp_check(
          ty_alias(
            TPat.var("S"),
            Typ.sig_([Language.Sig.fresh(SigType(TPat.var("T"), None))]),
            int(1),
          ),
          {|type S = { type T } in 1|},
        )
      ),
      test_case("A semicolon ends a hidden type declaration", `Quick, () =>
        List.iter(
          [
            (
              "let x : T",
              Sig.sig_let(Pat.asc(Pat.var("x"), Typ.var("T"))),
            ),
            (
              "module N : {}",
              Sig.sig_module(MPat.asc(MPat.var("N"), Typ.sig_([]))),
            ),
            ("type U = T", Sig.sig_type(TPat.var("U"), Typ.var("T"))),
          ],
          ~f=((text, item)) =>
          exp_check(
            module_exp(
              MPat.asc(
                MPat.var("M"),
                Typ.sig_([
                  Language.Sig.fresh(SigType(TPat.var("T"), None)),
                  item,
                ]),
              ),
              module_([]),
              int(0),
            ),
            "module M : { type T; " ++ text ++ " } = {} in 0",
          )
        )
      ),
      test_case(
        "Typing the closing brace preserves members after type T;", `Quick, () =>
        List.iter(
          [
            "1 : { type T; let x : T",
            "1 : { type T; module M : T",
            "1 : { type T; type U = T",
            "{ type T; let x = 1",
            "{ type T; module M = {}",
            "{ type T; type U = T",
          ],
          ~f=text =>
          exp_check(parse_exp(text ++ " }"), text)
        )
      ),
      test_case("A local binding can be a whole module item", `Quick, () =>
        List.iter(
          ["let x = 1 in x", "type T = Int in 1", "module N = {} in N"],
          ~f=text =>
          exp_check(
            module_exp(
              MPat.var("M"),
              module_([
                Mod.mod_exp(parse_exp(text)),
                Mod.mod_exp(int(2)),
              ]),
              int(2),
            ),
            "module M = { " ++ text ++ "; 2 } in 2",
          )
        )
      ),
      test_case("A local binding after a type still owns its in", `Quick, () =>
        List.iter(
          ["let x = 1 in x", "type T = Int in 1", "module N = {} in N"],
          ~f=text =>
          exp_check(
            module_([
              Mod.mod_type(TPat.var("T"), Typ.int()),
              Mod.mod_exp(parse_exp(text)),
              Mod.mod_exp(int(2)),
            ]),
            "{ type T = Int\n" ++ text ++ "; 2 }",
          )
        )
      ),
      test_case("Signature with module item", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(
              Pat.var("m"),
              Typ.sig_([
                Sig.sig_module(
                  MPat.asc(
                    MPat.var("Inner"),
                    Typ.sig_([
                      Sig.sig_let(Pat.asc(Pat.var("x"), Typ.int())),
                    ]),
                  ),
                ),
              ]),
            ),
            module_([
              Mod.module_mod(
                MPat.var("Inner"),
                module_([Mod.mod_let(Pat.var("x"), int(1))]),
              ),
            ]),
            var("m"),
          ),
          {|let m : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in m|},
        )
      ),
      test_case(
        "Signature of only a hole keeps the hole as an item", `Quick, () =>
        exp_check(
          let_(
            Pat.asc(Pat.var("m"), Typ.sig_([Sig.empty_hole()])),
            empty_hole(),
            var("m"),
          ),
          {|let m : { ? } = ? in m|},
        )
      ),
      test_case(
        "map_term reaches a nested signature's items",
        `Quick,
        () => {
          let int_to_bool = (continue, t: Language.Typ.t): Language.Typ.t =>
            switch (Language.Typ.written_term(t)) {
            | Atom(Int) =>
              Language.Grammar.typ({
                ...Language.Grammar.written(t),
                term: Atom(Bool),
              })
            | _ => continue(t)
            };
          check(
            exp_typ,
            "Inner's `let x : Int` is retyped",
            parse_exp(
              {|let m : { module Inner : { let x : Bool } } = { module Inner = { let x = 1 } } in m|},
            ),
            Language.Exp.map_term(
              ~f_typ=int_to_bool,
              parse_exp(
                {|let m : { module Inner : { let x : Int } } = { module Inner = { let x = 1 } } in m|},
              ),
            ),
          );
        },
      ),
      test_case(
        "Tuple labels and equals signs are visited throughout a signature",
        `Quick,
        () => {
          let tuple_type = () =>
            Typ.prod_entries([Typ.labeled("a", Typ.int())]);
          /* A misplaced type can also be under a nested type pattern. */
          let binder = TPat.parens(TPat.multi_hole([Typ(tuple_type())]));
          let item = Sig.sig_type(binder, tuple_type());
          let labels = ref(0);
          let equals = ref(0);
          let _ =
            Language.Typ.map_term(
              ~f_label=
                (go, l) => {
                  incr(labels);
                  go(l);
                },
              ~f_eq=
                eq => {
                  incr(equals);
                  eq;
                },
              Typ.sig_([item]),
            );
          check(
            Alcotest.(pair(int, int)),
            "label and = of each entry",
            (2, 2),
            (labels^, equals^),
          );
        },
      ),
      test_case(
        "A parse repeats itself, and reuses the right skeletons",
        `Quick,
        programs_parse_right,
      ),
      /* A bracket whose kid has another sort keeps its tile, with the
         kid in a cross-sort hole: hole() would drop the tile and strand
         its shard mask */
      test_case("Cross-sort kid: expression list", `Quick, () =>
        switch (parse_seg([bracket_at(ListLit, Pat)]).term) {
        | ListLit(([{ term: MultiHole([Pat(_)]), _ }], _)) => ()
        | _ => Alcotest.fail("expected a list of a cross-sort hole")
        }
      ),
      test_case("Cross-sort kid: pattern list", `Quick, () =>
        switch (in_let_pat(bracket_at(ListLit, Exp)).term) {
        | Let(
            { term: ListLit([{ term: MultiHole([Exp(_)]), _ }]), _ },
            _,
            _,
          ) =>
          ()
        | _ => Alcotest.fail("expected a list of a cross-sort hole")
        }
      ),
      test_case("Cross-sort kid: list type", `Quick, () =>
        switch (in_alias_def(bracket_at(ListLit, Exp)).term) {
        | TyAlias(_, ty, _) =>
          switch (Language.Typ.written_term(ty)) {
          | List(inner) =>
            switch (Language.Typ.written_term(inner)) {
            | Unknown(Hole(MultiHole([Exp(_)]))) => ()
            | _ => Alcotest.fail("expected a cross-sort hole")
            }
          | _ => Alcotest.fail("expected a list type")
          }
        | _ => Alcotest.fail("expected a list type of a cross-sort hole")
        }
      ),
      test_case("Cross-sort kids in exp_kid: every other sort", `Quick, () =>
        List.iter(concrete_sorts, ~f=((sort, tag)) =>
          if (!Language.Sort.equal(sort, Exp)) {
            switch (parse_seg([bracket_at(Parens, sort)]).term) {
            | Parens({ term: MultiHole([kid]), _ }) =>
              check(
                Alcotest.string,
                "exp_kid " ++ tag,
                tag,
                any_sort_tag(kid),
              )
            | _ =>
              Alcotest.fail(
                "expected parens around cross-sort hole for " ++ tag,
              )
            };
          }
        )
      ),
      test_case("Cross-sort kids in pat_kid: every other sort", `Quick, () =>
        List.iter(concrete_sorts, ~f=((sort, tag)) =>
          if (!Language.Sort.equal(sort, Pat)) {
            switch (in_let_pat(bracket_at(Parens, sort)).term) {
            | Let({ term: Parens({ term: MultiHole([kid]), _ }), _ }, _, _) =>
              check(
                Alcotest.string,
                "pat_kid " ++ tag,
                tag,
                any_sort_tag(kid),
              )
            | _ =>
              Alcotest.fail(
                "expected pattern parens around cross-sort hole for " ++ tag,
              )
            };
          }
        )
      ),
      test_case("Cross-sort kids in typ_kid: every other sort", `Quick, () =>
        List.iter(concrete_sorts, ~f=((sort, tag)) =>
          if (!Language.Sort.equal(sort, Typ)) {
            switch (in_alias_def(bracket_at(Parens, sort)).term) {
            | TyAlias(_, ty, _) =>
              let kid =
                switch (Language.Typ.written_term(ty)) {
                | Parens(inner) =>
                  switch (Language.Typ.written_term(inner)) {
                  | Unknown(Hole(MultiHole([kid]))) => kid
                  | _ =>
                    Alcotest.fail("expected a cross-sort hole for " ++ tag)
                  }
                | _ => Alcotest.fail("expected type parens for " ++ tag)
                };
              check(
                Alcotest.string,
                "typ_kid " ++ tag,
                tag,
                any_sort_tag(kid),
              );
            | _ =>
              Alcotest.fail(
                "expected type parens around cross-sort hole for " ++ tag,
              )
            };
          }
        )
      ),
      test_case(
        "Broken and cross-sort items in modules",
        `Quick,
        () => {
          /* Valid items alongside an ascription, an empty hole, an invalid token,
             and a projector (which skel_of's concave-grout scan passes over). */
          let check_mod = (src, expected) => {
            switch (parse_exp(src).term) {
            | Module(items) =>
              check(
                list(mod_cls),
                src,
                expected,
                List.map(~f=m => Language.Mod.cls_of_term(m.term), items),
              )
            | _ => Alcotest.fail("expected a module: " ++ src)
            };
          };
          check_mod("{ let x = 1; x : Int }", [ModLet, ModExp]);
          check_mod("{ let x = 1 1abc }", [ModLet, Invalid]);
          /* A missing `;` leaves concave grout, which only a skeleton at Mod
             or Sig reads as an item separator: the one recorded at Exp must
             not be reused there. */
          exp_check(
            parse_exp("{ let x = 1; let y = 2 }"),
            "{ let x = 1 let y = 2 }",
          );
          let broken = "{ let x = 1; type T = Int; module M = {}; ?; 1abc }";
          check_mod(
            broken,
            [ModLet, ModType, ModuleMod, EmptyHole, Invalid],
          );
          switch (parse_exp(broken).term) {
          | Module([_, _, _, _, { term: Invalid("1abc"), _ }]) => ()
          | _ => Alcotest.fail("expected the invalid item to keep its text")
          };
          let misplaced = bracket_at(ModBody, Typ);
          switch (
            parse_seg([tile_at(Exp, ["{", "}"], [[misplaced]])]).term
          ) {
          | Module([
              {
                term:
                  ModExp({
                    term:
                      Module([
                        {
                          term: ModExp({ term: MultiHole([Sig(_)]), _ }),
                          _,
                        },
                      ]),
                    _,
                  }),
                _,
              },
            ]) =>
            ()
          | _ => Alcotest.fail("expected the signature's item as a hole")
          };
          check_mod("{ ^^check(true) }", [ModExp]);
          check_mod("{ let x = 1 ^^check(true) }", [ModLet, ModExp]);
          /* An ascription now keeps its type. Give flatten_mod the two
             children of a broken item directly to exercise its cross-sort arm. */
          let body = Mod.multi_hole([Exp(var("x")), Typ(Typ.int())]);
          let tile: Haz3lcore.MakeTerm.tile = (
            Language.Id.mk(),
            (F(Compound(ModBody)), [Mod(body)]),
          );
          switch (Haz3lcore.MakeTerm.exp_term(Op(([tile], [])))) {
          | (
              Module([
                { term: ModExp({ term: Var("x"), _ }), _ },
                { term: ModExp({ term: MultiHole([Typ(_)]), _ }), _ },
              ]),
              _,
            ) =>
            ()
          | _ => Alcotest.fail("expected a cross-sort ModExp hole around Typ")
          };
          exp_check(
            module_([Mod.mod_exp(parse_exp("x : Int"))]),
            "{ x : Int }",
          );
        },
      ),
      test_case(
        "Broken and cross-sort items in signatures",
        `Quick,
        () => {
          let sig_items = src =>
            switch (parse_exp(src).term) {
            | Let({ term: Asc(_, ty), _ }, _, _) =>
              switch (Language.Typ.written_term(ty)) {
              | Sig(Open(items)) => items
              | _ => Alcotest.fail("expected a signature: " ++ src)
              }
            | _ => Alcotest.fail("expected a signature ascription: " ++ src)
            };
          let check_sig = (src, expected) =>
            check(
              list(sig_cls),
              src,
              expected,
              List.map(sig_items(src), ~f=s =>
                Language.Sig.cls_of_term(s.term)
              ),
            );
          check_sig(
            "let s : { let x : Int; type T = Int; ?; 1abc } = ? in s",
            [SigLet, SigType, EmptyHole, Invalid],
          );
          check_sig(
            "let s : { let x : Int 1abc } = ? in s",
            [SigLet, MultiHole],
          );
          /* A declaration can only begin another item. Keep the missing
             separator as a hole between the two declarations. */
          check_sig(
            "let s : { let x : Int let y : Int } = ? in s",
            [SigLet, SigLet],
          );
          /* An operator keeps both operands in one broken item. */
          switch (sig_items("let s : { let x : Int; x + 1 } = ? in s")) {
          | [
              { term: SigLet(_), _ },
              {
                term: MultiHole([_, _]),
                annotation: { lexeme: Some("+"), _ },
              },
            ] =>
            ()
          | _ => Alcotest.fail("expected a signature hole keeping x + 1")
          };
          /* The signature hole keeps the whole parenthesized expression.
             Inside its parens the original kid must keep its sort. */
          List.iter(concrete_sorts, ~f=((sort, tag)) =>
            if (!Language.Sort.equal(sort, Sig)) {
              let sig_body =
                tile_at(Typ, ["{", "}"], [[bracket_at(Parens, sort)]]);
              switch (in_alias_def(sig_body).term) {
              | TyAlias(_, ty, _) =>
                let e =
                  switch (Language.Typ.written_term(ty)) {
                  | Sig(Open([{ term: MultiHole([Exp(e)]), _ }])) => e
                  | _ =>
                    Alcotest.fail("expected a signature hole for " ++ tag)
                  };
                let kid: Language.Any.t =
                  switch (e.term) {
                  | Parens({ term: MultiHole([kid]), _ }) => kid
                  | Parens(body) => Exp(body)
                  | _ => Alcotest.fail("lost parens in signature: " ++ tag)
                  };
                check(
                  Alcotest.string,
                  "flatten_sig " ++ tag,
                  tag,
                  any_sort_tag(kid),
                );
              | _ =>
                Alcotest.fail("expected signature MultiHole wrapping " ++ tag)
              };
            }
          );
        },
      ),
      test_case(
        "for_projection across sorts: accepts terms, rejects bare tuples and rules",
        `Quick,
        () => {
          let seg_of = (root, s) =>
            Haz3lcore.Parser.to_segment(~root, s) |> Option.value_exn;
          let expect_some = (name, expected_tag, seg) =>
            switch (Haz3lcore.MakeTerm.for_projection(seg)) {
            | Some(any) =>
              check(Alcotest.string, name, expected_tag, any_sort_tag(any))
            | None => Alcotest.fail("expected Some for " ++ name)
            };
          let expect_none = (name, seg) =>
            check(
              Alcotest.bool,
              name ++ " rejected",
              true,
              Option.is_none(Haz3lcore.MakeTerm.for_projection(seg)),
            );
          expect_some("Exp", "Exp", seg_of(Exp, "1 + 2"));
          expect_some("Exp unit", "Exp", seg_of(Exp, "()"));
          expect_none("Exp bare tuple", seg_of(Exp, "1, 2"));
          expect_some("Pat", "Pat", seg_of(Pat, "x"));
          expect_some("Pat unit", "Pat", seg_of(Pat, "()"));
          expect_none("Pat bare tuple", seg_of(Pat, "x, y"));
          expect_some("Typ", "Typ", seg_of(Typ, "Int"));
          expect_some("Typ unit", "Typ", seg_of(Typ, "()"));
          expect_none("Typ bare prod", seg_of(Typ, "Int, Bool"));
          expect_some("Drv", "Drv", seg_of(Drv(Exp), "A"));
          expect_none("Drv bare tuple", seg_of(Drv(Exp), "A, B"));
          expect_some("TPat", "TPat", seg_of(TPat, "T"));
          expect_none("Rul", rule_seg());
          expect_some("Mod", "Mod", seg_of(Mod, "let x = 1"));
          expect_some("Sig", "Sig", seg_of(Sig, "let x : Int"));
          expect_some("MPat", "MPat", seg_of(MPat, "M"));
          expect_some("Label", "Label", [tile_at(Label, ["`a`"], [])]);
          expect_some("Any hole", "Exp", hole_seg());
          expect_none(
            "Any bare tuple",
            [
              Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex),
              Haz3lcore.Piece.mk_tile((Compound(Comma), Any), []),
              Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex),
            ],
          );
        },
      ),
      test_case(
        "Segment.has_more_pieces counts pieces inside a projector",
        `Quick,
        () => {
          let seg =
            Haz3lcore.Parser.to_segment(~root=Exp, "^^fold(1 + 2 + 3)")
            |> Option.value_exn;
          /* 1 projector + 9 inner pieces (1, sp, +, sp, 2, sp, +, sp, 3) = 10 */
          check(
            Alcotest.(list(bool)),
            "counts through projector syntax and stops early",
            [true, true, false],
            [
              Haz3lcore.Segment.has_more_pieces(~than=1, seg),
              Haz3lcore.Segment.has_more_pieces(~than=9, seg),
              Haz3lcore.Segment.has_more_pieces(~than=10, seg),
            ],
          );
        },
      ),
      test_case(
        "The parses of many small programs are kept",
        `Quick,
        small_parses_are_kept,
      ),
      test_case(
        "Semantic parses share the small/large memo bound",
        `Quick,
        semantic_parses_share_bound,
      ),
      test_case(
        "The masks of a parse end with it",
        `Quick,
        masks_end_with_parse,
      ),
      test_case(
        "The masks of a parse that raises end with it",
        `Quick,
        masks_end_with_failed_parse,
      ),
      test_case(
        "The secondary of a parse ends with it",
        `Quick,
        secondary_ends_with_parse,
      ),
      /* Regression: a `case`…`end` or `|`…`=>` asked for at a sort with
       * no row of its own (Mod — an agent-inserted module member parsed
       * at Mod root) classifies as (Compound(fam), Sort.Any). Both
       * tiles have children, so deriving a childless operand mold for
       * them ran Skel.split_kids and MakeTerm's tile kids past the
       * mold's `in_`, and made Segment.remold_tile raise
       * Invalid_argument("List.nth_exn ...") (formerly Failure("nth")). */
      test_case(
        "Case rule tile at a sort with no rule row",
        `Quick,
        () => {
          let case_ =
            Haz3lcore.Piece.mk_tile(
              Haz3lcore.Form.classify_label(
                Haz3lcore.Sort.Mod,
                ["case", "end"],
              ),
              [rule_seg()],
            );
          let _ = Haz3lcore.MakeTerm.go([case_]);
          ();
        },
      ),
      test_case(
        "Remold a rule tile at a sort with no rule row",
        `Quick,
        () => {
          let _ =
            Haz3lcore.Segment.remold([rule_at_mod()], Haz3lcore.Sort.Rul);
          ();
        },
      ),
      /* Regressions (text-parse path, as the CLI takes it): a rule's
       * `|` landing at a sort with no rule row used to crash on the
       * childless mold. Each parses without raising. */
      test_case(
        "Text parse: rule inside an if-without-else then-branch",
        `Quick,
        () => {
          let e = parse_exp("case 1 | 1 => if true then 2  3 | _ => 4 end");
          check(
            Alcotest.bool,
            "parsed a case",
            true,
            String.is_substring(Language.Exp.show(e), ~substring="Match"),
          );
        },
      ),
      test_case(
        "Text parse: case with rules inside a fun pattern",
        `Quick,
        () => {
          let _ = parse_exp("let f = fun (case 1 | 2 => 3 end) -> 1 in f");
          ();
        },
      ),
      test_case(
        "Text parse: `case fun in | x => 1 end`",
        `Quick,
        () => {
          let e = parse_exp("case fun in | x => 1 end");
          check(
            Alcotest.bool,
            "parsed a case",
            true,
            String.is_substring(Language.Exp.show(e), ~substring="Match"),
          );
        },
      ),
      /* Regressions (2622/F15): If and Let declare Drv(Exp) before Exp in
       * Form.rows_of. When an `if` or `let` is classified at a non-Exp sort
       * (e.g. Rul after `case`, or Pat/Mod), classify_label stamps Sort.Any
       * and its fallback mold must still be the non-Drv Exp mold so its
       * children don't get typed or remolded at Drv sorts (where
       * same_label_rank ranks Ap ahead of Parens, mangling nested parens,
       * applications, and list literals). */
      test_case(
        "Misplaced if and let tiles keep non-Drv Exp molds and children",
        `Quick,
        () => {
          let rec collect_tiles =
                  (seg: Haz3lcore.Segment.t): list(Haz3lcore.Tile.t) =>
            List.concat_map(
              seg,
              ~f=
                fun
                | Haz3lcore.Piece.Tile(t) => [
                    t,
                    ...List.concat_map(t.children, ~f=collect_tiles),
                  ]
                | Haz3lcore.Piece.Projector(p) => collect_tiles([p.syntax])
                | Haz3lcore.Piece.Grout(_)
                | Haz3lcore.Piece.Secondary(_) => [],
            );
          /* Direct classify_label at non-Exp sorts: stored sort is Any,
             mold must be Exp ([Exp, Exp] / [Pat, Exp]), never Drv(Exp). */
          let mk_misplaced = (sort, label, kids) =>
            Haz3lcore.Piece.mk_tile(
              Haz3lcore.Form.classify_label(sort, label),
              kids,
            );
          let convex = [Haz3lcore.Piece.mk_grout(Haz3lcore.Grout.Convex)];
          let check_misplaced_tile =
              (name, sort, label, expected_out, expected_in) => {
            let kids = List.init(List.length(label) - 1, ~f=_ => convex);
            let piece = mk_misplaced(sort, label, kids);
            switch (piece) {
            | Haz3lcore.Piece.Tile(t) =>
              check(
                Alcotest.bool,
                name ++ ": stored sort is Any",
                true,
                Haz3lcore.Sort.equal(t.sort, Haz3lcore.Sort.Any),
              );
              let mold = Haz3lcore.Tile.mold(t);
              check(
                Alcotest.bool,
                name ++ ": mold.out is non-Drv expected sort",
                true,
                Haz3lcore.Sort.equal(mold.out, expected_out),
              );
              check(
                Alcotest.bool,
                name ++ ": mold.in_ matches non-Drv child sorts",
                true,
                List.equal(Haz3lcore.Sort.equal, mold.in_, expected_in),
              );
            | Haz3lcore.Piece.Grout(_)
            | Haz3lcore.Piece.Secondary(_)
            | Haz3lcore.Piece.Projector(_) =>
              Alcotest.fail(name ++ ": expected Tile")
            };
            let remolded =
              Haz3lcore.Segment.remold([piece], sort)
              |> Haz3lcore.Segment.regrout(
                   Haz3lcore.Nib.Shape.(concave(), concave()),
                 );
            let _ = Haz3lcore.MakeTerm.go(remolded);
            List.iter(collect_tiles(remolded), ~f=(t: Haz3lcore.Tile.t) =>
              check(
                Alcotest.bool,
                name ++ ": remolded tile stays non-Drv",
                false,
                Haz3lcore.Sort.is_drv(Haz3lcore.Tile.mold(t).out),
              )
            );
          };
          check_misplaced_tile(
            "If at Pat",
            Haz3lcore.Sort.Pat,
            ["if", "then", "else"],
            Haz3lcore.Sort.Exp,
            [Haz3lcore.Sort.Exp, Haz3lcore.Sort.Exp],
          );
          check_misplaced_tile(
            "If at Mod",
            Haz3lcore.Sort.Mod,
            ["if", "then", "else"],
            Haz3lcore.Sort.Exp,
            [Haz3lcore.Sort.Exp, Haz3lcore.Sort.Exp],
          );
          check_misplaced_tile(
            "Let at Pat",
            Haz3lcore.Sort.Pat,
            ["let", "=", "in"],
            Haz3lcore.Sort.Exp,
            [Haz3lcore.Sort.Pat, Haz3lcore.Sort.Exp],
          );
          check_misplaced_tile(
            "Let at Mod",
            Haz3lcore.Sort.Mod,
            ["let", "=", "in"],
            Haz3lcore.Sort.Exp,
            [Haz3lcore.Sort.Pat, Haz3lcore.Sort.Exp],
          );
          /* Typing path: after `case`, Relatives.sort is Rul, so `if` and
             `let` initially classify as (Compound(If/Let), Sort.Any) while
             their children are typed. */
          let check_case_scrutinee = (src: string) => {
            let seg =
              switch (Haz3lcore.Parser.to_segment(~root=Exp, src)) {
              | Some(seg) => seg
              | None => Alcotest.fail("Failed to parse segment: " ++ src)
              };
            let tiles = collect_tiles(seg);
            List.iter(tiles, ~f=(t: Haz3lcore.Tile.t) =>
              check(
                Alcotest.bool,
                src
                ++ " tile "
                ++ String.concat(~sep=" ", Haz3lcore.Tile.label(t))
                ++ " stays non-Drv",
                false,
                Haz3lcore.Sort.is_drv(Haz3lcore.Tile.mold(t).out),
              )
            );
            let _ = Haz3lcore.MakeTerm.go(seg);
            tiles;
          };
          let tiles_if_let =
            check_case_scrutinee(
              "case if true then (let y = 1 in y) else 2 end",
            );
          check(
            Alcotest.bool,
            "nested (let y = 1 in y) stays Parens at Exp, not Drv Ap",
            true,
            List.exists(tiles_if_let, ~f=(t: Haz3lcore.Tile.t) =>
              Haz3lcore.Form.equal(t.form, Haz3lcore.Form.Compound(Parens))
              && Haz3lcore.Sort.equal(
                   Haz3lcore.Tile.mold(t).out,
                   Haz3lcore.Sort.Exp,
                 )
            ),
          );
          let tiles_let_list =
            check_case_scrutinee("case let x = [1, 2] in x end");
          check(
            Alcotest.bool,
            "list literal inside let stays Exp ListLit",
            true,
            List.exists(tiles_let_list, ~f=(t: Haz3lcore.Tile.t) =>
              Haz3lcore.Form.equal(t.form, Haz3lcore.Form.Compound(ListLit))
              && Haz3lcore.Sort.equal(
                   Haz3lcore.Tile.mold(t).out,
                   Haz3lcore.Sort.Exp,
                 )
            ),
          );
          let tiles_if_ap =
            check_case_scrutinee("case if true then f(1) else 2 end");
          check(
            Alcotest.bool,
            "f(1) inside if stays Exp Ap",
            true,
            List.exists(tiles_if_ap, ~f=(t: Haz3lcore.Tile.t) =>
              Haz3lcore.Form.equal(t.form, Haz3lcore.Form.Compound(Ap))
              && Haz3lcore.Sort.equal(
                   Haz3lcore.Tile.mold(t).out,
                   Haz3lcore.Sort.Exp,
                 )
            ),
          );
        },
      ),
      test_case(
        "Folded multi-binder TPat parses without errors",
        `Quick,
        () => {
          let check_no_errors = (src: string) => {
            let term = parse_exp(src);
            let (info_map, _) =
              Language.Statics.mk(
                Language.CoreSettings.on,
                Language.Builtins.ctx_init(Some(Int)),
                term,
              );
            let errors =
              Language.Id.Map.fold(
                info_map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
                Language.Info.is_error(info)
                  ? [Language.Cls.show(Language.Info.cls_of(info)), ...acc]
                  : acc
              );
            check(
              Alcotest.list(Alcotest.string),
              src ++ " has no static errors",
              [],
              errors,
            );
          };
          check_no_errors(
            "let f : poly ^^fold(a, b) -> (a, b) -> (b, a) = typfun ^^fold(a, b) -> fun (x : a, y : b) -> (y, x) in f",
          );
          check_no_errors(
            "type Fn = abs ^^fold(a, b) -> (a, b) in let x : Fn(Int, Bool) = (1, true) in x",
          );
          check_no_errors(
            "type Pair(^^fold(a, b)) = (a, b) in let x : Pair(Int, Bool) = (1, true) in x",
          );
        },
      ),
      test_case(
        "Folded deferred type argument parses without errors",
        `Quick,
        () => {
          let check_no_errors = (src: string) => {
            let term = parse_exp(src);
            let (info_map, _) =
              Language.Statics.mk(
                Language.CoreSettings.on,
                Language.Builtins.ctx_init(Some(Int)),
                term,
              );
            let errors =
              Language.Id.Map.fold(
                info_map, ~init=[], ~f=(~key as _, ~data as info, acc) =>
                Language.Info.is_error(info)
                  ? [Language.Cls.show(Language.Info.cls_of(info)), ...acc]
                  : acc
              );
            check(
              Alcotest.list(Alcotest.string),
              src ++ " has no static errors",
              [],
              errors,
            );
          };
          check_no_errors(
            "type Pair(a, b) = (a, b) in type Partial = Pair(Int, ^^fold(_)) in let x : Partial(Bool) = (1, true) in x",
          );
          check_no_errors(
            "type Pair(a, b) = (a, b) in type Partial = Pair(^^fold(_), _) in let x : Partial(Int, Bool) = (1, true) in x",
          );
        },
      ),
      test_case(
        "A constructor payload and its slots have their final types in TermMap",
        `Quick,
        () => {
          open Language;
          let z = AtOnce.zipper("type T = + Int(_, ^^fold(_)) in ?");
          let Haz3lcore.MakeTerm.{ term, terms, _ } =
            Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
          let payload =
            switch (term.term) {
            | TyAlias(_, ty, _) =>
              switch (Typ.written_term(ty)) {
              | Sum([Variant("Int", _, Some(t))]) => t
              | _ => fail(Exp.show(term))
              }
            /* A rejected entry has no payload to inspect. */
            | _ => fail(Exp.show(term))
            };
          let types =
            switch (Typ.written_term(payload)) {
            | Prod([Unlabeled(slot), Unlabeled(folded)]) =>
              switch (Typ.written_term(slot), Typ.written_term(folded)) {
              | (
                  Unknown(Hole(Invalid("_"))) as invalid,
                  Projector(_, inner),
                )
                  when Poly.equal(invalid, Typ.written_term(inner)) => [
                  payload,
                  slot,
                  folded,
                  inner,
                ]
              | _ => fail(Typ.show(payload))
              }
            /* A plain and a folded underscore must both be invalid types. */
            | _ => fail(Typ.show(payload))
            };
          let at_tile = (t: Language.Typ.t) =>
            Id.Map.find_exn(terms, Typ.rep_id(t));
          check(
            Alcotest.list(
              Alcotest.testable(Fmt.using(Any.show, Fmt.string), Poly.equal),
            ),
            "the editor sees the parsed types",
            List.map(types, ~f=t => Grammar.Typ(t)),
            List.map(types, ~f=at_tile),
          );
        },
      ),
      test_case(
        "labeled constructor payload `=` tiles stay owned by the payload tuple in TermMap and TermData",
        `Quick,
        () => {
          let src = "type T = + C(a = Int, b = Bool) in ?";
          let z =
            switch (Haz3lcore.Parser.to_zipper(~root=Exp, src)) {
            | Some(z) => z
            | None => Alcotest.fail("Failed to parse: " ++ src)
            };
          let seg = Haz3lcore.Zipper.zip(z);
          let measured =
            Haz3lcore.Measured.of_segment(
              seg,
              Haz3lcore.ProjectorCore.Shape.Map.empty,
              Language.Id.Map.empty,
            );
          let Haz3lcore.MakeTerm.{ term, terms, term_data, _ } =
            Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
          let (payload_id, eq_ids) =
            switch (term.term) {
            | Language.Grammar.TyAlias(_, ty, _) =>
              switch (Language.Typ.written_term(ty)) {
              | Sum([Variant("C", _, Some(payload))]) =>
                switch (Language.Typ.written_term(payload)) {
                | Prod(entries) => (
                    Language.Typ.rep_id(payload),
                    Language.TupleEntry.eq_ids(entries),
                  )
                | _ => Alcotest.fail("Expected product payload")
                }
              | _ => Alcotest.fail("Expected variant C")
              }
            | _ => Alcotest.fail("Expected sum type with labeled payload")
            };
          check(Alcotest.int, "two `=` tiles", 2, List.length(eq_ids));
          let payload_range =
            Haz3lcore.TermData.extreme_measures(
              payload_id,
              term_data,
              measured,
            );
          List.iter(
            eq_ids,
            ~f=eq_id => {
              let mapped_id =
                Language.Any.rep_id(Language.Id.Map.find_exn(terms, eq_id));
              check(
                Alcotest.bool,
                "syntax.terms maps `=` to the payload tuple",
                true,
                Language.Id.equal(payload_id, mapped_id),
              );
              let eq_range =
                Haz3lcore.TermData.extreme_measures(
                  eq_id,
                  term_data,
                  measured,
                );
              check(
                Alcotest.bool,
                "TermData range of `=` matches payload tuple range",
                true,
                Option.equal(
                  ((a1, b1), (a2, b2)) =>
                    Haz3lcore.Measured.Point.equal(a1, a2)
                    && Haz3lcore.Measured.Point.equal(b1, b2),
                  payload_range,
                  eq_range,
                ),
              );
            },
          );
        },
      ),
      test_case(
        "type application argument list maps comma tile to TypTuple in TermMap",
        `Quick,
        () => {
          let src = "type Pair(a, b) = (a, b) in let x : Pair(a = Int, b = Bool) = ? in x";
          let z =
            switch (Haz3lcore.Parser.to_zipper(~root=Exp, src)) {
            | Some(z) => z
            | None => Alcotest.fail("Failed to parse: " ++ src)
            };
          let Haz3lcore.MakeTerm.{ term, terms, _ } =
            Haz3lcore.MakeTerm.from_zip_for_sem(z, ~root=Exp);
          let args_id =
            switch (term.term) {
            | Language.Grammar.TyAlias(
                _,
                _,
                {
                  term:
                    Language.Grammar.Let(
                      { term: Language.Grammar.Asc(_, ty), _ },
                      _,
                      _,
                    ),
                  _,
                },
              ) =>
              switch (Language.Typ.written_term(ty)) {
              | TypParamAp(_, args) =>
                switch (Language.Typ.written_term(args)) {
                | TypTuple(_) => Language.Typ.rep_id(args)
                | _ => Alcotest.fail("Expected TypTuple args")
                }
              | _ => Alcotest.fail("Expected TypParamAp")
              }
            | _ => Alcotest.fail("Expected TypParamAp with TypTuple args")
            };
          switch (Language.Id.Map.find_exn(terms, args_id)) {
          | Language.Grammar.Typ(ty)
              when
                switch (Language.Typ.written_term(ty)) {
                | TypTuple(_) => true
                | _ => false
                } =>
            ()
          | other =>
            Alcotest.fail(
              "Expected TypTuple in TermMap, got: "
              ++ Language.Any.show(other),
            )
          };
        },
      ),
      /* An unknown operator joining a module item's operands stays one
         item, an expression holding the operator, so it prints. */
      test_case(
        "Unknown operator in a module item",
        `Quick,
        () => {
          let one_item = (e: Language.Exp.t) =>
            switch (e.term) {
            | Module([{ term: ModExp(_), _ }]) => ()
            /* This assertion requires exactly one expression item. Any
               other shape, including a future item kind, fails it. */
            | _ =>
              Alcotest.fail(
                "expected one expression item: " ++ Language.Exp.show(e),
              )
            };
          let e = parse_exp("{ x === y }");
          one_item(e);
          let printed =
            Haz3lcore.(
              ExpToSegment.exp_to_segment(
                ~ctx=ExpToSegment.in_scope_everywhere,
                ~settings=ExpToSegment.Settings.editable(~inline=true),
                e,
              )
              |> Printer.of_segment(~holes="?", _)
            );
          check(Alcotest.string, "printed", "{ x === y }", printed);
          one_item(parse_exp(printed));
        },
      ),
      ...List.map(
           ~f=
             (tok: string) =>
               test_case(
                 "Invalid token: " ++ tok,
                 `Quick,
                 () => {
                   exp_check(invalid(tok), tok);
                   exp_check(
                     module_([Mod.invalid(tok)]),
                     "{ " ++ tok ++ " }",
                   );
                   /* Term → text → term keeps the same invalid payload. */
                   let printed =
                     Haz3lcore.(
                       ExpToSegment.exp_to_segment(
                         ~ctx=ExpToSegment.in_scope_everywhere,
                         ~settings=
                           ExpToSegment.Settings.editable(~inline=true),
                         invalid(tok),
                       )
                       |> Printer.of_segment(~holes="?", _)
                     );
                   exp_check(invalid(tok), printed);
                 },
               ),
           MenhirParser.AST.invalid_token_examples,
         ),
    ]
    @ fuzz_parse
    @ fuzz_zipper_hash,
  );

/* Reading text with errors in it: what the editor and the CLI make of it,
   with nothing printed (or the print only checked for crashing). */
module InvalidText = {
  open Language;
  open ReadBack;

  let tests = (
    "MakeTerm: invalid text",
    [
      /* Typed text the parser completes into a paren around a case rule. */
      test_case("An unclosed paren before a case rule reads", `Slow, () =>
        List.iter(
          ["case x ( | a => 1 end", "case x (\n| a => 1 end"], ~f=text =>
          check(
            bool,
            "read " ++ text,
            true,
            Option.is_some(Typed.read(text)),
          )
        )
      ),
      /* Completing a rule's `=>` turns the gap after its pattern from a
         juxtaposition into the rule's body: the grout there changes shape, or
         the rules have no operand between them, which Skel.push_output can't
         handle. */
      test_case(
        "Unfinished case rules after an unclosed paren read", `Slow, () =>
        List.iter(
          ["case (\n| _\n| end", "case ( => 1\n| _\n| end"],
          ~f=text => {
            let term = Typed.read(text);
            check(bool, "read " ++ text, true, Option.is_some(term));
            let term = Option.value_exn(term);
            /* something is missing from each, so of printing only that it
               doesn't crash and that a reprint reads is checked */
            check(bool, "incomplete " ++ text, true, is_incomplete(term));
            check(bool, "prints " ++ text, true, print_reads_back(term));
          },
        )
      ),
      /* The next two tests require the exact shapes below. Any other term
         or list of items fails the check. */
      /* A word that starts a keyword (`th` of `then`) is no operator of an
         expression: after an ascription's type it joins what is around it
         at the type's sort, so what follows it is read as a type. */
      test_case("A keyword's prefix after an ascription's type", `Quick, () =>
        check(
          bool,
          "what follows `th` in 1 : Int th x is a type",
          true,
          switch (Option.value_exn(Typed.read("1 : Int th x")).term) {
          | MultiHole([_, Typ(_)]) => true
          | _ => false
          },
        )
      ),
      /* An operator joins `a` and an unfinished expression in one
         broken pattern. A space lets the second `let` start an item. */
      test_case(
        "An unknown operator after a declaration's name",
        `Quick,
        () => {
          let items = (text: string): list(Sig.term) =>
            switch (Option.value_exn(Typed.read(text)).term) {
            | Asc(_, ty) =>
              switch (Language.Typ.written_term(ty)) {
              | Sig(items) =>
                List.map(Sig.items(items), ~f=(item: Sig.t) => item.term)
              | _ => []
              }
            | _ => []
            };
          let unfinished_let_b = (e: Exp.t) =>
            switch (e.term) {
            | Let({ term: Var("b"), _ }, _, _) => is_incomplete(e)
            | _ => false
            };
          check(
            bool,
            "joined by an operator",
            true,
            switch (items("1 : { let a === let b }")) {
            | [
                SigLet({
                  term: MultiHole([Pat({ term: Var("a"), _ }), Exp(e)]),
                  _,
                }),
              ] =>
              unfinished_let_b(e)
            | _ => false
            },
          );
          check(
            bool,
            "joined by a space",
            true,
            switch (items("1 : { let a let b }")) {
            | [SigLet({ term: Var("a"), _ }), SigLet({ term: Var("b"), _ })] =>
              true
            | _ => false
            },
          );
        },
      ),
      /* A signature that is one hole (an operator's, or an expression's form
         stranded there) keeps that hole's ids for the hole: the ids a
         signature takes from its body are its `;`s. */
      test_case("A one-hole signature shares no id with its hole", `Quick, () =>
        List.iter(
          [
            "1 : { x === y }",
            "1 : { if a then b else c }",
            "1 : { let a === let b }",
          ],
          ~f=text => {
            let term = Option.value_exn(Typed.read(text));
            let of_sigs = ref([]);
            let of_others = ref([]);
            let other = (continue, x) => {
              of_others := IdTagged.ids(x) @ of_others^;
              continue(x);
            };
            let _ =
              Exp.map_term(
                ~f_typ=
                  (continue, t) => {
                    switch (Language.Typ.written_term(t)) {
                    | Sig(_) => of_sigs := Typ.ids(t) @ of_sigs^
                    /* Every non-signature id must be disjoint from the signature. */
                    | _ => of_others := Typ.ids(t) @ of_others^
                    };
                    continue(t);
                  },
                ~f_exp=other,
                ~f_pat=other,
                ~f_sig=other,
                term,
              );
            check(
              bool,
              "a signature in " ++ text,
              false,
              List.is_empty(of_sigs^),
            );
            check(
              bool,
              text,
              false,
              List.exists(of_sigs^, ~f=id =>
                List.mem(of_others^, id, ~equal=Id.equal)
              ),
            );
          },
        )
      ),
      /* TODO(#2856): read the hole back whole, not paired with the `let`. */
      test_case(
        "A keyword joining a hole pairs with an enclosing form", `Quick, () =>
        check(
          bool,
          "the hole reads back whole",
          false,
          !
            is_incomplete(
              Option.value_exn(Typed.read("let _ = (1 in 2) in 3")),
            ),
        )
      ),
    ],
  );
};

let invalid_text_tests = InvalidText.tests;
