open Alcotest;
open Haz3lcore;
open Language;
open Poly;

/* per-item completion (complete_items) matches whole-segment completion,
   keeps complete items physically, and memoizes */

let settings = CoreSettings.on;

let records_sorted = (rs: list(CanonicalCompletion.shard_record)) =>
  List.sort(
    ~compare=
      (
        a: CanonicalCompletion.shard_record,
        b: CanonicalCompletion.shard_record,
      ) =>
        Id.compare(a.tile_id, b.tile_id),
    rs,
  );

/* Preview does not spend the spaces that the zipper keeps in reserve
   until the completion is committed. Tab reads chips in their order
   projected from the whole completed segment. */
let whole_preview = (~follows=None, ~sort, source) => {
  let whole =
    CanonicalCompletion.complete_segment_deep(
      ~sort,
      ~follows,
      Segment.without_owed_spaces(source),
    );
  {
    ...whole,
    insertions:
      CanonicalCompletion.derive_insertions(
        ~original=source,
        ~records=whole.shard_records,
        whole.completed_seg,
      ),
  };
};

/* Only new holes get independent IDs. Preserve their sharing pattern.
   An unchanged source hole can still carry its original reserve. */
let same_preview = (source, whole, items) => {
  let old =
    List.fold(Segment.ids(source), ~init=Id.Set.empty, ~f=Id.Set.add);
  let normalize = seg => {
    let fresh = Test_TypingOrder.canonical_id();
    Zipper.MapPiece.of_segment(
      fun
      | Grout(g) when !Id.Set.mem(old, g.id) => [
          Grout({
            ...g,
            id: fresh(g.id),
          }),
        ]
      | Grout(g) as p when g.spaces > 0 =>
        switch (Segment.find_ctx(source, g.id)) {
        | Some((_, _, before)) when Piece.identical(before, p) => [
            Grout({
              ...g,
              spaces: 0,
            }),
          ]
        | _ => [p]
        }
      | p => [p],
      seg,
    );
  };
  Segment.same_pieces(whole, items)
  || Segment.same_pieces(normalize(whole), normalize(items));
};

/* nothing to complete */
let complete = (~sort: Sort.t, item: Segment.t): bool =>
  List.is_empty(Segment.incomplete_tiles_deep(item))
  && !CanonicalCompletion.has_open_end(~sort, item);

let check_parity = (~sort=Sort.Exp, name: string, seg: Segment.t): unit => {
  let whole = whole_preview(~sort, seg);
  let items = CanonicalCompletion.complete_items(~sort, seg);
  check(
    bool,
    name ++ ": completed segments equivalent",
    true,
    same_preview(seg, whole.completed_seg, items.completed_seg),
  );
  if (complete(~sort, seg)) {
    check(
      bool,
      name ++ ": a complete program keeps every piece",
      true,
      Segment.ptr_eq(seg, items.completed_seg),
    );
  };
  check(
    bool,
    name ++ ": same shard records",
    true,
    records_sorted(whole.shard_records)
    == records_sorted(items.shard_records),
  );
  check(
    bool,
    name ++ ": same ordered insertions",
    true,
    Poly.equal(whole.insertions, items.insertions),
  );
  /* Where the whole pass leaves an item unchanged, the item
     pass must retain the caller's pieces, including spaces. */
  let pieces = seg => {
    let by_id = Hashtbl.create((module Id.Key));
    List.iter(seg, ~f=p =>
      Hashtbl.add_multi(by_id, ~key=Piece.id(p), ~data=p)
    );
    (~equal, item) =>
      List.for_all(item, ~f=p =>
        List.mem(Hashtbl.find_multi(by_id, Piece.id(p)), p, ~equal)
      );
  };
  let survives = pieces(whole.completed_seg, ~equal=Piece.identical);
  let kept = pieces(items.completed_seg, ~equal=phys_equal);
  List.iteri(ItemSpans.completion_slices(seg), ~f=(k, item) =>
    if (survives(item)) {
      check(
        bool,
        Stdlib.Printf.sprintf("%s: item %d physically kept", name, k),
        true,
        kept(item),
      );
    }
  );
  let n0 = CanonicalCompletion.items_completed^;
  let again = CanonicalCompletion.complete_items(~sort, seg);
  check(int, name ++ ": memo hit", n0, CanonicalCompletion.items_completed^);
  check(
    bool,
    name ++ ": memo returns the same reading",
    true,
    Segment.ptr_eq(again.completed_seg, items.completed_seg),
  );
};

/* [seg]'s statics, which typing into it starts from */
let statics_of = (seg: Segment.t): CachedStatics.t =>
  CachedStatics.init_from_term(
    ~settings,
    ~is_dynamic_term=true,
    MakeTerm.from_zip_for_sem(Zipper.unzip(seg), ~root=Exp).term,
  );

/* Use the corpus layout supplied by the caller. A failed insertion is a
   failed example, even if reading the unchanged program would agree. */
let type_key = (~root, ~statics, ~syntax, z, c) =>
  switch (
    Perform.go(
      ~settings,
      ~statics,
      ~syntax,
      ~root,
      Action.Insert(String.make(1, c)),
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => z
  | Error(e) =>
    fail(
      Stdlib.Printf.sprintf(
        "could not insert %C (%s)",
        c,
        Action.Failure.show(e),
      ),
    )
  };

/* type [keys] on a new line after the k-th item, as a user would;
   [statics] are [seg]'s, given once for many items (a whole analysis of
   Mega 1k takes a second) */
let type_after_item =
    (~statics=?, k: int, keys: string, seg: Segment.t): option(Zipper.t) => {
  let z0 = Zipper.unzip(seg);
  let last =
    switch (List.nth(ItemSpans.completion_slices(seg), k)) {
    | Some(item) => Option.map(~f=Piece.id, List.last(item))
    | None => None
    };
  let keys = "\n" ++ keys;
  Option.bind(last, ~f=id => Move.jump_to_side_of_id(Right, z0, id))
  |> Option.map(~f=z => {
       let syntax = CachedSyntax.init(~root=Exp, z);
       let statics =
         switch (statics) {
         | Some(statics) => statics
         | None => statics_of(seg)
         };
       Stdlib.String.fold_left(
         type_key(~root=Exp, ~statics, ~syntax),
         z,
         keys,
       );
     });
};

let corpus_case = (file: string, ()) => {
  let seg = CorpusUtil.mega_seg(file);
  check_parity(file ++ " (complete)", seg);
  let n = List.length(ItemSpans.completion_slices(seg));
  let statics = statics_of(seg);
  List.iter(
    ~f=
      ((k, keys)) =>
        switch (type_after_item(~statics, k, keys, seg)) {
        | None =>
          fail(
            Stdlib.Printf.sprintf(
              "%s: could not type after item %d",
              file,
              k,
            ),
          )
        | Some(z) =>
          check_parity(
            Stdlib.Printf.sprintf("%s item %d + %S", file, k, keys),
            Zipper.unselect_and_zip(~erase_buffer=true, z),
          )
        },
    [
      (n / 2, "let q = 1"),
      (n / 3, "case x "),
      (2 * n / 3, "(1 + "),
      (0, "let f = fun x ->"),
      (n - 2, "if true then"),
    ],
  );
};

let edge_case = ((name, src), ()) => {
  let seg = CorpusUtil.seg_of(src);
  check_parity(name, seg);
  switch (type_after_item(0, "let z = 0", seg)) {
  | None => fail(name ++ ": could not type")
  | Some(z) =>
    check_parity(
      name ++ " + incomplete let",
      Zipper.unselect_and_zip(~erase_buffer=true, z),
    )
  };
};

/* an unfinished form typed above complete items molds them into its
   open slot (a pattern, a type); whole completion re-molds them */
let open_slot_tails = [
  ("cons tail", "let a = 1 in\nlet b = 2 in\nb + 1 :: [b]"),
  ("var tail", "let a = 1 in\nlet b = 2 in\nzz"),
];
let open_slot_keys = ["let", "let foo", "type t ="];

let open_slot_case = ((tag, src), keys, ()) =>
  switch (type_after_item(0, keys, CorpusUtil.seg_of(src))) {
  | None => fail("could not type " ++ keys)
  | Some(z) =>
    check_parity(
      Stdlib.Printf.sprintf("%S above a %s", keys, tag),
      Zipper.unselect_and_zip(~erase_buffer=true, z),
    )
  };

/* ---- per member: a module literal item completes member by member ---- */

/* an incomplete item that may read per member: a module literal */
let per_member = (~sort: Sort.t, item: Segment.t): bool =>
  !complete(~sort, item)
  && Option.is_some(ItemSpans.module_item(~root=sort, item));

/* At a cut the next item can supply an operand, e.g. the body
   after a module's `in`. Give the whole reader that same boundary. */
let follows_item = (slices, k) =>
  List.find_map(List.drop(slices, k + 1), ~f=MemberLines.lead);

/* an item read per member as it reads whole: the same preview,
   shard records and insertions; its complete parts keep their
   pieces, and its incomplete ones that read per member in turn are checked
   so. How many items were read per member, it and its parts */
let rec check_item =
        (name: string, ~sort: Sort.t, ~follows, item: Segment.t): int => {
  let whole = whole_preview(~sort, ~follows, item);
  let read = CanonicalCompletion.items_by_member^;
  let per = CanonicalCompletion.complete_item_uncached(~sort, ~follows, item);
  let by_member = CanonicalCompletion.items_by_member^ > read;
  check(
    bool,
    name ++ ": completed alike",
    true,
    same_preview(item, whole.completed_seg, per.completed_seg),
  );
  check(
    bool,
    name ++ ": same shard records",
    true,
    records_sorted(whole.shard_records) == records_sorted(per.shard_records),
  );
  check(
    bool,
    name ++ ": same insertions",
    true,
    Poly.equal(whole.insertions, per.insertions),
  );
  let members = (before, after) => {
    let kept = List.concat(after);
    List.fold_left(
      ~f=(+),
      ~init=0,
      List.mapi(
        ~f=
          (k, part) =>
            if (complete(~sort=Mod, part)) {
              check(
                bool,
                Stdlib.Printf.sprintf(
                  "%s: complete member %d keeps its pieces",
                  name,
                  k,
                ),
                true,
                List.for_all(
                  ~f=p => List.mem(kept, p, ~equal=phys_equal),
                  part,
                ),
              );
              0;
            } else if (per_member(~sort=Mod, part)) {
              check_item(
                Stdlib.Printf.sprintf("%s member %d", name, k),
                ~sort=Mod,
                ~follows=follows_item(before, k),
                part,
              );
            } else {
              0;
            },
        before,
      ),
    );
  };
  let split = ItemSpans.module_item(~root=sort, ~line=None);
  if (!by_member) {
    0;
  } else {
    switch (split(item), split(per.completed_seg)) {
    | (Some((before, _, _)), Some((after, _, _))) =>
      1 + members(before, after)
    | (Some(_), None) => fail(name ++ ": completion lost its members")
    | (None, _) => fail(name ++ ": read per member, but has no members")
    };
  };
};

/* every incomplete module literal item of a program, and the
   program itself (per item and per member, as whole): how many items were
   read per member */
let check_members = (name: string, ~sort: Sort.t, seg: Segment.t): int => {
  let n = ref(0);
  let slices = ItemSpans.completion_slices(seg);
  List.iteri(
    ~f=
      (k, item) =>
        if (per_member(~sort, item)) {
          n :=
            n^
            + check_item(
                Stdlib.Printf.sprintf("%s item %d", name, k),
                ~sort,
                ~follows=follows_item(slices, k),
                item,
              );
        },
    slices,
  );
  check_parity(~sort, name, seg);
  n^;
};

/* member-level shapes, as typed, and how many items read per member (a
   module's, and its members') */
let member_programs = [
  (
    "an unclosed paren",
    Sort.Exp,
    `Typed(
      "module M = {\n  let x = 1;\n  let y = (2 + 3;\n  let z = 4\n} in\nM.x",
    ),
    1,
  ),
  (
    "`let` without `=`",
    Sort.Exp,
    `Typed("module M = {\n  let x = 1;\n  let y\n  let z = 4\n} in\nM.x"),
    1,
  ),
  /* a `let` typed at a member line is a member's: the missing `;` is a
     grout, and nothing is unfinished */
  (
    "a missing `;`",
    Sort.Exp,
    `Typed("module M = {\n  let x = 1\n  let y = 2;\n  let z = 4\n} in\nM.x"),
    0,
  ),
  /* The indented head opens as an expression. Per-member completion
     recovers it before looking for a missing `in`. */
  (
    "a `let` indented past a member",
    Sort.Exp,
    `Typed(
      "module M = {\n  let x = 1\n    let y = 2;\n  let z = 4\n} in\nM.x",
    ),
    1,
  ),
  (
    "in a nested module",
    Sort.Exp,
    `Typed(
      "module A = {\n  let a = 1;\n  module B = {\n    let b = (1 +;\n    let c = 2\n  };\n  let d = 3\n} in\nA.a",
    ),
    2,
  ),
  /* typing makes no let-chain member (a `let` there is a member's), so
     one is parsed whole and then broken */
  (
    "a let chain's item",
    Sort.Mod,
    `Unclosed((
      "module M = {\n  let x = 1;\n  let a = 1 in\n  let b = (2 + 3) in\n  a + b;\n  let z = 4\n};\nM.x",
      ["(", ")"],
    )),
    1,
  ),
  (
    "a let chain's tail",
    Sort.Mod,
    `Unclosed((
      "module M = {\n  let x = 1;\n  let a = 1 in\n  let b = 2 in\n  (a + b);\n  let z = 4\n};\nM.x",
      ["(", ")"],
    )),
    1,
  ),
  /* an incomplete shell completes whole */
  (
    "an unclosed `}`",
    Sort.Exp,
    `Typed("module M = {\n  let x = 1;\n  let y = 2\nlet z = 4 in\nM.x"),
    0,
  ),
];

/* [seg] with its first [label] tile's closing shard gone, as if deleted:
   its child runs on after its opening shard */
let unclose = (label: list(string), seg: Segment.t): Segment.t => {
  let found = ref(false);
  let rec go = (seg: Segment.t): Segment.t =>
    List.concat_map(
      ~f=
        (p: Piece.t) =>
          switch (p) {
          | Tile({ children: [kid], _ } as t)
              when ! found^ && Tile.label(t) == label =>
            found := true;
            [
              Piece.Tile({
                ...t,
                shards: [0],
                children: [],
              }),
              ...kid,
            ];
          | Tile(t) => [
              Piece.Tile({
                ...t,
                children: List.map(~f=go, t.children),
              }),
            ]
          | p => [p]
          },
      seg,
    );
  let seg = go(seg);
  found^ ? seg : Alcotest.fail("nothing to unclose");
};

let member_case = ((name, root, src, read), ()) =>
  switch (
    switch (src) {
    | `Typed(src) => CorpusUtil.typed_seg(~root, src)
    | `Unclosed(src, label) =>
      Some(unclose(label, CorpusUtil.seg_of(~root, src)))
    }
  ) {
  | None => fail("untypeable: " ++ name)
  | Some(seg) =>
    check(
      int,
      name ++ ": items read per member",
      read,
      check_members(name, ~sort=root, seg),
    );
    /* its module's members as a Mod root's items */
    switch (ItemSpans.module_item(~root, seg)) {
    | Some((members, _, _)) =>
      ignore(
        check_members(
          name ++ " at a Mod root",
          ~sort=Mod,
          List.concat(members),
        ),
      )
    | None => ()
    };
  };

/* the id of the last piece of member [k] of the [m]th module literal at the
   top level */
let member_end = (~root, seg: Segment.t, m: int, k: int): option(Id.t) => {
  let top = ItemSpans.top(~root, seg);
  let modules =
    List.filter(
      ~f=j => Option.is_some(ItemSpans.members(top, j)),
      List.init(Array.length(top.spans), ~f=j => j),
    );
  Option.bind(List.nth(modules, m), ~f=j =>
    Option.bind(ItemSpans.members(top, j), ~f=(ml: ItemSpans.level) =>
      Option.bind(List.nth(CorpusUtil.slices(ml), k), ~f=member =>
        Option.map(~f=Piece.id, List.last(member))
      )
    )
  );
};

/* type a new member into a module, key by key, as a user would */
let typing_case = (~root, file: string, m: int, k: int, keys: string, ()) => {
  let seg = CorpusUtil.mega_seg(~root, file);
  switch (member_end(~root, seg, m, k)) {
  | None => fail(file ++ ": no such member")
  | Some(id) =>
    switch (Move.jump_to_side_of_id(Right, Zipper.unzip(seg), id)) {
    | None => fail(file ++ ": could not place the caret")
    | Some(z0) =>
      let syntax = CachedSyntax.init(~root, z0);
      let statics =
        CachedStatics.init_from_term(
          ~settings,
          ~is_dynamic_term=true,
          MakeTerm.from_zip_for_sem(z0, ~root).term,
        );
      let read = ref(0);
      ignore(
        Stdlib.String.fold_left(
          (z, c) => {
            let z = type_key(~root, ~statics, ~syntax, z, c);
            read :=
              read^
              + check_members(
                  Stdlib.Printf.sprintf("%s + %S", file, String.make(1, c)),
                  ~sort=root,
                  Zipper.unselect_and_zip(~erase_buffer=true, z),
                );
            z;
          },
          z0,
          "\n" ++ keys,
        ),
      );
      check(bool, file ++ ": items read per member", true, read^ > 0);
    }
  };
};

/* the memo serves both the Exp (decorations) and editor-root (semantics)
   readings: each sort gets its own completion, in either order */
let sort_keyed_case = () => {
  let seg = CorpusUtil.seg_of("(a");
  let uncached = sort =>
    CanonicalCompletion.complete_item_uncached(~sort, seg).completed_seg;
  let (exp, pat) = (uncached(Exp), uncached(Pat));
  check(
    bool,
    "readings differ by sort",
    false,
    Segment.equiv_mod_grout(exp, pat),
  );
  let same = (name, expected, sort) =>
    check(
      bool,
      name,
      true,
      Segment.equiv_mod_grout(
        expected,
        CanonicalCompletion.complete_items(~sort, seg).completed_seg,
      ),
    );
  same("Exp reading", exp, Exp);
  same("Pat reading after Exp", pat, Pat);
  same("Exp reading after Pat", exp, Exp);
  same("Pat reading again", pat, Pat);
};

/* a form left open takes in its level to the end of its part, here to the end of
   the program. It is completed with all of that at once, at the first reading
   and after a key in any of its lines: a key costs no more than completing the
   whole. Made from finished text, as loading an unfinished program this long
   takes seconds */
let left_open_case = (speed, n, (name, sep, open_form, line)) =>
  test_case(
    Stdlib.Printf.sprintf("a key in %s, of %d lines", name, n),
    speed,
    () => {
      let lines =
        List.init(n, ~f=k => "  " ++ line(k) ++ sep)
        @ (String.is_empty(sep) ? [] : ["  1"]);
      let completed = z => {
        let before = CanonicalCompletion.items_completed^;
        ignore(
          CanonicalCompletion.complete_items(
            ~sort=Exp,
            MakeTerm.semantic_source(z),
          ),
        );
        CanonicalCompletion.items_completed^ - before;
      };
      let act = (z, a) =>
        Option.value_exn(Deletions.perform(~root=Sort.Exp, z, a));
      let z =
        Zipper.unzip(open_form("\n" ++ String.concat(~sep="\n", lines)));
      check(int, "the first reading", 1, completed(z));
      let _: Zipper.t =
        List.fold_left(
          [1, n / 2, n],
          ~init=z,
          ~f=(z, row) => {
            let col =
              String.length(List.nth_exn(lines, row - 1))
              - String.length(sep);
            let z =
              act(
                act(z, Move(Point(Util.Point.mk(~row, ~col), None))),
                Insert("2"),
              );
            check(
              int,
              Stdlib.Printf.sprintf("a key in line %d", row),
              1,
              completed(z),
            );
            z;
          },
        );
      ();
    },
  );
let left_open = [
  (
    "a module without its `}`",
    ";",
    lines =>
      CorpusUtil.seg_of("module M = {") @ CorpusUtil.seg_of(~root=Mod, lines),
    Stdlib.Printf.sprintf("let a%d = 1"),
  ),
  (
    "an open bracket",
    " in",
    lines => CorpusUtil.seg_of("(") @ CorpusUtil.seg_of(lines),
    Stdlib.Printf.sprintf("let a%d = 1"),
  ),
  (
    "a `case` without its `end`",
    "",
    lines =>
      unclose(
        ["case", "end"],
        CorpusUtil.seg_of("case 1" ++ lines ++ "\nend"),
      ),
    Stdlib.Printf.sprintf("| %d => 1"),
  ),
];

/* the per-item caches: a live set past the bound stays cached, and
   superseded versions don't grow the bound */
let swept_live = () => {
  module Swept = Util.Swept;
  let t: Swept.t(int, int) = Swept.mk(~bound=8, ());
  let pass = () => {
    Swept.next_pass(t);
    List.fold_left(
      ~f=
        (misses, k) =>
          switch (Swept.find_opt(t, k)) {
          | Some(_) => misses
          | None =>
            Swept.replace(t, k, k);
            misses + 1;
          },
      ~init=0,
      List.init(20, ~f=k => k),
    );
  };
  check(int, "first pass fills", 20, pass());
  check(int, "second pass hits", 0, pass());
  check(bool, "the bound grew", true, t.bound > 8);
  /* a small program for long: the bound comes down again */
  for (i in 1 to 1000) {
    Swept.next_pass(t);
    Swept.replace(t, 100 + i mod 30, i);
    Swept.replace(t, 1000 + i, i);
  };
  check(bool, "the bound has a limit", true, t.bound <= 256);
};

let swept_stale = () => {
  module Swept = Util.Swept;
  let t: Swept.t(int, int) = Swept.mk(~bound=512, ());
  for (i in 1 to 1000) {
    Swept.next_pass(t);
    List.iter(
      ~f=
        k =>
          if (Option.is_none(Swept.find_opt(t, k))) {
            Swept.replace(t, k, k);
          },
      [0, 1],
    );
    /* an edit: a new version of some item */
    Swept.replace(t, 100 + i, i);
  };
  check(int, "bound kept", 512, t.bound);
  check(bool, "live kept", true, Swept.find_opt(t, 0) == Some(0));
};

/* Replay a saved program with the same IDs and freshly loaded objects. */
let cold_and_saved = (seg, check) => {
  check(seg);
  check(Segment.t_of_sexp(Segment.sexp_of_t(seg)));
};

/* Closing an earlier opener must leave the last complete item in place,
   even on a second read of the same saved IDs. */
let keeps_tail = (text, ()) => {
  let seg = Option.value_exn(CorpusUtil.typed_seg(text));
  let kept = seg => {
    let last = List.last_exn(seg);
    let whole = CanonicalCompletion.complete_segment_deep(~sort=Exp, seg);
    let result = CanonicalCompletion.complete_items(~sort=Exp, seg);
    check(
      bool,
      "we closed an opener",
      false,
      List.is_empty(result.shard_records),
    );
    check(
      bool,
      "the last digit is a separate item",
      true,
      Piece.identical(last, List.last_exn(whole.completed_seg)),
    );
    check(
      bool,
      "the last digit stays put",
      true,
      phys_equal(last, List.last_exn(result.completed_seg)),
    );
  };
  cold_and_saved(seg, kept);
  let before = CanonicalCompletion.items_completed^;
  kept(List.drop_last_exn(seg) @ CorpusUtil.seg_of("2"));
  check(
    int,
    "changing the last digit leaves the opener cached",
    before,
    CanonicalCompletion.items_completed^,
  );
};

/* The last hole and its line break can share a completion unit with
   a damaged statement. Rebuilding that statement leaves both intact. */
let kept_hole = () => {
  let seg = Option.value_exn(CorpusUtil.typed_seg("1);\n"));
  let tail = ps => List.take(List.rev(ps), 2);
  cold_and_saved(
    seg,
    seg => {
      let read = CanonicalCompletion.complete_items(~sort=Exp, seg);
      check(bool, "a final hole", true, Piece.is_grout(List.last_exn(seg)));
      check(
        bool,
        "supplied a bracket",
        false,
        List.is_empty(read.shard_records),
      );
      check(
        bool,
        "hole and line break unchanged",
        true,
        Segment.ptr_eq(tail(seg), tail(read.completed_seg)),
      );
    },
  );
};

/* A saved module still has its own pieces inside the unchanged member. */
let kept_member = (src, ()) => {
  let seg = Option.value_exn(CorpusUtil.typed_seg(src));
  let digit = s =>
    List.hd_exn(EditingPrelude.find_tiles(t => Tile.label(t) == ["1"], s));
  cold_and_saved(
    seg,
    seg => {
      let read = CanonicalCompletion.complete_items(~sort=Exp, seg);
      check(
        bool,
        "unfinished second member",
        false,
        List.is_empty(read.shard_records),
      );
      check(
        bool,
        "unchanged first member",
        true,
        phys_equal(digit(seg), digit(read.completed_seg)),
      );
    },
  );
};

let tests = (
  "CompletionItems",
  List.map(
    ~f=((name, _) as e) => test_case(name, `Quick, edge_case(e)),
    CorpusUtil.edge_programs,
  )
  @ List.concat_map(
      ~f=
        ((tag, _) as tail) =>
          List.map(
            ~f=
              keys =>
                test_case(
                  Stdlib.Printf.sprintf(
                    "open slot: %S above a %s",
                    keys,
                    tag,
                  ),
                  `Quick,
                  open_slot_case(tail, keys),
                ),
            open_slot_keys,
          ),
      open_slot_tails,
    )
  @ List.map(~f=left_open_case(`Quick, 30), left_open)
  @ List.map(~f=left_open_case(`Slow, 200), left_open)
  @ [
    test_case("memo keyed by sort", `Quick, sort_keyed_case),
    test_case("a live set past the bound stays cached", `Quick, swept_live),
    test_case("edits don't grow the bound", `Quick, swept_stale),
    /* Mega 2k and 4k repeat its shapes */
    test_case("mega-1k parity", `Slow, corpus_case("mega-1k.hz")),
    test_case(
      "typing a member into a mega-1k module",
      `Slow,
      typing_case(~root=Exp, "mega-1k.hz", 1, 1, "let q = (1 + 2"),
    ),
    test_case(
      "typing a member into a mega-1k module at a Mod root",
      `Slow,
      typing_case(~root=Mod, "mega-1k.hz", 2, 0, "let q = (1 + 2"),
    ),
  ]
  @ List.map(
      ~f=
        ((name, _, _, _) as p) =>
          test_case("per member: " ++ name, `Quick, member_case(p)),
      member_programs,
    )
  @ List.map(["(\n;1", "[1\n1;1", "let a = 1\n1;1"], ~f=text =>
      test_case(
        Printf.sprintf("unchanged tail in %S", text),
        `Quick,
        keeps_tail(text),
      )
    )
  @ [test_case("an unchanged trailing hole", `Quick, kept_hole)]
  @ List.map(["{1;(}", "module M={1;(} in 0"], ~f=src =>
      test_case("saved member in " ++ src, `Quick, kept_member(src))
    ),
);
