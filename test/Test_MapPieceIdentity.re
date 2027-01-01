/* ZipperBase.MapPiece (and Segment.map_deep) keep the pieces they do not
   change as the same objects, so layers keyed on piece identity
   (Segment.ptr_eq) see only what changed. */
open Alcotest;
open Haz3lcore;

let segment_of = (text: string): Segment.t =>
  switch (PersistentZipper.parse_text(~source="t", ~root=Exp, text)) {
  | Some(z) => Zipper.unselect_and_zip(z)
  | None => fail("did not parse")
  };

/* The last tile, depth-first: deep inside the last item. */
let rec last_tile = (seg: Segment.t): option(Tile.t) =>
  List.fold(seg, ~init=None, ~f=(acc, p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      switch (
        List.fold(t.children, ~init=None, ~f=(a, c) =>
          switch (last_tile(c)) {
          | Some(t) => Some(t)
          | None => a
          }
        )
      ) {
      | Some(inner) => Some(inner)
      | None => Some(t)
      }
    | Grout(_)
    | Projector(_)
    | Secondary(_) => acc
    }
  );

/* Replace the piece with this id by a copy: a new object, same content. */
let replace_by_copy = (id: Id.t, p: Piece.t): Segment.t =>
  switch (p) {
  | Tile(t) when Id.equal(t.id, id) => [
      Tile({
        ...t,
        id: t.id,
      }),
    ]
  | Tile(_)
  | Grout(_)
  | Projector(_)
  | Secondary(_) => [p]
  };

/* The first tile satisfying pred, depth-first, innermost first. */
let rec find_tile = (pred: Tile.t => bool, seg: Segment.t): option(Tile.t) =>
  List.find_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      switch (List.find_map(t.children, ~f=find_tile(pred))) {
      | Some(inner) => Some(inner)
      | None => pred(t) ? Some(t) : None
      }
    | Grout(_)
    | Projector(_)
    | Secondary(_) => None
    }
  );

let program = "let a = 1 in\nlet b = (2 + 3) * a in\nlet c = [a, b] in\nc";

/* ===== THE LAW =====
   The walks give what the walks they replaced give, and keep what they do not
   change. [Old] is the replaced code, from before #2671: each walk builds
   everything anew, so it is plainly right and shares nothing. */
module Old = {
  let rec map_deep = (f: Segment.t => Segment.t, seg: Segment.t): Segment.t =>
    f(seg)
    |> List.map(~f=(p: Piece.t) =>
         switch (p) {
         | Tile(t) =>
           Piece.Tile({
             ...t,
             children: List.map(~f=map_deep(f), t.children),
           })
         | Grout(_)
         | Projector(_)
         | Secondary(_) => p
         }
       );

  let of_segment = (f: Piece.t => Segment.t) =>
    map_deep(List.concat_map(~f));

  /* The walk over the zipper, where [walk] is what it does to a segment */
  let zipper = (walk: Segment.t => Segment.t, z: ZipperBase.t): ZipperBase.t => {
    let siblings = ((l, r)) => (walk(l), walk(r));
    let ancestor = (a: Ancestor.t): Ancestor.t => {
      ...a,
      children: (
        List.map(~f=walk, fst(a.children)),
        List.map(~f=walk, snd(a.children)),
      ),
    };
    {
      ...z,
      selection: {
        ...z.selection,
        content: walk(z.selection.content),
      },
      relatives: {
        ancestors:
          List.map(z.relatives.ancestors, ~f=((a, sibs)) =>
            (ancestor(a), siblings(sibs))
          ),
        siblings: siblings(z.relatives.siblings),
      },
    };
  };

  /* MapPiece.go and MapSegment.go */
  let go = f => zipper(of_segment(f));
  let go_segments = f => zipper(map_deep(f));

  let fast_local_seg = (f, id: Id.t, z: ZipperBase.t): ZipperBase.t => {
    let (l, r) = z.relatives.siblings;
    let put = (siblings): ZipperBase.t => {
      ...z,
      relatives: {
        ...z.relatives,
        siblings,
      },
    };
    let is_it = p => Id.equal(Piece.id(p), id);
    if (Option.exists(List.last(l), ~f=is_it)) {
      put((List.concat_map(~f, l), List.concat_map(~f, r)));
    } else {
      switch (r) {
      | [hd, ...tl] when is_it(hd) => put((l, f(hd) @ tl))
      | _ => go(f, z)
      };
    };
  };

  /* EditIdentity.restore */
  let restore = (before: Segment.t, after: Segment.t): Segment.t => {
    let originals = EditIdentity.index(before);
    let same = (a, b) => List.equal(phys_equal, a, b);
    let rec seg = ps => {
      let next = List.map(ps, ~f=piece);
      same(ps, next) ? ps : next;
    }
    and piece = p =>
      switch (Id.Map.find(originals, Piece.id(p)), p) {
      | (Some(old), _) when Poly.compare(old, p) == 0 => old
      | (_, Tile(t)) =>
        let children = List.map(t.children, ~f=seg);
        same(children, t.children)
          ? p
          : Tile({
              ...t,
              children,
            });
      | (_, Grout(_) | Projector(_) | Secondary(_)) => p
      };
    let next = seg(after);
    same(before, next) ? before : next;
  };
};

module Law = {
  let children = (p: Piece.t): list(Segment.t) =>
    switch (p) {
    | Tile(t) => t.children
    | Grout(_)
    | Projector(_)
    | Secondary(_) => []
    };

  /* The segments of a zipper */
  let segments = (z: ZipperBase.t): list(Segment.t) => {
    let sibs = ((l, r)) => [l, r];
    [z.selection.content]
    @ List.concat_map(z.relatives.ancestors, ~f=((a: Ancestor.t, siblings)) =>
        fst(a.children) @ snd(a.children) @ sibs(siblings)
      )
    @ sibs(z.relatives.siblings);
  };

  /* What [walk] gives, and the pieces it calls [f] on, in order */
  let visits = (walk, f) => {
    let seen = ref([]);
    let out =
      walk(p => {
        seen := [p, ...seen^];
        f(p);
      });
    (out, List.rev(seen^));
  };

  /* Structurally equal, ids and all: [Segment.equal] overlooks ids. */
  let same = (a, b) => Poly.compare(a, b) == 0;

  /* Whether [f] leaves alone the segment and all beneath it */
  let rec alone = (f, seg: Segment.t): bool =>
    List.for_all(seg, ~f=p =>
      switch (f(p)) {
      | [q] => phys_equal(p, q) && alone_beneath(f, p)
      | _ => false
      }
    )
  and alone_beneath = (f, p) => List.for_all(children(p), ~f=alone(f));

  /* Whether [out], made of [seg] with [f], has the same objects where [f]
     changes nothing. [is_kept] says when a segment is the same. */
  let rec keeps = (~is_kept=phys_equal, f, seg: Segment.t, out): bool =>
    alone(f, seg)
      ? is_kept(seg, out)
      : {
        let rec go = (seg: Segment.t, out: Segment.t) =>
          switch (seg) {
          | [] => List.is_empty(out)
          | [p, ...seg] =>
            let qs = f(p);
            let (mine, rest) = List.split_n(out, List.length(qs));
            List.equal(keeps_piece(~is_kept, f, p), qs, mine)
            && go(seg, rest);
          };
        go(seg, out);
      }
  /* [q] is one of the pieces that [f] gave for [p], and [o] is in its place. */
  and keeps_piece = (~is_kept, f, p, q, o) =>
    phys_equal(p, q) && alone_beneath(f, q)
      ? phys_equal(q, o)
      : List.equal(keeps(~is_kept, f), children(q), children(o));

  /* The same of a zipper and all its parts */
  let keeps_zipper = (f, z: ZipperBase.t, out: ZipperBase.t): bool => {
    let part = (segs, a, b) =>
      !List.for_all(segs, ~f=alone(f)) || phys_equal(a, b);
    let sibs = ((l, r)) => [l, r];
    let kids = (a: Ancestor.t) => fst(a.children) @ snd(a.children);
    let gen = ((a, s)) => kids(a) @ sibs(s);
    let (rel, rel') = (z.relatives, out.relatives);
    List.equal(keeps(f), segments(z), segments(out))
    && part(segments(z), z, out)
    && part([z.selection.content], z.selection, out.selection)
    && part(
         List.concat_map(rel.ancestors, ~f=gen) @ sibs(rel.siblings),
         rel,
         rel',
       )
    && part(sibs(rel.siblings), rel.siblings, rel'.siblings)
    && part(
         List.concat_map(rel.ancestors, ~f=gen),
         rel.ancestors,
         rel'.ancestors,
       )
    && List.equal(
         ((a: Ancestor.t, s) as g, (a': Ancestor.t, s') as g') =>
           part(gen(g), g, g')
           && part(kids(a), a, a')
           && part(kids(a), a.children, a'.children)
           && part(fst(a.children), fst(a.children), fst(a'.children))
           && part(snd(a.children), snd(a.children), snd(a'.children))
           && part(sibs(s), s, s'),
         rel.ancestors,
         rel'.ancestors,
       );
  };
};

/* A program and what is done to it. Any numbers do, as each is taken modulo
   the number of choices there are. */
module Case = {
  type t = {
    text: string,
    /* tokens from the program's end to the caret */
    left: int,
    edits: list(int),
    /* pieces under projectors, pieces selected, and the piece to change */
    picks: (int, int, int),
  };

  /* The generator of deep programs takes seconds to build, on its first use. */
  let fuel = QuickAndSlow.is_quick_run ? Some(2) : None;
  let texts =
    QCheck.Gen.(
      oneof_weighted([
        (
          3,
          map(
            Test_ParserPieces.exp_text,
            Test_ParserPieces.arb_exp_text(~fuel?, ()).gen,
          ),
        ),
        (1, oneof_list(List.map(Test_Editing.unfinished_forms, ~f=fst))),
      ])
    );

  let print = ({ text, left, edits, picks: (p, s, t) }) =>
    Printf.sprintf(
      "`%s`, left %d, edits [%s], picks (%d, %d, %d)",
      text,
      left,
      String.concat(~sep="; ", List.map(edits, ~f=Int.to_string)),
      p,
      s,
      t,
    );

  let arb = {
    let shrink = c =>
      QCheck.Iter.(
        append(
          map(
            edits =>
              {
                ...c,
                edits,
              },
            QCheck.Shrink.list(c.edits),
          ),
          map(
            left =>
              {
                ...c,
                left,
              },
            QCheck.Shrink.int(c.left),
          ),
        )
      );
    let n = QCheck.Gen.int_bound(1000000);
    QCheck.make(
      ~print,
      ~shrink,
      QCheck.Gen.(
        map2(
          (text, (left, edits, picks)) =>
            {
              text,
              left,
              edits,
              picks,
            },
          texts,
          triple(
            int_bound(40),
            list_size(int_bound(4), n),
            triple(n, n, n),
          ),
        )
      ),
    );
  };

  let rec pieces = (seg: Segment.t): Segment.t =>
    List.concat_map(seg, ~f=p =>
      [p, ...List.concat_map(Law.children(p), ~f=pieces)]
    );
  let pick = (n, xs) => List.nth(xs, n mod max(1, List.length(xs)));

  let try_ = (f, z) => Option.value(f(z), ~default=z);
  let times = (n, f, z) =>
    List.fold(List.init(n, ~f=Fn.id), ~init=z, ~f=(z, _) => f(z));

  let edit = (z, n): Zipper.t => {
    let k = n / 6;
    switch (n mod 6) {
    | 0
    | 1 => try_(Move.by_char(k mod 2 == 0 ? Left : Right), z)
    | 2 => try_(Move.by_token(k mod 2 == 0 ? Left : Right), z)
    | 3
    | 4 =>
      /* A raw deletion can leave an operator without its operand. Settle
         the edit before the next action reads the term. */
      let dir: Util.Direction.t = k mod 2 == 0 ? Left : Right;
      Test_RoundtripFuzz.apply(z, Destruct(Local(dir, ByToken)));
    | _ => Test_RoundtripFuzz.apply(z, Test_RoundtripFuzz.action_of(k))
    };
  };

  let zipper =
      ({ text, left, edits, picks: (under, selected, _) }): Zipper.t => {
    let z = Option.value_exn(Parser.to_zipper(~root=Exp, text));
    let z = times(left, try_(Move.by_token(Left)), z);
    let z = List.fold(edits, ~init=z, ~f=edit);
    let z =
      times(
        selected mod 6,
        try_(Zipper.select(selected / 6 mod 2 == 0 ? Left : Right)),
        z,
      );
    /* none, one or two projectors, half of them beside the caret */
    let project = (z, n) => {
      let (l, r) = z.ZipperBase.relatives.siblings;
      let beside = Option.to_list(List.last(l)) @ List.take(r, 1);
      let all = List.concat_map(Law.segments(z), ~f=pieces);
      let under = pick(n / 2, n mod 2 == 0 ? beside : all);
      Old.go(
        (p: Piece.t) =>
          switch (p) {
          | Tile(_) when Option.exists(under, ~f=phys_equal(p)) => [
              Projector(ProjectorCore.mk(Fold, p, "")),
            ]
          | Tile(_)
          | Grout(_)
          | Projector(_)
          | Secondary(_) => [p]
          },
        z,
      );
    };
    List.fold(
      List.take([under / 3, under / 7], under mod 3),
      ~init=z,
      ~f=project,
    );
  };

  let with_id = (id, p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      Tile({
        ...t,
        id,
      })
    | Grout(g) =>
      Grout({
        ...g,
        id,
      })
    | Projector(pr) =>
      Projector({
        ...pr,
        id,
      })
    | Secondary(s) =>
      Secondary({
        ...s,
        id,
      })
    };
  let copy = p => with_id(Piece.id(p), p);
  let same_kind = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(_), Tile(_))
    | (Grout(_), Grout(_))
    | (Projector(_), Projector(_))
    | (Secondary(_), Secondary(_)) => true
    | (Tile(_) | Grout(_) | Projector(_) | Secondary(_), _) => false
    };

  /* The updates. Each gives the same objects whenever it is asked. */
  let updates = (target: Piece.t): list((string, Piece.t => Segment.t)) => {
    let id = Id.mk();
    let space = Piece.Secondary(Secondary.mk_space(Id.mk()));
    let at_target = (qs, p) => phys_equal(p, target) ? qs : [p];
    let changed = with_id(id, target);
    /* The new piece may hold new children, and those are walked too. */
    let with_more: Piece.t =
      switch (target) {
      | Tile(t) =>
        Tile({
          ...t,
          children: List.map(t.children, ~f=c => [space, ...c]),
        })
      | Grout(_)
      | Projector(_)
      | Secondary(_) => changed
      };
    [
      ("the identity", p => [p]),
      ("an equal copy", at_target([copy(target)])),
      ("another id", at_target([changed])),
      ("more in its children", at_target([with_more])),
      ("several for one", at_target([target, space, changed])),
      ("none for one", at_target([])),
      (
        "another id for a kind",
        p => [same_kind(p, target) ? with_id(id, p) : p],
      ),
      ("none for a kind", p => same_kind(p, target) ? [] : [p]),
    ];
  };
};

/* [ProjectorPerform.update], the one caller of the update beside the caret,
   changes only the piece with the id it names, so trying it on that piece
   alone gives what trying it on all siblings gave. */
let projector_update_is_as_before = (z: ZipperBase.t, p: Piece.t): bool =>
  switch (p) {
  | Projector({ id, _ }) =>
    let change = (pr: Base.projector) => {
      ...pr,
      model: "changed",
    };
    let update = (p: Piece.t): Segment.t =>
      switch (p) {
      | Projector(pr) when Id.equal(pr.id, id) => [Projector(change(pr))]
      | Tile(_)
      | Grout(_)
      | Projector(_)
      | Secondary(_) => [p]
      };
    Law.same(
      Old.fast_local_seg(update, id, z),
      ProjectorPerform.update(change, id, z),
    );
  | Tile(_)
  | Grout(_)
  | Secondary(_) => true
  };

/* What the law says of one case: the first thing that is wrong. */
let wrong_in = (z: ZipperBase.t, target: Piece.t): option(string) => {
  open Law;
  let seg = Zipper.zip(z);
  let (l, r) = z.relatives.siblings;
  let left = List.last(l);
  let right = List.hd(r);
  let has_shared_ids =
    Case.pieces(seg)
    |> List.map(~f=Piece.id)
    |> List.contains_dup(~compare=Id.compare);
  List.find_map(
    Case.updates(target),
    ~f=((name, f)) => {
      let (go, go_visits) = visits(ZipperBase.MapPiece.go(_, z), f);
      let (old_go, old_go_visits) = visits(Old.go(_, z), f);
      let (out, seg_visits) =
        visits(ZipperBase.MapPiece.of_segment(_, seg), f);
      let (old_out, old_seg_visits) = visits(Old.of_segment(_, seg), f);

      /* [f] of each piece on its own, and a transform that needs to see the
         whole segment */
      let by_piece = List.concat_map(~f);
      let turned = s => List.rev(by_piece(s));
      let go_segments = ZipperBase.MapSegment.go(_, z);

      /* Beside the caret the update used to be tried on all siblings, and is
         now on the neighbour alone. */
      let beside = (p: option(Piece.t)) => {
        let id = Piece.id(Option.value(p, ~default=target));
        let is_it = Option.exists(~f=n => Id.equal(Piece.id(n), id));
        let next = is_it(left) ? left : is_it(right) ? right : None;
        let f =
          switch (next) {
          | Some(n) => (p => phys_equal(p, n) ? f(p) : [p])
          | None => f
          };
        let old = Old.fast_local_seg(f, id, z);
        let out = ZipperBase.MapPiece.fast_local_seg(f, id, z);
        let sibs = out.relatives.siblings;
        let all_kept = List.equal(phys_equal);
        let is_left = is_it(left);
        [
          ("the same result beside the caret", same(old, out)),
          (
            "objects kept beside the caret",
            switch (next) {
            | None => keeps_zipper(f, z, out)
            | Some(n) =>
              all_kept(f(n), [n])
                ? phys_equal(z, out)
                : phys_equal(z.selection, out.selection)
                  && phys_equal(
                       z.relatives.ancestors,
                       out.relatives.ancestors,
                     )
                  && (
                    is_left
                      ? phys_equal(r, snd(sibs))
                        && all_kept(
                             List.drop_last_exn(l),
                             List.take(fst(sibs), List.length(l) - 1),
                           )
                      : phys_equal(l, fst(sibs))
                        && all_kept(
                             List.drop(r, 1),
                             List.drop(snd(sibs), List.length(f(n))),
                           )
                  )
            },
          ),
        ];
      };

      let sorted = List.sort(~compare=Poly.compare);
      let restored = EditIdentity.restore(seg, old_out);
      [
        ("the same result of go", same(old_go, go)),
        ("the same result of of_segment", same(old_out, out)),
        (
          "the same result of MapSegment.go",
          same(Old.go_segments(by_piece, z), go_segments(by_piece)),
        ),
        (
          "the same result of MapSegment.go, turned",
          same(Old.go_segments(turned, z), go_segments(turned)),
        ),
        ("objects kept by go", keeps_zipper(f, z, go)),
        (
          "objects kept by MapSegment.go",
          keeps_zipper(f, z, go_segments(by_piece)),
        ),
        ("objects kept by of_segment", keeps(f, seg, out)),
        ("the order of of_segment", same(old_seg_visits, seg_visits)),
        /* The parts of the zipper may be walked in any order. */
        (
          "the same pieces visited by go",
          same(sorted(old_go_visits), sorted(go_visits)),
        ),
        (
          "the same result of restore",
          same(old_out, restored)
          && same(Old.restore(seg, old_out), restored),
        ),
        (
          "the segment itself from restore when nothing changed",
          has_shared_ids || !same(seg, old_out) || phys_equal(seg, restored),
        ),
        (
          "objects kept by restore",
          /* It finds a piece by its id, which the parts of a tile that the
             selection cuts have in common. */
          has_shared_ids
          || keeps(~is_kept=List.equal(phys_equal), f, seg, restored),
        ),
      ]
      @ List.concat_map([left, right, Some(target)], ~f=beside)
      |> List.find(~f=((_, holds)) => !holds)
      |> Option.map(~f=((what, _)) => what ++ ", with " ++ name);
    },
  );
};

/* As in Test_LabelSoundness, an ordinary run tries few cases and the nightly
   one multiplies them (QCHECK_LONG). It also fails if hardly any case has what
   makes a zipper more than a list of whole tiles. */
let law = {
  let is_projector = (p: Piece.t) =>
    switch (p) {
    | Projector(_) => true
    | Tile(_)
    | Grout(_)
    | Secondary(_) => false
    };
  let tried = ref(0);
  let seen = Hashtbl.create((module String));
  let (name, speed, run) =
    QCheck_alcotest.to_alcotest(
      ~speed_level=`Quick,
      QCheck.Test.make(
        ~name="the walks give what the old ones gave, and keep the rest",
        ~count=30,
        Case.arb,
        case => {
          let z = Case.zipper(case);
          let all = List.concat_map(Law.segments(z), ~f=Case.pieces);
          let (_, _, n) = case.picks;
          let tiles =
            List.filter(all, ~f=p => Option.is_some(Piece.is_tile(p)));
          /* mostly a tile, at any depth */
          switch (
            Case.pick(
              n / 4,
              n mod 4 == 0 || List.is_empty(tiles) ? all : tiles,
            )
          ) {
          | None => true
          | Some(target) =>
            Int.incr(tried);
            let has = (what, it) => it ? Hashtbl.incr(seen, what) : ();
            has(
              "a caret inside a tile",
              !List.is_empty(z.relatives.ancestors),
            );
            has("a selection", !List.is_empty(z.selection.content));
            has("a projector", List.exists(all, ~f=is_projector));
            has(
              "an unfinished form",
              !Segment.deep_tile_complete(Zipper.zip(z)),
            );
            switch (wrong_in(z, target)) {
            | None => List.for_all(all, ~f=projector_update_is_as_before(z))
            | Some(what) =>
              QCheck.Test.fail_reportf(
                "%s, at `%s` in `%s`",
                what,
                EditingPrelude.print_seg([target]),
                EditingPrelude.print_seg(Zipper.zip(z)),
              )
            };
          };
        },
      ),
    );
  test_case(
    name,
    speed,
    () => {
      run();
      List.iter(
        [
          "a caret inside a tile",
          "a selection",
          "a projector",
          "an unfinished form",
        ],
        ~f=what => {
          let n = Hashtbl.find(seen, what) |> Option.value(~default=0);
          Printf.printf("%d of %d cases have %s\n", n, tried^, what);
          check(bool, "enough cases have " ++ what, true, n * 20 >= tried^);
        },
      );
    },
  );
};

/* Reusing a child gives exactly what a fresh walk gives, down to ids and
   owed spaces, without consulting a single tile's mold again. */
let reuses_grouted_child = case => {
  let inside = child => List.hd_exn(Segment.inner_regrout([child]));
  let child = inside(Zipper.zip(Case.zipper(case)));
  let before = TypingWork.total^;
  let again = inside(child);
  let work = TypingWork.total^ - before;
  let fresh = inside(Old.map_deep(Fn.id, child));
  (
    Poly.equal(again, fresh)
    || QCheck.Test.fail_report("reuses_grouted_child: different pieces")
  )
  && (
    phys_equal(child, again)
    || QCheck.Test.fail_report("reuses_grouted_child: rebuilt the child")
  )
  && (
    work == 0
    || QCheck.Test.fail_reportf("reuses_grouted_child: %d extra visits", work)
  );
};

let regrout_law =
  QuickAndSlow.law(
    ~quick=5,
    ~count=100,
    "a grouted child agrees with a fresh walk and costs no tile visits",
    Case.arb,
    reuses_grouted_child,
  );

let tests = (
  "MapPieceIdentity",
  [
    law,
    test_case(
      "only a regrouted child can be reused",
      `Quick,
      () => {
        let inside = (~deep=?, ~protect=?, child) =>
          switch (
            Segment.regrout(
              ~deep?,
              ~protect?,
              Nib.Shape.(concave(), concave()),
              [Piece.mk_tile(Form.parens_form(Exp), [child])],
            )
          ) {
          | [Tile({ children: [child], _ })] => child
          /* Regrouting preserves the enclosing tile and its arity, so
             no other kind of piece can replace it here. */
          | _ => fail("expected parentheses")
          };
        let hole = child => List.hd_exn(Segment.convex_grout(child)).id;
        let blank = [Piece.mk_secondary(Id.mk(), Token.space)];
        check(
          bool,
          "shallow pass leaves the child alone",
          true,
          phys_equal(blank, inside(~deep=false, blank)),
        );
        let child = inside(blank);
        check(bool, "same child", true, phys_equal(child, inside(child)));
        check(
          bool,
          "fresh hole",
          false,
          Id.equal(hole(child), hole(inside(blank))),
        );
        let filled = segment_of("1") @ child;
        let pinned = inside(~protect=Id.equal(hole(child)), filled);
        check(
          bool,
          "pin keeps the operand",
          true,
          Id.equal(hole(child), hole(pinned)),
        );
        check(
          int,
          "removing the pin releases the operand",
          0,
          List.length(Segment.convex_grout(inside(pinned))),
        );
        check(
          int,
          "hole filled",
          0,
          List.length(Segment.convex_grout(inside(filled))),
        );
      },
    ),
    test_case(
      "the generator can delete the head of a list and retype it",
      `Quick,
      () => {
        let z =
          Case.zipper({
            text: "_:: c",
            left: 4,
            edits: [9, 845], /* delete right, then type 2 */
            picks: (0, 0, 0),
          });
        check(
          string,
          "replaced head",
          "2:: c",
          EditingPrelude.print_seg(Zipper.zip(z)),
        );
      },
    ),
    test_case(
      "delete the only operand and move",
      `Quick,
      () => {
        /* In the walk, 3 deletes the token to the left. The next editor
           action needs the hole that took its place. */
        let z = Case.edit(Test_Editing.parse_zipper("1¦"), 3);
        let z = Test_RoundtripFuzz.apply(z, Move(Local(Left, ByChar)));
        check(string, "the empty program", "¦?", Test_Editing.printer(z));
      },
    ),
    test_case(
      "one tile changed: only the piece holding it changes",
      `Quick,
      () => {
        let seg = segment_of(program);
        let target =
          switch (last_tile(seg)) {
          | Some(t) => t.id
          | None => fail("no tile")
          };
        let out =
          ZipperBase.MapPiece.of_segment(replace_by_copy(target), seg);
        check(bool, "the segment changed", false, phys_equal(out, seg));
        /* Exactly the top-level piece holding the target changed; every
           piece before and after it is the same object. */
        let holds_target = (p: Piece.t) =>
          Option.is_some(
            find_tile((t: Tile.t) => Id.equal(t.id, target), [p]),
          );
        let changed =
          switch (List.findi(seg, ~f=(_, p) => holds_target(p))) {
          | Some((i, _)) => i
          | None => fail("no top-level piece holds the target")
          };
        List.iteri(List.zip_exn(out, seg), ~f=(i, (a, b)) =>
          check(
            bool,
            Printf.sprintf(
              "top-level piece %d kept iff not the changed one",
              i,
            ),
            i != changed,
            phys_equal(a, b),
          )
        );
      },
    ),
    test_case(
      "go inside parentheses: no change keeps the zipper itself",
      `Quick,
      () => {
        let z = Test_TabDispatch.padding_zipper("let a = (1 + ¦2) in a");
        check(
          bool,
          "the caret is inside some tile",
          false,
          List.is_empty(z.relatives.ancestors),
        );
        check(
          bool,
          "same zipper",
          true,
          phys_equal(ZipperBase.MapPiece.go(p => [p], z), z),
        );
      },
    ),
    test_case(
      "Segment.map_deep changing one inner tile keeps everything else",
      `Quick,
      () => {
        let seg = segment_of(program);
        let find = (lbl, seg) =>
          switch (
            find_tile(
              t => List.equal(String.equal, Tile.label(t), lbl),
              seg,
            )
          ) {
          | Some(t) => t
          | None => fail("no tile " ++ String.concat(~sep=" ", lbl))
          };
        /* The `2` inside `(2 + 3)`, in the second let's definition. */
        let two = find(["2"], seg);
        let three = find(["3"], seg);
        /* A transform that copies the `2` tile wherever it sits; it
           returns a fresh list for every segment. */
        let out =
          Segment.map_deep(
            s => List.concat_map(s, ~f=replace_by_copy(two.id)),
            seg,
          );
        check(bool, "the segment changed", false, phys_equal(out, seg));
        let holds_two = (p: Piece.t) =>
          Option.is_some(
            find_tile((t: Tile.t) => Id.equal(t.id, two.id), [p]),
          );
        let changed =
          switch (List.findi(seg, ~f=(_, p) => holds_two(p))) {
          | Some((i, _)) => i
          | None => fail("no top-level piece holds the 2")
          };
        List.iteri(List.zip_exn(out, seg), ~f=(i, (a, b)) =>
          check(
            bool,
            Printf.sprintf(
              "top-level piece %d kept iff not the changed one",
              i,
            ),
            i != changed,
            phys_equal(a, b),
          )
        );
        check(
          bool,
          "the 2 is a new object",
          false,
          phys_equal(find(["2"], out), two),
        );
        check(
          bool,
          "its sibling 3 is the same object",
          true,
          phys_equal(find(["3"], out), three),
        );
        let let_b = find(["let", "=", "in"], [List.nth_exn(seg, changed)]);
        let let_b' =
          find(["let", "=", "in"], [List.nth_exn(out, changed)]);
        check(
          bool,
          "the let's pattern child is the same object",
          true,
          phys_equal(
            List.nth_exn(let_b'.children, 0),
            List.nth_exn(let_b.children, 0),
          ),
        );
        check(
          bool,
          "the let's definition child changed",
          false,
          phys_equal(
            List.nth_exn(let_b'.children, 1),
            List.nth_exn(let_b.children, 1),
          ),
        );
      },
    ),
  ]
  @ regrout_law,
);
