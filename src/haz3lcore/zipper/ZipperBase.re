open Util;
open Poly;

include CaretBase;

[@deriving (show({with_path: false}), sexp, yojson, eq)]
type caret = CaretBase.t;

/* Refractor state extracted to Refractors.re - see state location docs there */
module Refractor = Refractors;

// shards may appear in the selection or siblings; "missing" shards
// (the derived missing-shard set) are those an incomplete tile still lacks
[@deriving (show({with_path: false}), sexp, yojson, eq)]
type t = {
  selection: Selection.t,
  relatives: Relatives.t,
  caret,
  /* Like projectors but not replacing syntax */
  refractors: Refractor.t,
};

let update_refractors = (z: t, f: Refractor.t => Refractor.t): t => {
  ...z,
  refractors: f(z.refractors),
};

let update_manuals = (f, z: t): t => {
  ...z,
  refractors: {
    ...z.refractors,
    manuals: f(z.refractors.manuals),
  },
};

let add_manual = (~model=?, id: Id.t, kind: ProjectorCore.Kind.t, z: t): t =>
  /* Drop any existing entry for this id first: `manuals` is consumed both
   * as an assoc list (first match wins) and via Id.Map.of_list (last
   * wins), so a duplicate makes logic and rendering disagree. */
  update_manuals(
    x =>
      [
        (id, Refractors.mk_entry(~model?, kind)),
        ...List.filter(~f=((id', _)) => id' != id, x),
      ],
    z,
  );

let update_ephemerals = (f, z: t): t => {
  ...z,
  refractors: {
    ...z.refractors,
    multis: {
      ...z.refractors.multis,
      ephemerals: f(z.refractors.multis.ephemerals),
    },
  },
};

let update_suppressed = (f, z: t): t => {
  ...z,
  refractors: {
    ...z.refractors,
    multis: {
      ...z.refractors.multis,
      suppressed: f(z.refractors.multis.suppressed),
    },
  },
};

let update_refractor =
    (
      id: Id.t,
      f: option(Refractors.entry) => option(Refractors.entry),
      z: t,
    )
    : t =>
  z
  |> update_manuals(map => ListUtil.assoc_update(id, f, map))
  |> update_ephemerals(map => Id.Map.change(map, id, ~f));

let update_relatives = (f: Relatives.t => Relatives.t, z: t): t => {
  ...z,
  relatives: f(z.relatives),
};

let update_siblings: (Siblings.t => Siblings.t, t) => t =
  f =>
    update_relatives(rs =>
      {
        ...rs,
        siblings: f(rs.siblings),
      }
    );

let put_siblings = (siblings, z: t): t => update_siblings(_ => siblings, z);

let parent = (z: t): option(Piece.t) =>
  Relatives.parent(~sel=z.selection.content, z.relatives);

let sibs_with_sel =
    (
      {
        selection: {content, focus, _},
        relatives: {siblings: (l_sibs, r_sibs), _},
        _,
      }: t,
    )
    : Siblings.t =>
  switch (focus) {
  | Left => (l_sibs, content @ r_sibs)
  | Right => (l_sibs @ content, r_sibs)
  };

module MapPiece = {
  type updater = Piece.t => Segment.t;

  /* Identity-preserving: every layer (segment, piece, tile, siblings,
     ancestor, generation, ancestors, selection, zipper) with nothing changed
     beneath it comes back as the same object. A projector update away from
     the caret (ProjectorPerform.update, through fast_local_seg's general
     case) walks the whole zipper, and rebuilding every tile it passed made
     the whole program new objects, for the copy and for every layer
     downstream that keys on piece identity (Segment.ptr_eq).

     Contract for updaters: return [p] itself (the same object) for a piece
     you leave alone; an equal-but-fresh copy counts as a change, which is
     safe but loses the sharing. Order: the pass is depth first and
     interleaved, f(p0), then p0's children, then f(p1), and so on, so an
     updater must not depend on seeing every piece of a segment before any
     recursion into children. */

  /* xs itself when ys (a map over xs) holds the same objects, else ys. */
  let keep_if_same = (xs: list('a), ys: list('a)): list('a) =>
    List.for_all2_exn(~f=phys_equal, xs, ys) ? xs : ys;

  let rec of_segment = (f: updater, seg: Segment.t): Segment.t => {
    let map_rest = rest =>
      List.concat_map(~f=p => List.map(~f=of_piece(f), f(p)), rest);
    /* Walk without allocating while nothing changes; on the first change,
       copy the i untouched pieces before it and map the rest. */
    let rec scan = (i, rest) =>
      switch (rest) {
      | [] => seg
      | [p, ...tl] =>
        switch (f(p)) {
        | [q] when phys_equal(q, p) =>
          let p' = of_piece(f, p);
          if (phys_equal(p', p)) {
            scan(i + 1, tl);
          } else {
            let tl' = map_rest(tl);
            List.take(seg, i) @ [p', ...tl'];
          };
        | ps =>
          let ps' = List.map(~f=of_piece(f), ps);
          let tl' = map_rest(tl);
          List.take(seg, i) @ ps' @ tl';
        }
      };
    scan(0, seg);
  }
  and of_piece = (f: updater, piece: Piece.t): Piece.t => {
    switch (piece) {
    | Tile(t) =>
      let t' = of_tile(f, t);
      phys_equal(t', t) ? piece : Tile(t');
    | Grout(_)
    | Projector(_)
    | Secondary(_) => piece
    };
  }
  and of_tile = (f: updater, t: Tile.t): Tile.t => {
    let children = of_segments(f, t.children);
    phys_equal(children, t.children)
      ? t
      : {
        ...t,
        children,
      };
  }
  and of_segments = (f: updater, segs: list(Segment.t)): list(Segment.t) =>
    keep_if_same(segs, List.map(~f=of_segment(f), segs));

  let of_siblings = (f: updater, (l, r) as sibs: Siblings.t): Siblings.t => {
    let l' = of_segment(f, l);
    let r' = of_segment(f, r);
    phys_equal(l', l) && phys_equal(r', r) ? sibs : (l', r');
  };

  let of_ancestor = (f: updater, ancestor: Ancestor.t): Ancestor.t => {
    let (l, r) = ancestor.children;
    let l' = of_segments(f, l);
    let r' = of_segments(f, r);
    phys_equal(l', l) && phys_equal(r', r)
      ? ancestor
      : {
        ...ancestor,
        children: (l', r'),
      };
  };

  let of_generation =
      (f: updater, (a, sibs) as generation: Ancestors.generation)
      : Ancestors.generation => {
    let a' = of_ancestor(f, a);
    let sibs' = of_siblings(f, sibs);
    phys_equal(a', a) && phys_equal(sibs', sibs) ? generation : (a', sibs');
  };

  let of_ancestors = (f: updater, ancestors: Ancestors.t): Ancestors.t =>
    keep_if_same(ancestors, List.map(~f=of_generation(f), ancestors));

  let of_selection = (f: updater, selection: Selection.t): Selection.t => {
    let content = of_segment(f, selection.content);
    phys_equal(content, selection.content)
      ? selection
      : {
        ...selection,
        content,
      };
  };

  /* Maps the updater over all pieces in the zipper
   * (that are not currently unzipped) */
  let go = (f: updater, z: t): t => {
    let selection = of_selection(f, z.selection);
    let ancestors = of_ancestors(f, z.relatives.ancestors);
    let siblings = of_siblings(f, z.relatives.siblings);
    phys_equal(selection, z.selection)
    && phys_equal(ancestors, z.relatives.ancestors)
    && phys_equal(siblings, z.relatives.siblings)
      ? z
      : {
        ...z,
        selection,
        relatives: {
          ancestors,
          siblings,
        },
      };
  };

  let sib_has_id = (get, z: t, id: Id.t): bool => {
    switch (z.relatives.siblings |> get) {
    | Some(l) => Piece.id(l) == id
    | _ => false
    };
  };

  let left_sib_has_id = sib_has_id(Siblings.neighbor(Left));

  let right_sib_has_id = sib_has_id(Siblings.neighbor(Right));

  let update_left_sib = (f: Piece.t => Segment.t, z: t) => {
    let (l, r) = z.relatives.siblings;
    switch (ListUtil.split_last_opt(l)) {
    | Some((l', last)) => put_siblings((l' @ f(last), r), z)
    | None => z
    };
  };

  let update_right_sib = (f: Piece.t => Segment.t, z: t) => {
    let sibs =
      switch (z.relatives.siblings) {
      | (l, [hd, ...tl]) => (l, f(hd) @ tl)
      | sibs => sibs
      };
    put_siblings(sibs, z);
  };

  let fast_local_seg = (f: Piece.t => Segment.t, id: Id.t, z: t): t =>
    /* This applies the function to the piece in the zipper having id id, and
     * then replaces the id of the resulting piece with the idea of the old
     * piece, ensuring that the root id remains stable. This function assumes
     * the cursor is not inside the piece to be updated. When the piece is
     * directly to the left or right of the cursor there is no deep walk
     * (shallow O(|siblings|) on the left, since the last left sibling is at
     * the end of the list); otherwise it is O(|zipper|) */
    if (left_sib_has_id(z, id)) {
      update_left_sib(f, z);
    } else if (right_sib_has_id(z, id)) {
      update_right_sib(f, z);
    } else {
      go(f, z);
    };
};

/* Like MapPiece but for segment-level transformations.
   Useful when you need to see/modify sequences of pieces together
   (e.g., linebreak followed by spaces for indentation). */
module MapSegment = {
  type updater = Segment.t => Segment.t;

  let of_segment = (f: updater, seg: Segment.t): Segment.t =>
    Segment.map_deep(f, seg);

  let of_siblings = (f: updater, sibs: Siblings.t): Siblings.t => (
    of_segment(f, fst(sibs)),
    of_segment(f, snd(sibs)),
  );

  let of_ancestor = (f: updater, ancestor: Ancestor.t): Ancestor.t => {
    {
      ...ancestor,
      children: (
        List.map(~f=of_segment(f), fst(ancestor.children)),
        List.map(~f=of_segment(f), snd(ancestor.children)),
      ),
    };
  };

  let of_generation =
      (f: updater, generation: Ancestors.generation): Ancestors.generation => (
    of_ancestor(f, fst(generation)),
    of_siblings(f, snd(generation)),
  );

  let of_ancestors = (f: updater, ancestors: Ancestors.t): Ancestors.t =>
    List.map(~f=of_generation(f), ancestors);

  let of_selection = (f: updater, selection: Selection.t): Selection.t => {
    {
      ...selection,
      content: of_segment(f, selection.content),
    };
  };

  /* Maps the updater over all segments in the zipper */
  let go = (f: updater, z: t): t => {
    ...z,
    selection: of_selection(f, z.selection),
    relatives: {
      ancestors: of_ancestors(f, z.relatives.ancestors),
      siblings: of_siblings(f, z.relatives.siblings),
    },
  };
};
