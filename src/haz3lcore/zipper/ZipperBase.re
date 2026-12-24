open Util;
open Poly;

include CaretBase;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type caret = CaretBase.t;

/* Refractor state extracted to Refractors.re - see state location docs there */
module Refractor = Refractors;

// shards may appear in the selection or siblings; "missing" shards
// (the derived missing-shard set) are those an incomplete tile still lacks
[@deriving (show({ with_path: false }), sexp, yojson, eq)]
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

let update_siblings: (Siblings.t => Siblings.t, t) => t = f =>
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
        selection: { content, focus, _ },
        relatives: { siblings: (l_sibs, r_sibs), _ },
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

  /* Identity-preserving: anything with nothing changed beneath it (a piece,
     segment or tile, and each part of the zipper up to the zipper itself)
     comes back as the same object, so layers that key on piece identity
     (Segment.ptr_eq) see only what the updater actually changed.

     Contract for updaters: return [p] itself (the same object) for a piece
     you leave alone; an equal-but-fresh copy counts as a change, which is
     safe but loses the sharing. Order: the pass is depth first and
     interleaved, f(p0), then the children of the pieces f(p0) returned,
     then f(p1), and so on, so an updater must not depend on seeing every
     piece of a segment before any recursion into children. */
  let rec of_segment = (f: updater, seg: Segment.t): Segment.t => {
    let out =
      List.concat_map(seg, ~f=p =>
        switch (f(p)) {
        /* one piece, unchanged beneath: reuse the updater's list */
        | [q] as qs =>
          let q' = of_piece(f, q);
          phys_equal(q', q) ? qs : [q'];
        | qs => List.map(qs, ~f=of_piece(f))
        }
      );
    Segment.ptr_eq(out, seg) ? seg : out;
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
  and of_tile = (f: updater, t: Tile.t): Tile.t =>
    switch (t.children) {
    | [] => t
    | [_, ..._] => Tile.map_children(of_segment(f), t)
    };

  /* The zipper's records, tuples and lists below follow the same rule: keep
     the object when each of its parts comes back as the same object. */
  let keep_list = (f: 'a => 'a, xs: list('a)): list('a) => {
    let ys = List.map(xs, ~f);
    List.for_all2_exn(ys, xs, ~f=phys_equal) ? xs : ys;
  };

  let keep_pair =
      (f: 'a => 'a, g: 'b => 'b, (a, b) as pair: ('a, 'b)): ('a, 'b) => {
    let a' = f(a);
    let b' = g(b);
    phys_equal(a', a) && phys_equal(b', b) ? pair : (a', b');
  };

  let of_siblings = (f: updater, sibs: Siblings.t): Siblings.t =>
    keep_pair(of_segment(f), of_segment(f), sibs);

  let of_ancestor = (f: updater, ancestor: Ancestor.t): Ancestor.t => {
    let children =
      keep_pair(
        keep_list(of_segment(f)),
        keep_list(of_segment(f)),
        ancestor.children,
      );
    phys_equal(children, ancestor.children)
      ? ancestor
      : {
        ...ancestor,
        children,
      };
  };

  let of_generation =
      (f: updater, generation: Ancestors.generation): Ancestors.generation =>
    keep_pair(of_ancestor(f), of_siblings(f), generation);

  let of_ancestors = (f: updater, ancestors: Ancestors.t): Ancestors.t =>
    keep_list(of_generation(f), ancestors);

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
    let relatives: Relatives.t =
      phys_equal(ancestors, z.relatives.ancestors)
      && phys_equal(siblings, z.relatives.siblings)
        ? z.relatives
        : {
          ancestors,
          siblings,
        };
    phys_equal(selection, z.selection) && phys_equal(relatives, z.relatives)
      ? z
      : {
        ...z,
        selection,
        relatives,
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

  /* Both keep the zipper itself when f leaves the neighbour alone. */
  let update_left_sib = (f: Piece.t => Segment.t, z: t): t => {
    let (l, r) = z.relatives.siblings;
    switch (ListUtil.split_last_opt(l)) {
    | None => z
    | Some((init, last)) =>
      switch (f(last)) {
      | [p] when phys_equal(p, last) => z
      | ps => put_siblings((init @ ps, r), z)
      }
    };
  };

  let update_right_sib = (f: Piece.t => Segment.t, z: t): t =>
    switch (z.relatives.siblings) {
    | (_, []) => z
    | (l, [hd, ...tl]) =>
      switch (f(hd)) {
      | [p] when phys_equal(p, hd) => z
      | ps => put_siblings((l, ps @ tl), z)
      }
    };

  let fast_local_seg = (f: Piece.t => Segment.t, id: Id.t, z: t): t =>
    /* This applies the function to the piece in the zipper having id id, and
     * then replaces the id of the resulting piece with the idea of the old
     * piece, ensuring that the root id remains stable. This function assumes
     * the cursor is not inside the piece to be updated. The function is
     * applied to that piece alone when it is directly beside the cursor:
     * O(1) to the right, O(|left siblings|) to the left (the left siblings
     * are a list whose last piece is the neighbour), and the siblings on
     * the other side are kept as the same list. Otherwise it is
     * O(|zipper|) */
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
