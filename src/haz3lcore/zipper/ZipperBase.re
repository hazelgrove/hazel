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

let keep_pair =
    (f: 'a => 'a, g: 'b => 'b, (a, b) as pair: ('a, 'b)): ('a, 'b) => {
  let a' = f(a);
  let b' = g(b);
  phys_equal(a', a) && phys_equal(b', b) ? pair : (a', b');
};

/* [f] of every segment of the zipper: the selection, the ancestors' children
   and siblings, and the siblings. What is beneath a segment is up to [f].

   Identity-preserving: each part of the zipper, up to the zipper itself, comes
   back as the same object when [f] gives all its segments back as the same
   objects. */
let map_segments_with_sort =
    (
      ~ancestor_id=Fun.id,
      ~root: Sort.t,
      f: (Sort.t, Segment.t) => Segment.t,
      z: t,
    )
    : t => {
  let suf_sort = (parent_sort: Sort.t, a: Ancestor.t, pre: Segment.t): Sort.t =>
    if (Sort.is_drv(parent_sort)) {
      parent_sort;
    } else {
      let after_a = snd(Ancestor.nibs(a)).sort;
      if (Sort.is_drv(after_a)) {
        after_a;
      } else {
        let after_pre =
          Relatives.token_sort(
            ~root=parent_sort,
            {
              siblings: (pre, []),
              ancestors: [],
            },
          );
        Sort.is_drv(after_pre) ? after_pre : parent_sort;
      };
    };
  let of_ancestor_siblings = (parent_sort, a, (pre, suf) as sibs) =>
    keep_pair(
      f(parent_sort),
      List.is_empty(suf)
        ? f(parent_sort) : f(suf_sort(parent_sort, a, pre)),
      sibs,
    );
  let map_kids = (mold, shards, kids) => {
    let rec go = (shards, kids) =>
      switch (shards, kids) {
      | ([i, ...shards], [c, ...rest]) =>
        let c' = f(Mold.child_sort(mold, i), c);
        let rest' = go(shards, rest);
        phys_equal(c', c) && phys_equal(rest', rest)
          ? kids : [c', ...rest'];
      | (_, []) => []
      /* Shards always outnumber children by one in a valid ancestor. */
      | ([], _) => kids
      };
    go(shards, kids);
  };
  let of_ancestor = (ancestor: Ancestor.t): Ancestor.t => {
    let mold = Ancestor.mold(ancestor);
    let (shards_l, shards_r) = ancestor.shards;
    let children =
      keep_pair(
        map_kids(mold, shards_l),
        map_kids(mold, shards_r),
        ancestor.children,
      );
    let id = ancestor_id(ancestor.id);
    phys_equal(id, ancestor.id) && phys_equal(children, ancestor.children)
      ? ancestor
      : {
        ...ancestor,
        id,
        children,
      };
  };
  let rec of_ancestors = (ancestors: Ancestors.t): (Sort.t, Ancestors.t) =>
    switch (ancestors) {
    | [] => (root, [])
    | [(a, _) as gen, ...rest] =>
      let (parent_sort, rest') = of_ancestors(rest);
      let gen' =
        keep_pair(of_ancestor, of_ancestor_siblings(parent_sort, a), gen);
      (
        Ancestor.sort(a),
        phys_equal(gen', gen) && phys_equal(rest', rest)
          ? ancestors : [gen', ...rest'],
      );
    };
  let (sib_sort, ancestors) = of_ancestors(z.relatives.ancestors);
  let content =
    List.is_empty(z.selection.content)
      ? f(sib_sort, z.selection.content)
      : f(Relatives.token_sort(~root, z.relatives), z.selection.content);
  let siblings =
    keep_pair(
      f(sib_sort),
      List.is_empty(snd(z.relatives.siblings))
        ? f(sib_sort) : f(Relatives.token_sort(~root, z.relatives)),
      z.relatives.siblings,
    );
  let selection: Selection.t =
    phys_equal(content, z.selection.content)
      ? z.selection
      : {
        ...z.selection,
        content,
      };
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

let map_segments = (~ancestor_id=Fun.id, f: Segment.t => Segment.t, z: t): t => {
  let of_siblings = keep_pair(f, f);
  let of_ancestor = (ancestor: Ancestor.t): Ancestor.t => {
    let children =
      keep_pair(
        ListUtil.map_keep(f),
        ListUtil.map_keep(f),
        ancestor.children,
      );
    let id = ancestor_id(ancestor.id);
    phys_equal(id, ancestor.id) && phys_equal(children, ancestor.children)
      ? ancestor
      : {
        ...ancestor,
        id,
        children,
      };
  };
  let content = f(z.selection.content);
  let ancestors =
    ListUtil.map_keep(
      keep_pair(of_ancestor, of_siblings),
      z.relatives.ancestors,
    );
  let siblings = of_siblings(z.relatives.siblings);
  let selection: Selection.t =
    phys_equal(content, z.selection.content)
      ? z.selection
      : {
        ...z.selection,
        content,
      };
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

module MapPiece = {
  type updater = Piece.t => Segment.t;

  /* Identity-preserving: anything with nothing changed beneath it comes back
     as the same object (Segment.map_deep, map_segments), so layers that key on
     piece identity (Segment.ptr_eq) see only what the updater actually
     changed.

     Contract for updaters: return [p] itself (the same object) for a piece
     you leave alone; an equal-but-fresh copy counts as a change, which is
     safe but loses the sharing. */
  let of_segment = (f: updater): (Segment.t => Segment.t) =>
    Segment.map_deep(List.concat_map(~f));

  /* Maps the updater over all pieces in the zipper
   * (that are not currently unzipped) */
  let go = (f: updater): (t => t) => map_segments(of_segment(f));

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

  /* Maps the updater over all segments in the zipper */
  let go = (f: updater): (t => t) => map_segments(Segment.map_deep(f));

  let go_with_sort =
      (~root: Sort.t, f: (Sort.t, Segment.t) => Segment.t): (t => t) =>
    map_segments_with_sort(~root, Segment.map_deep_with_sort(f));
};
