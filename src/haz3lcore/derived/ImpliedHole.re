open Util;
open OptUtil.Syntax;

/* Inspector-only information for the hole Tab would insert first. Resolve
   its owner/child slot in the completion that was actually typechecked;
   neither mint new IDs nor typecheck a speculative program here. */
let site = (z: Zipper.t) =>
  if (!Zipper.equal_caret(z.caret, Outer) || !Selection.is_empty(z.selection)) {
    None;
  } else {
    switch (z.relatives.siblings) {
    | (_, [p, ..._]) => Some((Direction.Right, Piece.id(p)))
    | (l, []) =>
      Option.map(List.last(l), ~f=p => (Direction.Left, Piece.id(p)))
    };
  };
let slot = (chip: CanonicalCompletion.insertion) =>
  switch (chip.delimiters) {
  | [
      { leading_hole: true, typed_len: None, of_shard: Some((id, shard)), _ },
      ..._,
    ]
      when shard > 0 =>
    Some((id, shard))
  | _ => None
  };
let resolve = (completed, (id, shard)) => {
  let* (_, _, piece) = Segment.find_ctx(completed, id);
  switch (piece) {
  | Tile(t) =>
    let* child = List.nth(t.children, Tile.child_index_before(t, shard));
    switch (List.find(~f=p => !Piece.is_secondary(p), List.rev(child))) {
    | Some(p) => Some(Piece.id(p))
    | None => None
    };
  | Grout(_)
  | Projector(_)
  | Secondary(_) => None
  };
};

/* The one rule for the hole at a gap, for the page's own check and the
   worker's: both name the gap by a neighbour in the checked source. */
let at_gap = ({ root, source, completed }: MakeTerm.completion_snapshot, gap) => {
  let* chip = CompletionQuery.chip_at_site(~root, ~source, gap);
  let* slot = slot(chip);
  resolve(completed, slot);
};

let at_caret =
    (
      ~root: Sort.t,
      ~syntax: option(CachedSyntax.t)=?,
      ~statics: CachedStatics.t,
      z: Zipper.t,
    )
    : option(Language.Info.t) => {
  let checked = PageStatics.of_cache(statics);
  if (PageStatics.pending(checked)) {
    None;
  } else {
    let* request = site(z);
    let* id =
      switch (statics.relations) {
      | Some(r) =>
        let* (answered, id) = r.implied;
        Poly.equal(request, answered) ? Some(id) : None;
      | None =>
        let* snapshot =
          PageStatics.optional(PageStatics.completion(checked));
        /* Segment.equal ignores ids. A local check must refer to this source. */
        Sort.equal(Segment.root_sort(root), snapshot.root)
        && Poly.compare(
             CompletionQuery.engine_seg(~syntax?, z),
             snapshot.source,
           )
        == 0
          ? at_gap(snapshot, request) : None;
      };
    let* info = PageStatics.optional(PageStatics.lookup(id, checked));
    switch (info) {
    | InfoExp({ user_term: { term: EmptyHole, _ }, _ })
    | InfoPat({ user_term: { term: EmptyHole, _ }, _ }) => Some(info)
    | InfoDrv(_)
    | InfoExp(_)
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoMPat(_)
    | InfoLabel(_)
    | Secondary(_) => None
    };
  };
};
