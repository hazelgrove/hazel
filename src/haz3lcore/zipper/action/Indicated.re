open Util;
open OptUtil.Syntax;
open Poly;

[@deriving show]
type relation =
  | Parent
  | Sibling;

type piece = {
  piece: Piece.t,
  side: Direction.t,
  relation,
};

/* The side of the inner one of two pieces that touch at the caret: the one
   whose term is a part of the other's. Their nibs tell: the convex one ends or
   starts a term, and the concave one takes that term as a part of its own. */
let inner = (l: Piece.t, r: Piece.t): Direction.t =>
  switch (Piece.shapes(l), Piece.shapes(r)) {
  | (_, Some((Convex, _))) => Right
  | (Some(_) | None, Some((Concave(_), _)) | None) => Left
  };

/* A projection's form is its dot together with its label, so at the label of
   p.a, M.x or M.T the dot is indicated, and with it the projection. */
let label_to_dot = (z: ZipperBase.t, indicated: piece): piece =>
  switch (indicated.piece) {
  | Tile(_)
  | Grout(_) =>
    let id = Piece.id(indicated.piece);
    let (before, _) = ZipperBase.sibs_with_sel(z);
    switch (
      indicated.relation,
      List.rev(before)
      |> List.find(~f=p =>
           !Piece.is_secondary(p) && !Id.equal(Piece.id(p), id)
         ),
    ) {
    | (Sibling, Some(dot)) when Piece.is_dot(dot) => {
        ...indicated,
        piece: dot,
      }
    | (Sibling | Parent, Some(_) | None) => indicated
    };
  | Projector(_)
  | Secondary(_) => indicated
  };

/* Core indication logic. Determines the indicated piece at the
   current caret position using INWARD bias: when between two pieces,
   favor the one that is a part of the other (see inner).

   Parameters:
   - no_ws: if true, return None when only secondary neighbors exist;
     if false, return the secondary piece (for callers that always
     need an answer, like index/direction queries).
   - ign: predicate for pieces to skip (typically is_secondary) */
let indicated =
    (~no_ws: bool, ~ign: Piece.t => bool, z: ZipperBase.t): option(piece) => {
  switch (
    Siblings.neighbors(ZipperBase.sibs_with_sel(z)),
    ZipperBase.parent(z),
  ) {
  /* Empty syntax => no indication */
  | ((None, None), None) => None
  /* L not secondary, R is secondary => indicate L */
  | ((Some(l), Some(r)), _) when !ign(l) && ign(r) =>
    Some({
      piece: l,
      side: Left,
      relation: Sibling,
    })
  /* L and R are secondarys => no indication */
  | ((Some(l), Some(r)), _) when ign(l) && ign(r) =>
    no_ws
      ? None
      : Some({
          piece: l,
          side: Left,
          relation: Sibling,
        })
  /* At right end of syntax and L is secondary => no indication */
  | ((Some(l), None), None) when ign(l) =>
    no_ws
      ? None
      : Some({
          piece: l,
          side: Left,
          relation: Sibling,
        })
  /* At left end of syntax and R is secondary => no indication */
  | ((None, Some(r)), None) when ign(r) =>
    no_ws
      ? None
      : Some({
          piece: r,
          side: Right,
          relation: Sibling,
        })
  /* No L and R is a secondary and there is a P => indicate P */
  | ((None, Some(r)), Some(parent)) when ign(r) =>
    Some({
      piece: parent,
      side: Left,
      relation: Parent,
    })
  /* Both L and R non-ignored, caret outer => indicate the inner one */
  | ((Some(l), Some(r)), _parent)
      when !ign(l) && !ign(r) && z.caret == Outer =>
    let side = inner(l, r);
    Some({
      piece:
        switch (side) {
        | Left => l
        | Right => r
        },
      side,
      relation: Sibling,
    });
  /* L non-ignored, R ignored or absent, caret outer => indicate L.
   * L is the only meaningful piece, so indicate it regardless of shape. */
  | ((Some(l), _), _) when !ign(l) && z.caret == Outer =>
    Some({
      piece: l,
      side: Left,
      relation: Sibling,
    })
  /* No L, R non-ignored, parent exists, caret outer: inward bias
   * prefers the child (R) over the parent delimiter */
  | ((None, Some(r)), Some(_parent)) when !ign(r) && z.caret == Outer =>
    Some({
      piece: r,
      side: Right,
      relation: Sibling,
    })
  /* No L, R ignored or absent, some P, caret outer => indicate P */
  | ((None, _), Some(parent)) when z.caret == Outer =>
    Some({
      piece: parent,
      side: Left,
      relation: Parent,
    })
  /* R is not secondary, either no L or L is secondary or caret is inner => indicate R */
  | ((_, Some(r)), _) =>
    Some({
      piece: r,
      side: Right,
      relation: Sibling,
    })
  /* No R and there is a P => indicate P */
  | ((_, None), Some(parent)) =>
    Some({
      piece: parent,
      side: Right,
      relation: Parent,
    })
  /* There is an L but no R and no P => indicate L */
  //WEIRD: Right below seems wrong but behaves right
  | ((Some(l), None), None) =>
    Some({
      piece: l,
      side: Right,
      relation: Sibling,
    })
  };
};

/* Before the projection borrows its label's indication. */
let for_syntax = z => indicated(~no_ws=true, ~ign=Piece.is_secondary, z);

/* For visual decoration (caret side, arms, projector/refractor highlighting).
   Ignores secondary. Used by CaretDec, Arms, CodeEditable. */
let for_decoration = (z: ZipperBase.t): option(piece) =>
  for_syntax(z) |> Option.map(~f=label_to_dot(z));

/* For identity/direction queries that always need an answer, even in
   whitespace. Ignores secondary but returns them as fallback. */
let at_caret = (z: ZipperBase.t): option(piece) =>
  indicated(~no_ws=false, ~ign=Piece.is_secondary, z);

let for_index = z => at_caret(z) |> Option.map(~f=label_to_dot(z));

let direction = (z: ZipperBase.t): option(Direction.t) =>
  Option.map(for_index(z), ~f=({ side, _ }) => side);

let index = (z: ZipperBase.t): option(Id.t) =>
  Option.map(for_index(z), ~f=({ piece, _ }) => Piece.id(piece));

/* Secondary notation borrows context for the inspector, never a binding. */
let site = z =>
  Option.map(for_decoration(z), ~f=({ piece, _ }) => Piece.id(piece));

let binding = (z, source) =>
  Option.bind(site(z), ~f=id =>
    PageStatics.optional(PageStatics.binding(source, id))
  );

/* Only secondary notation borrows a context. The worker needs the
   same neighbor as the local inspector, not the term at that neighbor. */
let proxy = (z: ZipperBase.t) => {
  let sibs = ZipperBase.sibs_with_sel(z);
  let* cls =
    switch (Siblings.neighbors(sibs)) {
    /* If on side of comment, say we're on comment */
    | (Some(Secondary(sl)), Some(Secondary(_)))
        when Secondary.is_comment(sl) =>
      Some(Language.Secondary.cls_of(sl))
    | (Some(Secondary(_)), Some(Secondary(sr)))
        when Secondary.is_comment(sr) =>
      Some(Language.Secondary.cls_of(sr))
    | (_, Some(Secondary(s)))
    | (Some(Secondary(s)), _) => Some(Language.Secondary.cls_of(s))
    | _ => None
    };
  let* proxy_id =
    switch (Siblings.neighbors(Siblings.trim_secondary(sibs))) {
    | (_, Some(p))
    | (Some(p), _) => Some(Piece.id(p))
    | _ => None
    };
  Some((proxy_id, cls));
};
let borrowed = ((id, cls), ci) =>
  Language.Statics.Info.Secondary({
    id,
    cls: Secondary(cls),
    sort: Language.Statics.Info.sort_of(ci),
    ctx: Language.Statics.Info.ctx_of(ci),
  });

let ci_using = (~preview=false, z: ZipperBase.t, info_map) =>
  switch (site(z)) {
  | Some(id) =>
    preview
      ? PageStatics.display_info(Suggestion, id, info_map)
      : PageStatics.optional(PageStatics.lookup(id, info_map))
  | None =>
    let* (id, _) as p = proxy(z);
    let+ ci =
      preview
        ? PageStatics.display_info(Suggestion, id, info_map)
        : PageStatics.optional(PageStatics.for_context(id, info_map));
    borrowed(p, ci);
  };

let ci_of = (z, info_map) => ci_using(z, info_map);

/* The ci of what the indicated term presents: its own, except that the
   parentheses around a tuple present the tuple, as they are part of its
   syntax, and a projection presents its label where that is in error or not
   written yet. */
let presented_ci =
    (z: ZipperBase.t, info_map: PageStatics.t)
    : option(Language.Statics.Info.t) =>
  switch (ci_of(z, info_map)) {
  /* A duplicate member is marked once, on its declaration. Show that
     same error at the declared name, through any written ascriptions. */
  | Some(
      (
        InfoMPat({ user_term: { term: Var(_), _ }, _ }) |
        InfoPat({ user_term: { term: Var(_), _ }, _ })
      ) as name,
    ) as ci =>
    /* Pattern ancestors can start with the pattern itself. The diagnostic
       already names the entire declaration, even on a partial reply. Ask
       that declaration which binder it introduces, through any wrappers. */
    let id = Language.Info.id_of(name);
    List.find_map(PageStatics.marks(info_map).errors, ~f=error =>
      switch (PageStatics.optional(PageStatics.lookup(error, info_map))) {
      | Some(
          InfoSig({ marks: [SigDuplicateMember(_), ..._], user_term, _ }),
        ) as item
          when
            Option.exists(
              Language.Sig.declared_value(user_term), ~f=((_, binder)) =>
              Id.equal(id, binder)
            ) => item
      | _ => None
      }
    )
    |> Option.first_some(_, ci);
  | Some(
      InfoExp({
        user_term: { term: Parens({ term: Tuple(_), _ } as tuple), _ },
        _,
      }),
    ) =>
    PageStatics.optional(
      PageStatics.lookup(Language.Exp.rep_id(tuple), info_map),
    )
  | Some(
      InfoExp({ user_term: { term: Dot(_, label), _ }, _ }) |
      InfoTyp({ user_term: { term: ProdProjection(_, label), _ }, _ }),
    ) as ci =>
    switch (
      PageStatics.optional(
        PageStatics.lookup(Language.Label.rep_id(label), info_map),
      )
    ) {
    | Some(InfoLabel({ marks, _ })) as label_ci
        when
          !List.is_empty(marks)
          || Option.is_none(Language.Label.name(label)) => label_ci
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => ci
    }
  | (
      Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      ) |
      None
    ) as ci => ci
  };

/* The ci of the value of the entry whose label is indicated */
let entry_value =
    (z: ZipperBase.t, info_map: PageStatics.t)
    : option(Language.Statics.Info.t) => {
  let* id = index(z);
  let* value = PageStatics.optional(PageStatics.entry_value(info_map, id));
  PageStatics.optional(
    PageStatics.lookup(Language.Any.rep_id(value), info_map),
  );
};

/* For type-directed completion (TyDi): returns the ci of the
 * left neighbor tile, which is the token being completed.
 * Falls back to ci_of when no suitable left neighbor exists. */
let ci_for_completion =
    (~preview=false, z: ZipperBase.t, info_map: PageStatics.t)
    : option(Language.Statics.Info.t) => {
  let lookup = id =>
    preview
      ? PageStatics.display_info(Suggestion, id, info_map)
      : PageStatics.optional(PageStatics.lookup(id, info_map));
  /* A witness supplied while waiting is not part of the term. In
     particular it must not change the fallback indication at "=". */
  let z = Zipper.clear_unparsed_buffer(z);
  switch (Siblings.neighbor(Left, z.relatives.siblings)) {
  | Some(p) when !Piece.is_secondary(p) && !Piece.is_grout(p) =>
    switch (lookup(Piece.id(p))) {
    | Some(_) as ci => ci
    /* completion may have consumed the neighbor token (witness
       prefix), leaving no info at its id — fall back to indication */
    | None => ci_using(~preview, z, info_map)
    }
  | _ => ci_using(~preview, z, info_map)
  };
};
