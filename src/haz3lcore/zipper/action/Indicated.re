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

/* For visual decoration (caret side, arms, projector/refractor highlighting).
   Ignores secondary. Used by CaretDec, Arms, CodeEditable. */
let for_decoration = (z: ZipperBase.t): option(piece) =>
  indicated(~no_ws=true, ~ign=Piece.is_secondary, z)
  |> Option.map(~f=label_to_dot(z));

/* For identity/direction queries that always need an answer, even in
   whitespace. Ignores secondary but returns them as fallback. */
let for_index = (z: ZipperBase.t): option(piece) =>
  indicated(~no_ws=false, ~ign=Piece.is_secondary, z)
  |> Option.map(~f=label_to_dot(z));

let direction = (z: ZipperBase.t): option(Direction.t) =>
  Option.map(for_index(z), ~f=({ side, _ }) => side);

let index = (z: ZipperBase.t): option(Id.t) =>
  Option.map(for_index(z), ~f=({ piece, _ }) => Piece.id(piece));

let ci_of =
    (z: ZipperBase.t, info_map: Language.Statics.Map.t)
    : option(Language.Statics.Info.t) =>
  /* First try the decoration indication function. If it succeeds,
   * look up the piece's info. If not (e.g. only secondary neighbors),
   * create a 'virtual' info map entry for the secondary notation,
   * borrowing semantic context from a nearby 'proxy' term. */
  switch (for_decoration(z)) {
  | Some({ piece, _ }) => Id.Map.find(info_map, Piece.id(piece))
  | None =>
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
    let+ ci = Id.Map.find(info_map, proxy_id);
    Language.Statics.Info.Secondary({
      id: proxy_id,
      cls: Secondary(cls),
      sort: Language.Statics.Info.sort_of(ci),
      ctx: Language.Statics.Info.ctx_of(ci),
    });
  };

/* The ci of what the term of [ci] presents: its own, except that the
   parentheses around a tuple present the tuple, as they are part of its
   syntax, a projection presents its label where that is in error or not
   written yet, and what stands around a pattern where a signature needs a name
   (parentheses, projectors, annotations) presents that pattern, which has the
   error. */
let presented_here =
    (info_map: Language.Statics.Map.t, ci: option(Language.Statics.Info.t))
    : option(Language.Statics.Info.t) =>
  switch (ci) {
  /* A duplicate member is marked once, on its declaration. Show that
     same error at the name, through wrappers and the head of a type
     declaration. Its parameters are separate binders. */
  | Some(
      (
        InfoMPat({ user_term: { term: Var(_), _ }, _ }) |
        InfoTPat({ user_term: { term: Var(_), _ }, _ }) |
        InfoPat({ user_term: { term: Var(_), _ }, _ })
      ) as name,
    ) as ci =>
    /* Closing a pattern inside an unfinished label can give nested
       wrappers the same id. Following parent pointers can then visit
       one wrapper forever. Consume the name's finite path instead. */
    let rec declaration = (id, ancestors) =>
      switch (ancestors) {
      | [] => ci
      | [parent_id, ...rest] =>
        switch (Id.Map.find(info_map, parent_id)) {
        | Some(
            (
              InfoMPat({ user_term: { term: Asc(_), _ }, _ }) |
              InfoTPat({ user_term: { term: Parens(_), _ }, _ }) |
              InfoPat({
                user_term: { term: Asc(_) | Parens(_) | Projector(_), _ },
                _,
              })
            ) as parent,
          ) =>
          declaration(Language.Info.id_of(parent), rest)
        | Some(
            InfoTPat({ user_term: { term: Param(head, _), _ }, _ }) as parent,
          )
            when Id.equal(id, Language.TPat.rep_id(head)) =>
          declaration(Language.Info.id_of(parent), rest)
        | Some(InfoSig({ marks: [SigDuplicateMember(_), ..._], _ })) as item => item
        /* No other parent declares this name. */
        | _ => ci
        }
      };
    declaration(
      Language.Info.id_of(name),
      Language.Info.ancestors_of(name),
    );
  | Some(
      InfoExp({
        user_term: { term: Parens({ term: Tuple(_), _ } as tuple), _ },
        _,
      }),
    ) =>
    Id.Map.find(info_map, Language.Exp.rep_id(tuple))
  | Some(
      InfoExp({ user_term: { term: Dot(_, label), _ }, _ }) |
      InfoTyp({
        user_term:
          {
            term: ProdProjection(_, label) | Path(Select(_, _, label)),
            _,
          },
        _,
      }),
    ) as ci =>
    switch (Id.Map.find(info_map, Language.Label.rep_id(label))) {
    | Some(InfoLabel({ marks, _ })) as label_ci
        when
          !List.is_empty(marks)
          || Option.is_none(Language.Label.name(label)) => label_ci
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) |
        InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => ci
    }
  | Some(InfoPat({ user_term, _ })) =>
    let inner = Language.Pat.(rep_id(unannotated(user_term)));
    switch (Language.Statics.Map.lookup_pat(inner, info_map)) {
    | Some({ marks: [ExpectedSignatureName], _ } as info) =>
      Some(InfoPat(info))
    | Some(_)
    | None => ci
    };
  | Some(
      InfoExp(_) | InfoTyp(_) | InfoTPat(_) | InfoDrv(_) | InfoMod(_) |
      InfoSig(_) |
      InfoHyp(_) |
      InfoMPat(_) |
      InfoLabel(_) |
      Secondary(_),
    )
  | None => ci
  };

/* Inside a misplaced pattern, present the error on the enclosing theorem
   name even when the indicated piece has its own pattern or type info. */
let presented = (info_map, ci) => {
  let name =
    Option.bind(ci, ~f=info =>
      List.find_map(Language.Info.all_ancestors_of(info), ~f=id =>
        switch (Id.Map.find(info_map, id)) {
        | Some(Language.Info.InfoHyp({ marks: [ExpectedTheoremName], _ })) as name => name
        | _ => None
        }
      )
    );
  switch (name) {
  | Some(_) => name
  | None => presented_here(info_map, ci)
  };
};

let presented_ci =
    (z: ZipperBase.t, info_map: Language.Statics.Map.t)
    : option(Language.Statics.Info.t) =>
  presented(info_map, ci_of(z, info_map));

/* The ci of the value of the entry whose label is indicated */
let entry_value =
    (z: ZipperBase.t, info_map: Language.Statics.Map.t)
    : option(Language.Statics.Info.t) => {
  let* id = index(z);
  let* entries = Language.Statics.Map.parent_term_of(info_map, id);
  let* value = Language.Any.value_at_label(id, entries);
  Id.Map.find(info_map, Language.Any.rep_id(value));
};

/* Usually only the next token matters. Inspect the left side only to
   see whether parentheses enclose the whole callee, including its path.
   Do not cross an operator, as in (f + M.g)(x). */
let is_ap_head = (z: ZipperBase.t) => {
  let rec applied = ((left, right): Siblings.t, ancestors) =>
    switch (List.find(right, ~f=p => !Piece.is_secondary(p)), ancestors) {
    | (Some(Tile(t)), _) =>
      Tile.has_end(Left, t)
      && (Tile.is_paren_shaped(t) || Tile.is_empty_tuple_shaped(t))
    | (Some(Grout(_) | Secondary(_) | Projector(_)), _) => false
    | (
        None,
        [({ form: Compound(Parens), _ }: Ancestor.t, outer), ...rest],
      )
        when
          List.for_all(left, ~f=p =>
            Piece.is_term(p) || Piece.is_dot(p) || Piece.is_secondary(p)
          ) =>
      applied(outer, rest)
    /* Only parentheses transparently group a callee without introducing an
       operator or new form; any other enclosing form or the root ends it. */
    | (None, [_, ..._] | []) => false
    };
  applied(z.relatives.siblings, z.relatives.ancestors);
};

/* While typing the last label of a type path one can still extend it. Offer
   `Inner.` after `M.` as well as the types that end the path. Keep this out
   of the list of legal final names used by the inspector and diagnostics. */
let complete_member = (~is_ap_head, info_map, id, label: Language.Info.label) => {
  open Language;
  let names = () =>
    switch (Statics.Map.parent_ci_of(info_map, id)) {
    /* In a pattern only a constructor with a payload can take the argument. */
    | Some(InfoPat(_)) when is_ap_head => Lazy.force(label.labels_to_apply)
    /* In an expression before existing arguments, exclude nullary constructors
       while retaining callable values and constructors with payloads. */
    | Some(InfoExp({ user_term: { term: Dot(e1, _), _ }, ctx, _ }))
        when is_ap_head =>
      switch (
        Statics.Map.lookup_exp(Exp.rep_id(e1), info_map)
        |> Option.bind(~f=(info: Info.exp) =>
             Typ.head_sig(ctx, info.elab_syn_ty)
           )
      ) {
      | Some(s) =>
        let exported = ConstructorStaticsHelpers.exports(ctx, s);
        let with_payload = String.Set.of_list(exported.with_payload);
        /* A declared constructor wins over a value of the same name.
           Typ.is_function keeps unknown and polymorphic callees. */
        let constructors = String.Set.of_list(exported.constructors);
        let callable =
          Typ.sig_members(~ctx, s)
          |> List.fold(~init=with_payload, ~f=(acc, member: Sig.member) =>
               switch (member) {
               | Val(name, ty)
                   when
                     !Set.mem(constructors, name) && Typ.is_function(ctx, ty) =>
                 Set.add(acc, name)
               | Val(_)
               | TypeManifest(_)
               | TypeAbstract(_) => acc
               }
             );
        List.filter(Lazy.force(label.dot_labels), ~f=Set.mem(callable));
      | None => Lazy.force(label.dot_labels)
      }
    | Some(
        InfoTyp(
          { ty: { term: Path(Select(carrier, _, _)), _ } as ty, _ } as parent_info,
        ),
      ) =>
      let scope = label.ctx;
      let (args, expects) = TyDiCtx.type_application(info_map, parent_info);
      let paths =
        Option.value_map(Typ.path_sig(scope, carrier), ~default=[], ~f=items =>
          Typ.sig_module_member_names(
            scope,
            Typ.resolved_items(~ctx=scope, ~self=carrier, Closed(items)),
          )
        );
      let members =
        List.filter(
          Lazy.force(label.dot_labels),
          ~f=name => {
            let typ = Typ.reproject(ty, carrier, Label.temp(Label(name)));
            TyDiCtx.type_fits(~scope, ~is_ap_head, ~args, expects, typ);
          },
        );
      members @ List.map(paths, ~f=name => name ++ ".");
    /* label.dot_labels already holds the legal member names from statics;
       only applied patterns/expressions and module type paths add constraints. */
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoDrv(_) |
        InfoLabel(_) |
        Secondary(_),
      )
    | None => Lazy.force(label.dot_labels)
    };
  Info.InfoLabel({
    ...label,
    dot_labels: lazy(names()),
    labels_to_apply: is_ap_head ? lazy([]) : label.labels_to_apply,
  });
};

/* The scope's uses are shared by the entire pattern. At a binder,
   only offer names that a sibling has not already claimed. */
let complete_binder = (info_map, id, pat: Language.Info.pat) => {
  open Language;
  let rec enclosing = (whole, ancestors) =>
    switch (ancestors) {
    | [] => whole
    | [parent, ...rest] =>
      switch (Statics.Map.lookup_pat(parent, info_map)) {
      | Some(p) => enclosing(p.user_term, rest)
      | None => whole
      }
    };
  let siblings =
    Pat.bindings(enclosing(pat.user_term, pat.ancestors))
    |> List.fold(~init=String.Set.empty, ~f=(acc, b: Binding.t) =>
         Id.equal(b.id, id) ? acc : Set.add(acc, b.name)
       );
  let co_ctx = {
    ...pat.co_ctx,
    uses:
      VarMap.filter(
        ((name, _)) => !Set.mem(siblings, name),
        pat.co_ctx.uses,
      ),
  };
  Info.InfoPat({
    ...pat,
    co_ctx,
  });
};

/* For type-directed completion (TyDi): returns the ci of the
 * left neighbor tile, which is the token being completed.
 * Falls back to ci_of when no suitable left neighbor exists. */
let ci_for_completion =
    (z: ZipperBase.t, info_map: Language.Statics.Map.t)
    : option(Language.Statics.Info.t) =>
  switch (Siblings.neighbor(Left, z.relatives.siblings)) {
  | Some(p) when !Piece.is_secondary(p) && !Piece.is_grout(p) =>
    switch (Id.Map.find(info_map, Piece.id(p))) {
    | Some(InfoLabel({ cls: Typ(ModuleMember), _ } as label)) =>
      Some(
        complete_member(
          ~is_ap_head=is_ap_head(z),
          info_map,
          Piece.id(p),
          label,
        ),
      )
    | Some(InfoLabel({ cls: Exp(ModuleMember), _ } as label))
        when is_ap_head(z) =>
      Some(complete_member(~is_ap_head=true, info_map, Piece.id(p), label))
    | Some(InfoPat({ user_term: { term: Var(_), _ }, _ } as pat)) =>
      Some(complete_binder(info_map, Piece.id(p), pat))
    /* Any other token's candidates depend only on its own statics entry,
       not on sibling binders or its enclosing form. */
    | Some(
        InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
        InfoSig(_) |
        InfoHyp(_) |
        InfoMPat(_) |
        InfoDrv(_) |
        InfoLabel(_) |
        Secondary(_),
      ) as ci => ci
    /* completion may have consumed the neighbor token (witness
       prefix), leaving no info at its id — fall back to indication */
    | None => ci_of(z, info_map)
    }
  | _ => ci_of(z, info_map)
  };
