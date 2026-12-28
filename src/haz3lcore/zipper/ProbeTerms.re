open Util;

/* A probe sits on a whole term. The term's own ids say which that is, so no form
   is named here: a list has the ids of its commas, a module of its `;`. */

/* The id by which the term with the piece `id` is known, if that is another's. An
   `=` is no term's: its probe goes to the value (ProbeTargets.entry_to_value). */
let id_of_term =
    ({ terms, term_data, _ }: MakeTerm.t, id: Id.t): option(Id.t) => {
  open OptUtil.Syntax;
  let* term = Id.Map.find(terms, id);
  let own = Language.Any.rep_id(term);
  /* Some terms are known by an id that no piece has. */
  let is_piece =
    Option.exists(TermData.root_piece(own, term_data), ~f=p =>
      Id.equal(Piece.id(p), own)
    );
  !Id.equal(own, id)
  && is_piece
  && Option.is_none(Language.Any.value_at_eq(id, term))
    ? Some(own) : None;
};

/* Brackets typed around `1, 2` can make a list of two, which has the comma from
   then on. The probe on the pair is on the list now. If the list has one, that
   stays, and the pair's goes with the pair. */
let settle = (z: Zipper.t): Zipper.t =>
  switch (z.refractors.manuals) {
  | [] => z
  | [_, ..._] as probes =>
    /* The editor asks for the terms of the same segment next (CachedSyntax). */
    let made = MakeTerm.go(Zipper.unselect_and_zip(~erase_buffer=true, z));
    let moved =
      List.map(probes, ~f=((id, entry)) =>
        (id, id_of_term(made, id), entry)
      );
    if (List.for_all(moved, ~f=((_, own, _)) => Option.is_none(own))) {
      z;
    } else {
      let staying =
        List.filter_map(moved, ~f=((id, own, _)) =>
          Option.is_none(own) ? Some(id) : None
        );
      let (_, probes) =
        List.fold_map(
          moved, ~init=Id.Set.of_list(staying), ~f=(taken, (id, own, entry)) =>
          switch (own) {
          | None => (taken, Some((id, entry)))
          | Some(own) when Id.Set.mem(taken, own) => (taken, None)
          | Some(own) => (Id.Set.add(taken, own), Some((own, entry)))
          }
        );
      Zipper.update_manuals(_ => List.filter_opt(probes), z);
    };
  };

/* `seg` without the brackets of the groups `ids`, molded again, and whether its
   text still has the same forms: `fun f : (Int -> Int) -> f(1)` is unfinished then.
   What is in a projector is read by itself. */
let without_groups = (ids: Id.Set.t, ~root: Sort.t, seg: Segment.t) => {
  let same_forms = ref(true);
  let rec level = (~root, seg: Segment.t): Segment.t => {
    let changed = ref(false);
    let rec open_ = (seg: Segment.t): Segment.t =>
      List.concat_map(seg, ~f=(p: Piece.t) =>
        switch (p) {
        | Tile(t) when Id.Set.mem(ids, t.id) =>
          changed := true;
          open_(List.concat(t.children));
        | Tile(t) => [Piece.Tile(Tile.map_children(open_, t))]
        | Projector(pr) =>
          let syntax =
            level(~root=fst(Piece.sort(pr.syntax)), [pr.syntax]);
          [
            Projector({
              ...pr,
              syntax:
                switch (syntax) {
                | [syntax] => syntax
                | []
                | [_, _, ..._] => pr.syntax
                },
            }),
          ];
        | Grout(_)
        | Secondary(_) => [p]
        }
      );
    let opened = open_(seg);
    if (changed^) {
      let opened =
        Segment.settle(~was=[], opened, root)
        |> Segment.regrout(Nib.Shape.(concave(), concave()));
      let read = seg => {
        let z = Zipper.unzip(seg);
        (z, fst(Reassociate.finish(~join=false, ~root, z)));
      };
      switch (read(opened)) {
      | (z, Some(read)) when phys_equal(read, z) => ()
      | (_, Some(_)) => same_forms := false
      /* If the text is unfinished with the brackets too, no reading decides. */
      | (_, None) =>
        if (Option.is_some(snd(read(seg)))) {
          same_forms := false;
        }
      };
      opened;
    } else {
      opened;
    };
  };
  let opened = level(~root, seg);
  (opened, same_forms^);
};

type group = {
  id: Id.t,
  /* The root of what is in it, and its first and last piece of code */
  root: Id.t,
  ends: option((Id.t, Id.t)),
  /* The group as it is read, unless it has an unfinished form in it */
  term: option(Language.Any.t),
};

/* The group around the argument of a loaded invocation that `t` is, if any */
let group_of = (t: Tile.t): option(group) =>
  switch (t.children) {
  | [content] when Tile.is_paren_shaped(t) =>
    switch (Segment.root_id(Segment.skel(content), content)) {
    | exception Skel.Nonconvex_segment => None
    | root when Id.equal(t.id, Segment.argument_group_id(root)) =>
      let code = List.filter(content, ~f=p => !Piece.is_secondary(p));
      let ends =
        Option.both(List.hd(code), List.last(code))
        |> Option.map(~f=((l, r)) => (Piece.id(l), Piece.id(r)));
      Some({
        id: t.id,
        root,
        ends,
        term: MakeTerm.for_projection([Tile(t)]),
      });
    | _ => None
    }
  | _ => None
  };

/* Those of the groups around the arguments `ids` that have no other in them */
let rec innermost = (ids: Id.Set.t, seg: Segment.t): list(group) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      switch (List.concat_map(t.children, ~f=innermost(ids))) {
      | [] when Id.Set.mem(ids, t.id) => Option.to_list(group_of(t))
      | inner => inner
      }
    | Projector(pr) => innermost(ids, [pr.syntax])
    | Grout(_)
    | Secondary(_) => []
    }
  );

/* Whether the argument is still the same form without its brackets. A pair without
   brackets of its own is the arguments in `x@<a, b>` and `f(_, 2)`. */
let is_same_form = ({ root, term, _ }: group, now: MakeTerm.t): bool =>
  switch (term, Id.Map.find(now.terms, root)) {
  | (Some(Exp({ term: Parens(was), _ })), Some(Exp(now))) =>
    Language.Exp.(Poly.equal(cls_of_term(was.term), cls_of_term(now.term)))
  | (Some(Typ({ term: Parens(was), _ })), Some(Typ(now))) =>
    Language.Typ.(Poly.equal(cls_of_term(was.term), cls_of_term(now.term)))
  /* No other sort has such arguments, and what changes its sort is what stands at
     its place, as `M : S` after `module`. */
  | _ => true
  };

/* Loading reads an invocation as typing does, which cannot know what comes next
   and puts the argument in brackets. Now that the whole text is there, those go
   without which the argument is still one term, the inner ones first. */
let open_groups =
    (~root: Sort.t, seg: Segment.t, probes: list((Id.t, 'a)))
    : (Segment.t, list((Id.t, 'a))) => {
  let ids_of = groups => Id.Set.of_list(List.map(groups, ~f=g => g.id));
  /* Those of `groups` that can all go, and `seg` without them. One that has to
     stay changes what is around the others, so they are looked at again. */
  let rec without = (seg, groups) =>
    switch (groups) {
    | [] => ([], seg)
    | [_, ..._] =>
      let (opened, same_forms) = without_groups(ids_of(groups), ~root, seg);
      let now: MakeTerm.t = MakeTerm.go(opened);
      let whole =
        List.filter(groups, ~f=g =>
          Poly.equal(g.ends, TermData.extreme_ids(g.root, now.term_data))
          && is_same_form(g, now)
        );
      if (List.length(whole) < List.length(groups)) {
        without(seg, whole);
      } else {
        same_forms ? (groups, opened) : ([], seg);
      };
    };
  /* `ids` are those not looked at yet. */
  let rec go = (ids: list(Id.t), seg, probes) =>
    switch (List.is_empty(ids) ? [] : innermost(Id.Set.of_list(ids), seg)) {
    | [] => (seg, probes)
    | groups =>
      let (gone, seg) = without(seg, groups);
      let looked_at = ids_of(groups);
      let place = id =>
        List.find(gone, ~f=g => Id.equal(g.id, id))
        |> Option.value_map(~default=id, ~f=g => g.root);
      go(
        List.filter(ids, ~f=id => !Id.Set.mem(looked_at, id)),
        seg,
        List.map(probes, ~f=((id, entry)) => (place(id), entry)),
      );
    };
  go(List.map(probes, ~f=fst), seg, probes);
};
