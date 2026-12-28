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

/* An argument that reading put into the brackets `group`: its root, and its first and
   last piece, counted without blanks and comments */
type argument = {
  group: Id.t,
  root: Id.t,
  range: (int, int),
};

/* `seg` without those of the brackets `groups` that reading put there, and what was
   in them */
let opened = (groups: Id.Map.t(unit), seg: Segment.t) => {
  let argument_root = (id, content) =>
    switch (Segment.root_id(Segment.skel(content), content)) {
    | exception Skel.Nonconvex_segment => None
    | root =>
      Id.equal(id, Segment.argument_group_id(root)) ? Some(root) : None
    };
  let rec go = (acc, seg: Segment.t) =>
    List.fold(
      seg,
      ~init=acc,
      ~f=((pieces, count, arguments), p: Piece.t) => {
        let group =
          switch (p) {
          | Tile({ id, children: [content], _ }) when Id.Map.mem(groups, id) =>
            argument_root(id, content)
            |> Option.map(~f=root => (id, root, content))
          | Tile(_)
          | Projector(_)
          | Grout(_)
          | Secondary(_) => None
          };
        switch (group) {
        | None => (
            [p, ...pieces],
            Piece.is_secondary(p) ? count : count + 1,
            arguments,
          )
        | Some((group, root, content)) =>
          let (pieces, after, arguments) =
            go((pieces, count, arguments), content);
          let range = (count, after - 1);
          (
            pieces,
            after,
            [
              {
                group,
                root,
                range,
              },
              ...arguments,
            ],
          );
        };
      },
    );
  let (pieces, _, arguments) = go(([], 0, []), seg);
  (List.rev(pieces), arguments);
};

/* Where a segment stands: before the token `next` of a form, and that form by itself
   with the segment in it */
type place = {
  next: Token.t,
  form: Segment.t => Segment.t,
};

/* Whether the term with the root `root` keeps its parts in `around`. The commas of
   `[1, 2]` and `f(_, 2)` are the list's and the application's, as are the `+` of
   `+ A + B` the first one's, and `x@<A, B>` has two arguments. */
let keeps_its_parts = (root: Id.t, around: Segment.t): bool =>
  switch (Id.Map.find(MakeTerm.terms_alone(around), root)) {
  | Some(Typ({ term: TypTuple(_), _ })) => false
  | Some(term) =>
    let own = Language.Any.rep_id(term);
    /* An item of a module is known by an id that no piece has. */
    Id.equal(own, root)
    || !List.mem(Segment.ids(around), own, ~equal=Id.equal);
  | None => true
  };

/* Which of the `arguments` in `seg` came apart: those that are no operand there with
   the same root and range, or that what is around them takes for its own */
let came_apart = (~place: option(place), arguments, seg: Segment.t) => {
  let code = List.filter(seg, ~f=p => !Piece.is_secondary(p));
  let pieces = Array.of_list(code);
  let root_of = skel => pieces[Aba.first_a(Skel.root(skel))];
  let is_token = (p, token) =>
    Option.equal(String.equal, Piece.token_of(p), token);
  let is_whole = (~before, skel, { root, range: (lo, hi), _ }) =>
    Poly.equal(Skel.range(skel), (lo, hi))
    && (
      switch (before) {
      | Some(p) when is_token(p, Piece.token_of(root_of(skel))) =>
        keeps_its_parts(root, List.sub(code, ~pos=lo - 1, ~len=hi - lo + 2))
      | Some(_)
      | None => true
      }
    )
    && Option.for_all(
         place,
         ~f=({ next, form }) => {
           let is_separator =
             List.exists([",", ";"], ~f=token =>
               is_token(root_of(skel), Some(token))
             );
           /* `fun f : Int -> Int -> f(1)`: the first `->` would be the
              function's. */
           !
             List.exists(List.sub(code, ~pos=lo, ~len=hi - lo + 1), ~f=p =>
               is_token(p, Some(next))
             )
           && (
             !is_separator
             || hi
             - lo
             + 1 < Array.length(pieces)
             || keeps_its_parts(root, form(seg))
           );
         },
       );
  let by_root =
    List.map(arguments, ~f=argument => (argument.root, argument))
    |> Id.Map.of_alist_reduce(~f=(argument, _) => argument);
  /* `before` is the prefix operator that `skel` is the operand of. */
  let rec whole = (~before=?, found, skel: Skel.t) => {
    let root = Piece.id(root_of(skel));
    let found =
      Option.exists(Id.Map.find(by_root, root), ~f=is_whole(~before, skel))
        ? Id.Set.add(found, root) : found;
    let found =
      List.fold(Aba.get_bs(Skel.root(skel)), ~init=found, ~f=whole);
    switch (skel) {
    | Op(_) => found
    | Pre(root, r) => whole(~before=pieces[Aba.last_a(root)], found, r)
    | Post(l, _) => whole(found, l)
    | Bin(l, _, r) => whole(whole(found, l), r)
    };
  };
  let found =
    switch (Skel.mk(List.mapi(code, ~f=(i, p) => (i, p)))) {
    | skel => whole(Id.Set.empty, skel)
    | exception Skel.Nonconvex_segment => Id.Set.empty
    };
  List.filter(arguments, ~f=({ root, _ }) => !Id.Set.mem(found, root));
};

/* What Hazel saves needs no brackets around the argument of a probe (`settle`). So
   take all of them away and put back those whose argument came apart. That can
   change what is around the others: look again until none does. */
let open_groups =
    (~root: Sort.t, seg: Segment.t, probes: list((Id.t, 'a)))
    : (Segment.t, list((Id.t, 'a))) => {
  let roots = ref(Id.Map.empty);
  let has_children = (p: Piece.t) =>
    switch (p) {
    | Tile({ children: [_, ..._], _ })
    | Projector(_) => true
    | Tile(_)
    | Grout(_)
    | Secondary(_) => false
    };
  let rec level = (~place=?, groups, sort, seg: Segment.t): Segment.t =>
    if (!List.exists(seg, ~f=has_children)) {
      seg;
    } else {
      let (code, arguments) = opened(groups, seg);
      /* What is of another sort is read for its place: `A + B` after `1 :` or not,
         and `1; 2` as the items of a module. */
      let is_read_again = (p: Piece.t) =>
        !Sort.equal(fst(Piece.sort(p)), Lazy.force(sort));
      let read =
        !List.is_empty(arguments) && List.exists(code, ~f=is_read_again)
          ? Segment.remold(code, Lazy.force(sort))
            |> Segment.regrout(Nib.Shape.(concave(), concave()))
          : code;
      let count = List.count(~f=p => !Piece.is_secondary(p));
      let apart =
        switch (arguments) {
        | [] => []
        /* A leading `+` that became an addition got a hole on its left. */
        | [_, ..._] when count(read) != count(code) => arguments
        | [_, ..._] => came_apart(~place, arguments, read)
        };
      switch (apart) {
      | [] =>
        List.iter(arguments, ~f=({ group, root, _ }) =>
          roots := Id.Map.set(roots^, ~key=group, ~data=root)
        );
        List.map(read, ~f=inside(groups));
      | [_, ..._] =>
        let groups =
          List.fold(apart, ~init=groups, ~f=(groups, { group, _ }) =>
            Id.Map.remove(groups, group)
          );
        level(~place?, groups, sort, seg);
      };
    }
  and inside = (groups, p: Piece.t): Piece.t =>
    switch (p) {
    | Tile({ children: [_, ..._] as children, shards, _ } as t) =>
      let child = (i, seg) => {
        let form = seg => {
          let hole = [Piece.mk_grout(Convex)];
          let children =
            List.mapi(children, ~f=(j, _) => i == j ? seg : hole);
          Segment.regrout(
            Nib.Shape.(concave(), concave()),
            [
              Tile({
                ...t,
                children,
              }),
            ],
          );
        };
        let place = {
          next: Tile.token(t, List.nth_exn(shards, i + 1)),
          form,
        };
        level(~place, groups, lazy(Mold.child_sort(Tile.mold(t), i)), seg);
      };
      Tile({
        ...t,
        children: List.mapi(children, ~f=child),
      });
    | Projector(pr) =>
      Projector({
        ...pr,
        syntax: inside(groups, pr.syntax),
      })
    | Tile(_)
    | Grout(_)
    | Secondary(_) => p
    };
  switch (probes) {
  | [] => (seg, [])
  | [_, ..._] =>
    let groups =
      List.map(probes, ~f=((id, _)) => (id, ()))
      |> Id.Map.of_alist_reduce(~f=((), ()) => ());
    let seg = level(groups, lazy(root), seg);
    let place = id => Option.value(Id.Map.find(roots^, id), ~default=id);
    (seg, List.map(probes, ~f=((id, entry)) => (place(id), entry)));
  };
};
