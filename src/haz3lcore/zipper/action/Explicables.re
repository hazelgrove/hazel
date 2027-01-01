open Util;
open OptUtil.Syntax;
open Language;

/* Attach both sides of an edge in one walk. An id inside a projector is
   not an editable edge. If any edge is missing, leave the zipper alone. */
let show = (z: Zipper.t, terms, groups) => {
  let beside = (g: Inserted.t) => {
    let (id, d) = g.place;
    let+ (l, r) = TermData.extreme_ids(id, terms);
    (Direction.equal(d, Left) ? l : r, (d, g.text));
  };
  let edges = List.filter_map(groups, ~f=beside) |> Id.Map.of_alist_multi;
  let remaining = ref(List.length(groups));
  let add = p =>
    switch (Id.Map.find(edges, Piece.id(p))) {
    | None => [p]
    | Some(parts) =>
      List.fold(
        parts,
        ~init=[p],
        ~f=(pieces, (side, text)) => {
          decr(remaining);
          Direction.equal(side, Left) ? text @ pieces : pieces @ text;
        },
      )
    };
  if (Id.Map.is_empty(edges)) {
    z;
  } else {
    let shown =
      CaretPreserving.transform(z, Zipper.MapPiece.of_segment(add));
    remaining^ == 0
      ? {
        ...shown,
        inserted: groups @ z.inserted,
      }
      : z;
  };
};

type target =
  | Shown(list(Inserted.t))
  | Hidden(unit => list(Inserted.t));

let at_site = (z: Zipper.t, map, site) =>
  switch (List.filter(z.inserted, ~f=g => Id.equal(g.site, site))) {
  | [_, ..._] as groups => Some(Shown(groups))
  | [] => Insertion.at(map, site) |> Option.map(~f=print => Hidden(print))
  };

/* Inside a gray piece the containing insertion has priority. On a written
   term follow the same parentheses and ancestors as the inspector. */
let target = (z: Zipper.t, map) => {
  let* id = Indicated.index(z);
  let owner =
    List.find(z.inserted, ~f=g =>
      Id.equal(g.site, id) || Id.Set.mem(Inserted.ids([g]), id)
    );
  switch (owner) {
  | Some(g) => at_site(z, map, g.site)
  | None =>
    let* info = Indicated.presented_ci(z, map);
    List.find_map(
      [Info.id_of(info), ...Info.ancestors_of(info)],
      ~f=at_site(z, map),
    );
  };
};

let hidden = (z, map) =>
  switch (target(z, map)) {
  | Some(Hidden(_)) => true
  | Some(Shown(_))
  | None => false
  };

let toggle = (z: Zipper.t, map, terms) =>
  switch (target(z, map)) {
  | Some(Shown(groups)) => CaretPreserving.without_insertions(groups, z)
  | Some(Hidden(print)) => show(z, terms, print())
  /* After walking away the key closes what was left open. */
  | None => CaretPreserving.source(z)
  };

/* A replacement with identical spelling can have fresh ids. Check the
   original pieces, including children, and their adjacency, after settling.
   For f@<A>@<B>, editing B also commits A. Editing A can leave B implicit. */
let untouched = (segment, g: Inserted.t) => {
  let intact = text => {
    let id = Piece.id(List.hd_exn(text));
    Segment.find_ctx(segment, id)
    |> Option.exists(~f=((level, i, _)) =>
         List.is_prefix(List.drop(level, i), ~prefix=text, ~equal=Poly.equal)
       );
  };
  let rec suffix = (g: Inserted.t) =>
    if (intact(g.text)) {
      Some(g);
    } else {
      switch (g.origin, g.text) {
      | (TypeArguments, [p, ...[_, ..._] as text]) =>
        let site = Piece.id(p);
        suffix({
          ...g,
          site,
          place: (site, Right),
          text,
        });
      | _ => None
      };
    };
  suffix(g);
};

let after_edit = (before: Zipper.t, z: Zipper.t) =>
  switch (before.inserted) {
  | [] => z
  | groups =>
    let segment = Zipper.unselect_and_zip(~erase_buffer=true, z);
    let inserted = List.filter_map(groups, ~f=untouched(segment));
    {
      ...z,
      inserted,
    };
  };

/* Refresh once per open site, only after statics has caught up. A field
   replacement can have a new id and the same label. Keep the ids of a
   group that still reads the same, especially the one under the caret. */
let refresh_site = (map, site, old) => {
  let fresh =
    Insertion.at(map, site)
    |> Option.value_map(~default=[], ~f=print => print());
  List.filter_map(
    fresh,
    ~f=(g: Inserted.t) => {
      let same_place = (h: Inserted.t) => Poly.equal(g.place, h.place);
      let same_text = (h: Inserted.t) => Segment.equal(g.text, h.text);
      let found =
        List.find(old, ~f=same_place)
        |> Option.first_some(_, List.find(old, ~f=same_text));
      let+ h = found;
      same_place(h) && same_text(h) ? h : g;
    },
  );
};

let refresh = (z: Zipper.t, map, ~root) => {
  let sites =
    List.map(z.inserted, ~f=g => g.site)
    |> List.stable_dedup(~compare=Id.compare);
  let next =
    List.concat_map(sites, ~f=site =>
      refresh_site(
        map,
        site,
        List.filter(z.inserted, ~f=g => Id.equal(site, g.site)),
      )
    );
  if (List.equal(phys_equal, z.inserted, next)) {
    z;
  } else {
    let removed =
      List.filter(z.inserted, ~f=g => !List.mem(next, g, ~equal=phys_equal));
    let added =
      List.filter(next, ~f=g => !List.mem(z.inserted, g, ~equal=phys_equal));
    let z = CaretPreserving.without_insertions(removed, z);
    switch (added) {
    | [] => z
    | _ => show(z, MakeTerm.from_zip_for_sem(z, ~root).term_data, added)
    };
  };
};
