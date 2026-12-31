open Util;
open OptUtil.Syntax;
open Language;

let hide = (z: Zipper.t, groups) => {
  let inserted =
    List.filter(z.inserted, ~f=g => !List.mem(groups, g, ~equal=phys_equal));
  {
    ...CaretPreserving.transform(z, Inserted.erase(groups)),
    inserted,
  };
};

let show = (z: Zipper.t, terms, groups) => {
  let beside = (g: Inserted.t) => {
    let (id, d) = g.place;
    let+ (l, r) = TermData.extreme_ids(id, terms);
    (Direction.equal(d, Left) ? l : r, (d, g.text));
  };
  let edges = List.filter_map(groups, ~f=beside);
  if (List.length(edges) != List.length(groups)) {
    z;
  } else {
    let add = p =>
      switch (List.Assoc.find(edges, Piece.id(p), ~equal=Id.equal)) {
      | Some((Left, text)) => text @ [p]
      | Some((Right, text)) => [p, ...text]
      | None => [p]
      };
    let shown =
      CaretPreserving.transform(z, Zipper.MapPiece.of_segment(add));
    {
      ...shown,
      inserted: groups @ z.inserted,
    };
  };
};

/* Prefer the indicated term, then its enclosing call or tuple. */
let toggle = (z: Zipper.t, map, terms) => {
  let here = {
    let* id = Indicated.index(z);
    let visible =
      List.find(z.inserted, ~f=(g: Inserted.t) =>
        Id.equal(id, g.site) || Id.Set.mem(Inserted.ids([g]), id)
      );
    let for_site = site => {
      let groups =
        List.filter(z.inserted, ~f=(g: Inserted.t) =>
          Id.equal(g.site, site)
        );
      switch (groups) {
      | [_, ..._] => Some(hide(z, groups))
      | [] =>
        switch (Insertion.at(map, site)) {
        | [] => None
        | groups => Some(show(z, terms, groups))
        }
      };
    };
    switch (visible) {
    | Some(g) => for_site(g.site)
    | None =>
      let* info = Id.Map.find(map, id);
      List.find_map(
        [Info.id_of(info), ...Info.ancestors_of(info)],
        ~f=for_site,
      );
    };
  };
  Option.value(here, ~default=z);
};
