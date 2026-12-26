open Outline;

/* Link to a parent by id. An edit to one member replaces the enclosing
   module's entry, but none of its other members need a new link. */
type t = {
  roots: Outline.t,
  by_piece: Id.Map.t((entry, option(Id.t))),
};
let empty = {
  roots: [],
  by_piece: Id.Map.empty,
};

let update = (old, roots) =>
  if (phys_equal(old.roots, roots)) {
    old;
  } else {
    let index = ref(old.by_piece);
    let add = ref([]);
    let remove = e =>
      List.iter(e.owned, ~f=id => index := Id.Map.remove(index^, id));
    let rec diff = (parent, before, after) =>
      switch (before, after) {
      | ([], []) => ()
      | ([p, ...ps], [e, ...es]) when phys_equal(p, e) =>
        diff(parent, ps, es)
      | ([p, ...ps], [e, ...es]) when Id.equal(p.id, e.id) =>
        replace(parent, Some(p), e);
        diff(parent, ps, es);
      | _ =>
        /* An insertion, removal or move displaced siblings. Match just
           that remaining part by id. */
        realign(parent, before, after)
      }
    and replace = (parent, prev, e) => {
      Option.iter(prev, ~f=remove);
      add := [(e, parent), ...add^];
      diff(
        Some(e.id),
        Option.value_map(prev, ~f=p => p.children, ~default=[]),
        e.children,
      );
    }
    and realign = (parent, before, after) => {
      let previous = Stdlib.Hashtbl.create(List.length(before));
      List.iter(before, ~f=e => Stdlib.Hashtbl.replace(previous, e.id, e));
      List.iter(
        after,
        ~f=e => {
          let prev = Stdlib.Hashtbl.find_opt(previous, e.id);
          Stdlib.Hashtbl.remove(previous, e.id);
          if (!Option.exists(prev, ~f=phys_equal(e))) {
            replace(parent, prev, e);
          };
        },
      );
      Stdlib.Hashtbl.iter(
        (_, e) => {
          remove(e);
          diff(Some(e.id), e.children, []);
        },
        previous,
      );
    };
    diff(None, old.roots, roots);
    /* Changing an item's extent can move pieces between siblings. Apply
       all additions after the removals, whichever sibling came first. */
    List.iter(add^, ~f=((e, _) as data) =>
      List.iter(e.owned, ~f=key => index := Id.Map.set(index^, ~key, ~data))
    );
    {
      roots,
      by_piece: index^,
    };
  };

let of_piece = (t, id) => {
  let rec up = (path, id) =>
    switch (Id.Map.find(t.by_piece, id)) {
    | None => path
    | Some((e, None)) => [e, ...path]
    | Some((e, Some(parent))) => up([e, ...path], parent)
    };
  up([], id);
};

let at_caret = (t, z) => {
  let path = id =>
    switch (of_piece(t, id)) {
    | [] => None
    | entries => Some(entries)
    };
  switch (
    Option.bind(Indicated.at_caret(z), ~f=i => path(Piece.id(i.piece)))
  ) {
  | Some(entries) => entries
  | None =>
    /* Between definitions or in a comment, try the closest content
       before falling back to the surrounding tile. */
    let (l, r) =
      Siblings.neighbors(Siblings.trim_secondary(Zipper.sibs_with_sel(z)));
    let nearby = List.filter_map([r, l], ~f=Option.map(~f=Piece.id));
    let above =
      List.map(z.relatives.ancestors, ~f=((a: Ancestor.t, _)) => a.id);
    Option.value(List.find_map(nearby @ above, ~f=path), ~default=[]);
  };
};
