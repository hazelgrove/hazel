open Outline;

/* Link to a parent by id. An edit to one member replaces the enclosing
   module's entry, but none of its other members need a new link. */
type t = {
  roots: Outline.t,
  /* The row can change without any of its pieces changing owners. */
  by_piece: Id.Map.t(Id.t),
  by_entry: Id.Map.t((entry, option(Id.t))),
};
let empty = {
  roots: [],
  by_piece: Id.Map.empty,
  by_entry: Id.Map.empty,
};

let update = (old, roots) =>
  if (phys_equal(old.roots, roots)) {
    old;
  } else {
    let index = ref(old.by_piece);
    let rows = ref(old.by_entry);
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
      let same =
        Option.exists(prev, ~f=p => List.equal(Id.equal, p.owned, e.owned));
      if (!same) {
        Option.iter(prev, ~f=remove);
      };
      add := [(e, parent, same), ...add^];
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
          rows := Id.Map.remove(rows^, e.id);
          remove(e);
          diff(Some(e.id), e.children, []);
        },
        previous,
      );
    };
    diff(None, old.roots, roots);
    /* Changing an item's extent can move pieces between siblings. Apply
       all additions after the removals, whichever sibling came first. */
    List.iter(
      add^,
      ~f=((e, parent, same)) => {
        rows := Id.Map.set(rows^, ~key=e.id, ~data=(e, parent));
        if (!same) {
          List.iter(e.owned, ~f=key =>
            index := Id.Map.set(index^, ~key, ~data=e.id)
          );
        };
      },
    );
    {
      roots,
      by_piece: index^,
      by_entry: rows^,
    };
  };

let of_piece = (t, id) => {
  let rec up = (path, id) =>
    switch (Id.Map.find(t.by_entry, id)) {
    | None => path
    | Some((e, None)) => [e, ...path]
    | Some((e, Some(parent))) => up([e, ...path], parent)
    };
  Option.value_map(Id.Map.find(t.by_piece, id), ~default=[], ~f=up([]));
};

let at_caret = (~jumped=?, t, z: Zipper.t) => {
  let path = id =>
    switch (of_piece(t, id)) {
    | [] => None
    | entries => Some(entries)
    };
  /* A semicolon can carry a diagnostic on the enclosing expression.
     For navigation, prefer the adjacent item on either side of it. */
  let content = p => Piece.is_semi(p) ? None : Some(Piece.id(p));
  /* A one-character operator between two terms cannot be indicated.
     Move.jump_to_tile lands just after it, at the same position as a
     jump to the term on the right. Honour that choice at this boundary. */
  let indicated =
    switch (jumped, z.caret) {
    | (Some(id), Outer)
        when
          Option.exists(List.last(fst(Zipper.sibs_with_sel(z))), ~f=p =>
            Id.equal(Piece.id(p), id)
          ) =>
      Some(id)
    | (None, Outer)
    | (_, Inner(_))
    | (Some(_), Outer) =>
      Option.bind(Indicated.at_caret(z), ~f=i => content(i.piece))
    };
  switch (Option.bind(indicated, ~f=path)) {
  | Some(entries) => entries
  | None =>
    /* Between definitions or in a comment, try the closest content
       before falling back to the surrounding tile. */
    let (left, _) as sibs = Zipper.sibs_with_sel(z);
    let (l, r) = Siblings.neighbors(Siblings.trim_secondary(sibs));
    /* Separators aren't in an item's core. Just after typing a
       semicolon, stay on the item the user has finished. */
    let finished =
      switch (List.last(left)) {
      | Some(p) when Piece.is_semi(p) =>
        Option.map(
          Segment.prev_content(
            ~skip=Piece.is_secondary,
            left,
            List.length(left) - 1,
          ),
          ~f=snd,
        )
      | _ => None
      };
    let nearby =
      List.filter_map([finished, r, l], ~f=Option.bind(~f=content));
    let above =
      List.map(z.relatives.ancestors, ~f=((a: Ancestor.t, _)) => a.id);
    Option.value(List.find_map(nearby @ above, ~f=path), ~default=[]);
  };
};
