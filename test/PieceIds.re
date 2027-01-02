open Haz3lcore;

/* No id stands twice in a program: ids are what statics, results, decorations
   and reassembly go by. The pieces are those of the whole program, with what is
   in projectors, blanks and comments. One id may stand on several pieces only
   if they are shards of one tile that is not whole, and each shard once:
   `let x = 1` and an `in` further on are two pieces of the one form that
   they will be. In a result, the fold of a function has the function's id, so
   that a mark on the function is drawn on the fold. */
let by_id = (~on_duplicate, seg: Segment.t) => {
  let seen: Hashtbl.t(Util.Id.t, list(Piece.t)) =
    Hashtbl.create((module Util.Id.Key));
  let are_apart = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) =>
      Form.equal(t.form, u.form)
      && !
           List.exists(t.shards, ~f=i =>
             List.mem(u.shards, i, ~equal=Int.equal)
           )
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
    };
  let rec visit = (~folds, p: Piece.t) => {
    let id = Piece.id(p);
    let others =
      Hashtbl.find_multi(seen, id)
      |> List.filter(~f=q => !List.mem(folds, q, ~equal=phys_equal));
    if (!List.for_all(others, ~f=are_apart(p))) {
      on_duplicate(id, p, others);
    };
    Hashtbl.add_multi(seen, ~key=id, ~data=p);
    switch (p) {
    | Tile(t) => List.iter(t.children, ~f=List.iter(~f=visit(~folds)))
    | Projector({ kind: Fold, syntax, _ }) =>
      visit(~folds=[p, ...folds], syntax)
    | Projector({ syntax, _ }) => visit(~folds, syntax)
    | Grout(_)
    | Secondary(_) => ()
    };
  };
  List.iter(seg, ~f=visit(~folds=[]));
  seen;
};

let iter_duplicates = (seg: Segment.t, ~f) =>
  ignore(by_id(~on_duplicate=f, seg));

let duplicate_ids = seg => {
  let count = ref(0);
  iter_duplicates(seg, ~f=(_, _, _) => Int.incr(count));
  count^;
};
