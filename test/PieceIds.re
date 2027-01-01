open Haz3lcore;

/* No id stands twice in a program: ids are what statics, results, decorations
   and reassembly go by. The pieces are those of the whole program, with what is
   in projectors, blanks and comments. One id may stand on several pieces only
   if they are shards of one tile that is not whole, and each shard once:
   `let x = 1` and an `in` further on are two pieces of the one form that
   they will be. In a result, the fold of a function has the function's id, so
   that a mark on the function is drawn on the fold. */
let pieces_by_id = (~result=false, ~on_duplicate, segment) => {
  let seen: Hashtbl.t(Util.Id.t, list(Piece.t)) =
    Hashtbl.create((module Util.Id.Key));
  /* ExpToSegment.fold_fun_if can put parentheses around the function.
     Only the head of what is hidden may have the fold's id, never a piece
     nested in it. */
  let rec represents = (p, pieces: Segment.t) =>
    switch (List.filter(pieces, ~f=q => !Piece.is_secondary(q))) {
    | [Tile({ form: Form.Compound(Parens), children: [inside], _ })] =>
      represents(p, inside)
    | [head, ..._] => phys_equal(head, p)
    | [] => false
    };
  let may_share = (p: Piece.t, q: Piece.t) =>
    switch (p, q) {
    | (Tile(t), Tile(u)) =>
      Form.equal(t.form, u.form)
      && !
           List.exists(t.shards, ~f=i =>
             List.mem(u.shards, i, ~equal=Int.equal)
           )
    | (Tile(_), Projector({ kind: Fold, syntax, _ })) when result =>
      represents(p, [syntax])
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
    };
  let rec visit = (p: Piece.t) => {
    let id = Piece.id(p);
    let others = Hashtbl.find_multi(seen, id);
    if (!List.for_all(others, ~f=may_share(p))) {
      on_duplicate(id, [p, ...others]);
    };
    Hashtbl.add_multi(seen, ~key=id, ~data=p);
    switch (p) {
    | Tile(t) => List.iter(t.children, ~f=List.iter(~f=visit))
    | Projector({ syntax, _ }) => visit(syntax)
    | Grout(_)
    | Secondary(_) => ()
    };
  };
  List.iter(segment, ~f=visit);
  seen;
};

let duplicate_ids = seg => {
  let count = ref(0);
  ignore(pieces_by_id(~on_duplicate=(_, _) => Int.incr(count), seg));
  count^;
};
