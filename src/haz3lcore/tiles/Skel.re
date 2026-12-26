open Util;
open Poly;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t =
  | Op(root)
  | Pre(root, t)
  | Post(t, root)
  | Bin(t, root, t)
and root = Aba.t(int, t);

let root =
  fun
  | Op(r)
  | Pre(r, _)
  | Post(_, r)
  | Bin(_, r, _) => r;

exception Input_contains_secondary;
exception Nonconvex_segment;

[@deriving show({ with_path: false })]
type ip = (int, Piece.t);

// Determines if two adjacent pieces (p1 left of p2) can be chained
// together in the skeleton. Only returns true for operators that
// should form a single chain node.
let is_chainable = (~sort, p1: Piece.t, p2: Piece.t): bool =>
  switch (p1, p2) {
  | (Grout({ shape: Concave, _ }), Grout({ shape: Concave, _ })) => true
  /* The ids for present and missing separators belong to the same
     sequence, so printing can tell which of its semicolons to omit. */
  | (Grout({ shape: Concave, _ }), Tile(t))
  | (Tile(t), Grout({ shape: Concave, _ })) =>
    Sort.is_member_list(sort) && Sort.equal(t.sort, sort) && Tile.is_semi(t)
  | (Tile(t1), Tile(t2)) =>
    let both_infix = () =>
      Mold.is_infix_op(Tile.mold(t1)) && Mold.is_infix_op(Tile.mold(t2));
    switch (t1.form, t2.form) {
    /* case rules chain with each other and their case header */
    | (Form.Compound(Case | Rule), Form.Compound(Rule)) => true
    | (Form.Compound(Comma), Form.Compound(Comma)) => both_infix()
    /* semicolons chain within a module or signature body */
    | (Form.Compound(CellJoin), Form.Compound(CellJoin)) =>
      both_infix()
      && Tile.mold(t1).out == Tile.mold(t2).out
      && Sort.is_member_list(Tile.mold(t1).out)
    /* sum-type + chains; label-based on purpose: unmolded + tokens
       get an infix Any-fallback mold and must chain too */
    | _ =>
      Tile.has_label_of(t1, Plus)
      && Tile.has_label_of(t2, Plus)
      && both_infix()
    };
  | _ => false
  };

/* two pieces Skel.mk reads alike: it reads a piece's shapes and how it
   chains (Skel.is_chainable), which a tile's form, sort and shards fix.
   A convex token chains with nothing (no compound form, not infix), so
   its shapes are all it reads */
let alike = (p: Piece.t, q: Piece.t): bool => {
  let operand = (t: Tile.t) =>
    switch (t.form) {
    | Tok(_) => Tile.shapes(t) == (Convex, Convex)
    | TokInfix(_)
    | Compound(_) => false
    };
  phys_equal(p, q)
  || (
    switch (p, q) {
    | (Grout(g), Grout(h)) => g.shape == h.shape
    /* a projector is a convex operand whatever its kind
       (ProjectorCore.shapes) */
    | (Projector(_), Projector(_)) => true
    | (Tile(s), Tile(t)) =>
      Tile.same_shape(s, t)
      || s.shards == t.shards
      && operand(s)
      && operand(t)
    | (Tile(_) | Grout(_) | Secondary(_) | Projector(_), _) => false
    }
  );
};

module Stacks = {
  [@deriving show({ with_path: false })]
  type skel = t;
  [@deriving show({ with_path: false })]
  type t = {
    output: list(skel),
    shunted: list(ip),
  };

  let empty = {
    output: [],
    shunted: [],
  };

  let rec pop_chain =
          (~sort, ~popped=[], shunted: list(ip)): (list(ip), list(ip)) =>
    switch (shunted) {
    | [] => (popped, shunted)
    | [hd, ...tl] =>
      switch (popped) {
      | [] => pop_chain(~sort, ~popped=[hd], tl)
      | [p, ..._] =>
        if (is_chainable(~sort, snd(hd), snd(p))) {
          pop_chain(~sort, ~popped=[hd, ...popped], tl);
        } else {
          (popped, shunted);
        }
      }
    };

  let shapes = (~sort: Sort.t, p: Piece.t): (Nib.Shape.t, Nib.Shape.t) =>
    switch (p) {
    | Grout({ shape: Concave, _ }) =>
      /* In Mod/Sig sort context, grout acts like a module/sig semicolon
         (very loose) so that incomplete syntax between module items
         doesn't absorb surrounding items into one broken body. */
      let prec =
        switch (sort) {
        | Mod
        | Sig => Precedence.mod_seq
        | Drv(_)
        | Any
        | Pat
        | Typ
        | TPat
        | Rul
        | Exp
        | MPat
        | Label => Precedence.concave_grout
        };
      (Concave(prec), Concave(prec));
    | Grout({ shape: Convex, _ } as g) => Grout.shapes(g)
    | Tile(t) => Tile.shapes(t)
    | Projector(pr) => ProjectorCore.shapes(pr)
    | Secondary(_) => raise(Input_contains_secondary)
    };

  /* Whether PREC, the left precedence of an incoming operator, leaves alone
     the chain on top of the shunted stack, whose right shape is R. */
  let stops_at = (~prec: option(Precedence.t), r: Nib.Shape.t): bool =>
    switch (prec, r) {
    | (Some(prec), Concave(prec')) =>
      Precedence.right_takes_operand(~left=prec', ~right=prec)
    | (None, _)
    | (_, Convex) => false
    };

  let rec push_output =
          (~sort: Sort.t, ~prec: option(Precedence.t)=?, stacks: t): t => {
    switch (stacks.shunted) {
    | [] => stacks
    | [(_, last), ..._] =>
      /* The top piece is the last of its chain, so it alone says whether to
         stop. Popping first would walk a list's whole chain of commas again
         for each comma. */
      let (_, r) = shapes(~sort, last);
      if (stops_at(~prec, r)) {
        stacks;
      } else {
        let (chain, shunted) = pop_chain(~sort, stacks.shunted);
        let (l, _) = shapes(~sort, snd(List.hd_exn(chain)));
        let is = List.map(~f=fst, chain);
        let chain_len = List.length(chain);
        let split_kids = (n: int): (list(skel), list(skel)) =>
          switch (ListUtil.split_n_opt(n, stacks.output)) {
          | Some(split) => Tuple2.map_fst(split, ~f=List.rev)
          | None => raise(Nonconvex_segment)
          };
        let output =
          switch (l, r) {
          | (Convex, Convex) =>
            let (kids, output) = split_kids(chain_len - 1);
            [Op(Aba.mk(is, kids)), ...output];
          | (Convex, Concave(_)) =>
            let (kids, output) = split_kids(chain_len);
            let (kids, r) = ListUtil.split_last(kids);
            [Pre(Aba.mk(is, kids), r), ...output];
          | (Concave(_), Convex) =>
            let (kids, output) = split_kids(chain_len);
            let (l, kids) = ListUtil.split_first(kids);
            [Post(l, Aba.mk(is, kids)), ...output];
          | (Concave(_), Concave(_)) =>
            let (kids, output) = split_kids(chain_len + 1);
            let (l, kids) = ListUtil.split_first(kids);
            let (kids, r) = ListUtil.split_last(kids);
            [Bin(l, Aba.mk(is, kids), r), ...output];
          };
        push_output(
          ~sort,
          ~prec?,
          {
            shunted,
            output,
          },
        );
      };
    };
  };

  let push_shunted = (~sort: Sort.t, (_, p) as ip: ip, stacks: t): t => {
    let (l, _) = shapes(~sort, p);
    let stacks =
      switch (l) {
      | Convex => stacks
      | Concave(prec) => push_output(~sort, ~prec, stacks)
      };
    {
      ...stacks,
      shunted: [ip, ...stacks.shunted],
    };
  };

  let finish = (~sort: Sort.t, stacks) => push_output(~sort, stacks);
};

let mk = (~sort=Sort.Exp, seg: list(ip)): t => {
  let stacks =
    seg
    |> List.fold_left(
         ~f=Fun.flip(Stacks.push_shunted(~sort)),
         ~init=Stacks.empty,
       )
    |> Stacks.finish(~sort);
  List.hd(stacks.output) |> OptUtil.get_or_raise(Nonconvex_segment);
};

/* The skeleton carries indices into the level. Keep it when all its
   operators and operands read alike, moving the indices if whitespace
   or comments shifted them. The caller supplies the same root sort. */
let reuse =
    (~prev: option((list(Piece.t), t)), seg: list(Piece.t)): option(t) =>
  switch (prev) {
  | Some((ps, sk)) when phys_equal(ps, seg) => Some(sk)
  | Some((ps, sk)) =>
    /* at[i]: where old piece i is now */
    let at = Array.create(~len=List.length(ps), 0);
    let rec pair = (i, j, ps: list(Piece.t), qs: list(Piece.t), moved) =>
      switch (ps, qs) {
      | ([p, ...ps], _) when Piece.is_secondary(p) =>
        pair(i + 1, j, ps, qs, moved)
      | (_, [q, ...qs]) when Piece.is_secondary(q) =>
        pair(i, j + 1, ps, qs, moved)
      | ([p, ...ps], [q, ...qs]) when alike(p, q) =>
        at[i] = j;
        pair(i + 1, j + 1, ps, qs, moved || i != j);
      | ([], []) => Some(moved)
      | _ => None
      };
    let rec move = (sk: t): t => {
      let root = ((is, ks): root) => (
        List.map(~f=i => at[i], is),
        List.map(~f=move, ks),
      );
      switch (sk) {
      | Op(r) => Op(root(r))
      | Pre(r, k) => Pre(root(r), move(k))
      | Post(k, r) => Post(move(k), root(r))
      | Bin(l, r, k) => Bin(move(l), root(r), move(k))
      };
    };
    switch (pair(0, 0, ps, seg, false)) {
    | Some(false) => Some(sk)
    | Some(true) => Some(move(sk))
    | None => None
    };
  | None => None
  };

let rec range = (skel: t): (int, int) =>
  switch (skel) {
  | Op(root) => (Aba.first_a(root), Aba.last_a(root))
  | Pre(root, skel) => (Aba.first_a(root), snd(range(skel)))
  | Post(skel, root) => (fst(range(skel)), Aba.last_a(root))
  | Bin(l, _, r) => (fst(range(l)), snd(range(r)))
  };
