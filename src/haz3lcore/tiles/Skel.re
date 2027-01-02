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
let is_chainable = (p1: Piece.t, p2: Piece.t): bool =>
  switch (p1, p2) {
  | (Grout({ shape: Concave, _ }), Grout({ shape: Concave, _ })) => true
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
      && (Tile.mold(t1).out == Sort.Mod || Tile.mold(t1).out == Sort.Sig)
    /* sum-type + chains; label-based on purpose: unmolded + tokens
       get an infix Any-fallback mold and must chain too */
    | _ =>
      Tile.has_label_of(t1, Plus)
      && Tile.has_label_of(t2, Plus)
      && both_infix()
    };
  | _ => false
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
          (~popped=[], shunted: list(ip)): (list(ip), list(ip)) =>
    switch (shunted) {
    | [] => (popped, shunted)
    | [hd, ...tl] =>
      switch (popped) {
      | [] => pop_chain(~popped=[hd], tl)
      | [p, ..._] =>
        if (is_chainable(snd(hd), snd(p))) {
          pop_chain(~popped=[hd, ...popped], tl);
        } else {
          (popped, shunted);
        }
      }
    };

  let shapes = (~sort: Sort.t, p: Piece.t): (Nib.Shape.t, Nib.Shape.t) =>
    switch (p) {
    | Grout({ shape: Concave, _ }) =>
      /* A missing separator binds more loosely than a declaration but
         more tightly than a written semicolon in either kind of body. */
      let prec =
        switch (sort) {
        | Mod
        | Sig => Precedence.mod_gap
        | Drv(_)
        | Any
        | Pat
        | Typ
        | TPat
        | Rul
        | Exp
        | Hyp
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
        let (chain, shunted) = pop_chain(stacks.shunted);
        let (l, _) = shapes(~sort, snd(List.hd_exn(chain)));
        let is = List.map(~f=fst, chain);
        let chain_len = List.length(chain);
        let split_kids = (n: int): (list(skel), list(skel)) =>
          try(
            ListUtil.split_n(n, stacks.output) |> Tuple2.map_fst(~f=List.rev)
          ) {
          | Invalid_argument(_) =>
            failwith("Skel.push_output: split_kids: index out of bounds")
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

let rec range = (skel: t): (int, int) =>
  switch (skel) {
  | Op(root) => (Aba.first_a(root), Aba.last_a(root))
  | Pre(root, skel) => (Aba.first_a(root), snd(range(skel)))
  | Post(skel, root) => (fst(range(skel)), Aba.last_a(root))
  | Bin(l, _, r) => (fst(range(l)), snd(range(r)))
  };

/* Does some subtree of the skel span exactly the pieces first..last?
   Chained roots (commas, case rules) carry subtrees between their
   tokens, so those count too. */
let rec has_range = ((first, last) as wanted, skel: t): bool => {
  let op = root(skel);
  let start = Aba.first_a(op);
  let stop = Aba.last_a(op);
  /* Only a subtree containing the whole operator can span it. Avoid
     computing every ancestor's range on the way down a long chain. */
  switch (skel) {
  | Bin(l, _, _)
  | Post(l, _) when last < start => has_range(wanted, l)
  | Bin(_, _, r)
  | Pre(_, r) when first > stop => has_range(wanted, r)
  | Op(_)
  | Pre(_, _)
  | Post(_, _)
  | Bin(_, _, _) =>
    if (first <= start && stop <= last) {
      range(skel) == wanted;
    } else {
      first > start
      && last < stop
      && List.exists(Aba.get_bs(op), ~f=has_range(wanted));
    }
  };
};
