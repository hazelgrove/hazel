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

/* The same shapes and the same possible chains, at any sort.
   A convex token cannot chain, even with an unmolded plus. Its
   spelling affects the term but never the grouping. */
let same_input = (a: Piece.t, b: Piece.t) =>
  phys_equal(a, b)
  || (
    switch (a, b) {
    | (Tile(x), Tile(y)) =>
      Tile.same_header(x, y)
      || (
        switch (x.form, y.form) {
        | (Tok(_), Tok(_)) => Piece.is_convex(a) && Piece.is_convex(b)
        | _ => false
        }
      )
    | (Secondary(_), Secondary(_)) => true
    | _ => false
    }
  );

module Stacks = {
  [@deriving show({ with_path: false })]
  type skel = t;
  [@deriving show({ with_path: false })]
  type pending = {
    index: int,
    piece: Piece.t,
    left: Nib.Shape.t,
    right: Nib.Shape.t,
  };
  [@deriving show({ with_path: false })]
  type t = {
    output: list(skel),
    shunted: list(pending),
  };

  let empty = {
    output: [],
    shunted: [],
  };

  let rec pop_chain =
          (~popped=[], shunted: list(pending))
          : (list(pending), list(pending)) =>
    switch (shunted) {
    | [] => (popped, shunted)
    | [hd, ...tl] =>
      switch (popped) {
      | [] => pop_chain(~popped=[hd], tl)
      | [p, ..._] =>
        if (is_chainable(hd.piece, p.piece)) {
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
    switch (prec) {
    | Some(right) => Nib.Shape.right_takes_operand(~right, r)
    | None => false
    };

  let rec push_output = (~prec: option(Precedence.t)=?, stacks: t): t => {
    switch (stacks.shunted) {
    | [] => stacks
    | [{ right: r, _ }, ..._] =>
      if (stops_at(~prec, r)) {
        stacks;
      } else {
        let (chain, shunted) = pop_chain(stacks.shunted);
        let l = List.hd_exn(chain).left;
        let is = List.map(~f=op => op.index, chain);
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
          ~prec?,
          {
            shunted,
            output,
          },
        );
      }
    };
  };

  let push_shunted = (~sort: Sort.t, (index, piece): ip, stacks: t): t => {
    let (left, right) = shapes(~sort, piece);
    let stacks =
      switch (left) {
      | Convex => stacks
      | Concave(prec) => push_output(~prec, stacks)
      };
    /* In `A : + + A :: []` each prefix ends where the expression colon
       ends. Inherit its right shape on push so popping a run stays linear. */
    let right =
      switch (piece, stacks.shunted) {
      | (
          Tile({ form: Compound(SumSingle), _ }),
          [
            {
              piece:
                Tile(
                  { form: Compound(TypeAsc), sort: Exp, _ } |
                  { form: Compound(SumSingle), _ },
                ),
              right,
              _,
            },
            ..._,
          ],
        ) => right
      /* An intervening operator such as an arrow starts its own operand.
         Everywhere else the piece keeps its ordinary precedence. */
      | _ => right
      };
    {
      ...stacks,
      shunted: [
        {
          index,
          piece,
          left,
          right,
        },
        ...stacks.shunted,
      ],
    };
  };

  let finish = stacks => push_output(stacks);
};

let mk = (~sort=Sort.Exp, seg: list(ip)): t => {
  let stacks =
    seg
    |> List.fold_left(
         ~f=Fun.flip(Stacks.push_shunted(~sort)),
         ~init=Stacks.empty,
       )
    |> Stacks.finish;
  List.hd(stacks.output) |> OptUtil.get_or_raise(Nonconvex_segment);
};

let rec range = (skel: t): (int, int) =>
  switch (skel) {
  | Op(root) => (Aba.first_a(root), Aba.last_a(root))
  | Pre(root, skel) => (Aba.first_a(root), snd(range(skel)))
  | Post(skel, root) => (fst(range(skel)), Aba.last_a(root))
  | Bin(l, _, r) => (fst(range(l)), snd(range(r)))
  };
