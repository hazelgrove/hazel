open Zipper;
open Util;
open OptUtil.Syntax;
open Poly;

/* [t] heads a member at [sort]: `let`, `type`, `module` at Mod */
let heads_member = (sort: Sort.t, t: Token.t): bool =>
  switch (Form.Expansion.try_get(sort, t)) {
  | Some((label, _)) => Form.is_member_label(label)
  | None => false
  };

/* the level of the line the caret's level starts on, mid-line: a tile's
   line's, and a member list's its module's member level */
let rec line_of = (ancestors: Ancestors.t): option(int) =>
  switch (ancestors) {
  | [] => None
  | [(a, (pre, _)), ...rest] =>
    let level =
      MemberLines.level_at(
        ~line=line_of(rest),
        Array.of_list(pre),
        List.length(pre),
      );
    Some(MemberLines.child_level(Ancestor.sort(a), level));
  };

/* a member head typed where a member line starts, after a member not open
   on the right, starts a member there, as after the member's `;`: the
   member level's sort, not the expression's the line follows */
let member_head_sort = (t: Token.t, z: t, ~root): option(Sort.t) =>
  if (!heads_member(Sort.Mod, t) && !heads_member(Sort.Sig, t)) {
    None;
  } else {
    let ancestors = z.relatives.ancestors;
    MemberLines.member_line_sort(
      ~sort=Ancestors.sort(root, ancestors),
      ~line=() => line_of(ancestors),
      fst(z.relatives.siblings),
    )
    |> Option.filter(~f=heads_member(_, t));
  };
/* What Form.Expansion.typed asks about the place of the caret. */
let place = (~token=?, z: t, ~root): Form.Expansion.place => {
  local:
    switch (Option.bind(token, ~f=t => member_head_sort(t, z, ~root))) {
    | Some(sort) => sort
    | None => Relatives.sort(~root, z.relatives)
    },
  parent: Ancestors.sort(root, z.relatives.ancestors),
  in_case:
    lazy(
      List.exists(
        ~f=
          (p: Piece.t) =>
            switch (p) {
            | Tile({ shards: [0], _ } as t) => Tile.is_case(t)
            | Tile(_)
            | Grout(_)
            | Secondary(_)
            | Projector(_) => false
            },
        fst(z.relatives.siblings),
      )
      || Option.exists(Ancestors.parent(z.relatives.ancestors), ~f=a =>
           Form.has_label_of(a.form, Case)
         )
    ),
};

let insert_indentation_spaces = (~root, ~linebreak_id: Id.t, z: t): t => {
  let seg = Zipper.unselect_and_zip(z);
  let indent_level =
    Indentation.level_of(~root, ~target_id=linebreak_id, seg);
  let spaces = Indentation.make_indent_spaces(indent_level);
  if (List.is_empty(spaces)) {
    z;
  } else {
    Zipper.put_down_seg(Left, spaces, z);
  };
};

/* Shared core for insert_shard and insert_shard_inplace.
 * The only difference is the put_down function used.
 * auto_indent applies only to linebreak insertion; the inplace
 * variant passes false since indentation insertion reassembles. */
let insert_shard_core =
    (
      ~put_down: (Segment.t, t) => t,
      ~auto_indent: bool,
      ~id: Id.t,
      t: Token.t,
      z: t,
      ~root,
    )
    : t => {
  let z = destroy_selection(z);
  if (Token.is_secondary(t)) {
    let z = put_down([Piece.mk_secondary(id, t)], z);
    if (auto_indent && t == Token.linebreak) {
      insert_indentation_spaces(~root, ~linebreak_id=id, z);
    } else {
      z;
    };
  } else {
    let (sort, label, delim_d) =
      Form.Expansion.typed(place(~token=t, z, ~root), t);
    let (form, sort) = Form.classify_label(sort, label);
    let shard =
      Tile.split_shards(id, form, sort, List.mapi(~f=(i, _) => i, label))
      |> (Direction.equal(delim_d, Right) ? List.last_exn : List.hd_exn);
    put_down([Tile(shard)], z);
  };
};

/* A module's `let x = 1` is finished as it is, where an expression's waits for
 * its `in`. So an `in` typed in the member that such a head starts makes it an
 * expression's head, as the text `let x = 1 in x;` is read. So it does where the
 * member above still wants an expression, as in `let y =` with `let x = 1 in x`
 * on the next line: that is then the definition of `y`. [tok] is the token to
 * insert. If it goes on to a longer word, as `index`, remolding the level makes
 * the head a member's again. */
let retype_member_head = (~tok: Token.t, z: t, ~root): t => {
  let retyped = (t: Tile.t): option(Piece.t) => {
    let shards = Tile.effective_label(t);
    let* first = List.hd(shards);
    let* (label, _) = Form.Expansion.try_get(Exp, first);
    if (FormLabel.equal(label, shards @ [tok])) {
      let (form, sort) = Form.classify_label(Exp, label);
      Some(
        Piece.Tile({
          ...t,
          form,
          sort,
        }),
      );
    } else {
      None;
    };
  };
  /* is what follows [rev] at a module's member level? */
  let in_members = (rev: Segment.t) => {
    let ancestors = z.relatives.ancestors;
    switch (
      MemberLines.holding_level(
        ~sort=Ancestors.sort(root, ancestors),
        ~line=() => line_of(ancestors),
        Array.of_list(List.rev(rev)),
      )
    ) {
    | Some((sort, _, _)) => Sort.equal(sort, Mod)
    | None => false
    };
  };
  /* The member above goes on with an expression, as after its `=`.
     The label of an expression's dot can itself be a broken expression:
     `x.\nlet a = 1 in a`. A dot in a type expects a type's label. */
  let wants_exp = (p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      let (_, r) = Tile.nibs(t);
      !Nib.Shape.equal(r.shape, Convex)
      && (
        Sort.equal(r.sort, Exp)
        || Sort.equal(r.sort, Label)
        && Sort.equal(t.sort, Exp)
      );
    | Grout(_)
    | Secondary(_)
    | Projector(_) => false
    };
  let rec starts_member_or_exp = (rev: Segment.t) =>
    switch (rev) {
    | [] => in_members([])
    | [Secondary(_), ...rev] => starts_member_or_exp(rev)
    | [Tile(t), ..._] when MemberLines.opens_members(t) => true
    | [(Tile(_) | Grout(_) | Projector(_)) as p, ...rev] =>
      (MemberLines.is_member_sep(p) || wants_exp(p)) && in_members(rev)
    };
  /* back to the nearest head that can take the token, in the caret's member: a
     `;`, or a grout for a missing one, ends the member before. The grout at the
     caret is there for the token's own place */
  let rec go = (~at_caret, after: Segment.t, rev: Segment.t) =>
    switch (rev) {
    | [] => None
    | [Tile(t) as p, ...before] =>
      switch (retyped(t)) {
      | Some(p) =>
        starts_member_or_exp(before)
          ? Some(List.rev_append(before, [p, ...after])) : None
      | None =>
        MemberLines.is_member_sep(p)
          ? None : go(~at_caret=false, [p, ...after], before)
      }
    | [Secondary(_) as p, ...before] => go(~at_caret, [p, ...after], before)
    | [Grout(_) as p, ...before] =>
      !at_caret && MemberLines.is_member_sep(p)
        ? None : go(~at_caret, [p, ...after], before)
    | [Projector(_) as p, ...before] =>
      go(~at_caret=false, [p, ...after], before)
    };
  let (l, r) = z.relatives.siblings;
  switch (go(~at_caret=true, [], List.rev(l))) {
  | Some(l) => update_siblings(_ => (l, r), z)
  | None => z
  };
};

/* Insert a new shard based on token `t` on the `d`-side of the caret */
let insert_shard =
    (
      ~auto_indent: bool=true,
      ~id: Id.t,
      ~d: Direction.t,
      t: Token.t,
      z: t,
      ~root,
    )
    : t => {
  let z = String.equal(t, "in") ? retype_member_head(~tok=t, z, ~root) : z;
  if (Option.is_some(Zipper.find_missing_shard(t, z))) {
    let z = destroy_selection(z);
    let target = Zipper.find_missing_shard(t, z) |> Option.value_exn;
    Zipper.put_down_seg(d, [Tile(target)], z);
  } else {
    insert_shard_core(
      ~put_down=Zipper.put_down_seg(d),
      ~auto_indent,
      ~id,
      t,
      z,
      ~root,
    );
  };
};

/* Replace `d`-neighbor shard with a new one based on token `t`.
 * `~id` overrides the default id choice (adjacent monotile or fresh);
 * used by merge_or_noop to keep a tile's id through a shard merge. */
let replace_shard =
    (~auto_indent: bool=true, ~id=?, d: Direction.t, t: Token.t, z: t, ~root)
    : option(t) => {
  let id =
    switch (id) {
    | Some(id) => id
    | None => Zipper.adjacent_monotile_or_new_id(d, z)
    };
  let+ z = delete(d, z);
  insert_shard(~auto_indent, ~id, ~d, t, z, ~root);
};

/* Like insert_shard but uses put_down_no_reassemble (no adj_pos,
 * no reassembly). For Inner caret edits where adj_pos would flatten
 * ancestors and reassembly would absorb the token back. */
let insert_shard_inplace = (~id: Id.t, t: Token.t, z: t, ~root): t =>
  insert_shard_core(
    ~put_down=Zipper.put_down_no_reassemble,
    ~auto_indent=false,
    ~id,
    t,
    z,
    ~root,
  );

/* Like replace_shard but without cursor position adjustment.
 * Used when caret is Inner — the token is replaced in-place
 * and the caret stays inside the right neighbor.
 * For secondary pieces (comments, whitespace), directly swaps
 * the piece in siblings to avoid reassembly introducing grout. */
let replace_shard_inplace =
    (d: Direction.t, t: Token.t, z: t, ~root): option(t) => {
  let neighbor = Siblings.neighbor(d, z.relatives.siblings);
  switch (neighbor) {
  | Some(Secondary(w)) when Token.is_secondary(t) =>
    /* Direct replacement: swap the secondary piece in siblings */
    let new_piece = Piece.Secondary(Secondary.mk(w.id, t));
    let (l, r) = z.relatives.siblings;
    let siblings =
      switch (d) {
      | Right =>
        switch (r) {
        | [_, ...rest] => (l, [new_piece, ...rest])
        | _ => (l, r)
        }
      | Left =>
        switch (List.rev(l)) {
        | [_, ...rest] => (List.rev([new_piece, ...rest]), r)
        | _ => (l, r)
        }
      };
    Some({
      ...z,
      relatives: {
        ...z.relatives,
        siblings,
      },
    });
  | _ =>
    let id = Zipper.adjacent_monotile_or_new_id(d, z);
    let+ z = delete(d, z);
    insert_shard_inplace(~id, t, z, ~root);
  };
};

/* True unless the caret is at a bare segment edge (no left neighbor, no
 * ancestor). At a bare edge, a token-merge may need the reassemble/rescan
 * that the general insert path provides; everywhere else the merged token
 * has an enclosing tile/form the caret must not escape. */
let keep_caret_inside_on_append = (z: t): bool =>
  Option.is_some(Siblings.neighbor(Left, z.relatives.siblings))
  || !List.is_empty(z.relatives.ancestors);

[@deriving (show({ with_path: false }), sexp, yojson)]
type appendability = option((Direction.t, Token.t));

/* This papers over an edge case which needs non-local rematching
 * to handle properly. Consider inserting an opening parens at `f(g|)`.
 * Without this check, this would result in the closing parens being
 * rematched with the inserted opening parens, orphaning the leftmost
 * opening parens. This in itself is fine. However, when entering
 * the subsequent closing parens in the middle of the resulting empty
 * ap, it will not be rematched, as the closing parens will be inside
 * the bidelmited segment of the ap, and so will not rematch with the
 * opening parens outside it. In principle this could be resolved in
 * two ways. Either with a more complete reparsing solution which
 * matches across segments, or by non-local rematching within a
 * segment (if we set it up so the inserted closing parens matches
 * with the adjacent opening one and thus does not end up an orphan
 * in the bidelimited segement). In absence of either of these
 * mechanisms, we need this hack is required. */
let parens_edge_case = (char: string, z: t): bool =>
  switch (
    char,
    Zipper.neighbor_token(Right, z),
    Siblings.neighbor(Right, z.relatives.siblings),
  ) {
  | ("[", Some("]"), None)
  | ("(", Some(")"), None) => true
  | _ => false
  };

/* Check if the RIGHT sibling (without disassembly) is a multi-shard
 * tile that has its form's leading delimiter, complete or not
 * (`let x = 1` before its `in` is typed). Only block rightward merges
 * (where a new token would steal that delimiter and cause shard theft
 * during rescan). A tile that lost it starts with a later one, such as
 * the `=` of a deleted `let`, and `!` typed before that makes `!=`.
 * Leftward merges (extending the trailing delimiter) are legitimate
 * editing (e.g., typing after `in` to make `inner`). */
let has_multishard_right_sibling = (z: t): bool =>
  switch (Siblings.neighbor(Right, z.relatives.siblings)) {
  | Some(Tile(t)) => Tile.has_end(Left, t) && List.length(t.shards) > 1
  | Some(Grout(_) | Secondary(_) | Projector(_))
  | None => false
  };

/* A symbol typed beside a hole that stands only for a missing operand joins
 * the symbol across the hole: `::` typed into `1end` is one token, though the
 * first `:` has a hole after it, and so is `->` when its `-` comes last. */
let step_over_hole = (char: string, z: t): t => {
  let joins = (t: Tile.t, join) =>
    switch (Tile.effective_label(t)) {
    | [tok] => Token.is_potential_token(join(tok))
    | []
    | [_, _, ..._] => false
    };
  let (pre, suf) = z.relatives.siblings;
  let step = d => move(d, z) |> Option.value(~default=z);
  z.caret == Outer && Token.is_potential_operator(char)
    ? switch (List.rev(pre), suf) {
      | ([Grout({ shape: Convex, spaces: 0, _ }), Tile(t), ..._], _)
          when joins(t, Token.append(_, char)) =>
        step(Left)
      /* Keep sibling_appendability's left bias. In >|?+ the = can
         extend > without stepping over the hole to make =+. */
      | ([Tile(t), ..._], _) when joins(t, Token.append(_, char)) => z
      | (_, [Grout({ shape: Convex, spaces: 0, _ }), Tile(t), ..._])
          when joins(t, Token.append(char)) =>
        step(Right)
      | _ => z
      }
    : z;
};

/* Decide which if any sibling we can append `char` to.
 * We bias towards the left sibling */
let sibling_appendability = (char: string, z: t): appendability =>
  switch (neighbor_tokens(z)) {
  | (Some(t), _)
      when
        Token.is_potential_token(Token.append(t, char))
        && !parens_edge_case(char, z) =>
    Some((Left, Token.append(t, char)))
  | (_, Some(t))
      when
        Token.is_potential_token(Token.append(char, t))
        && !parens_edge_case(char, z)
        && !has_multishard_right_sibling(z) =>
    Some((Right, Token.append(char, t)))
  | _ => None
  };

/* If the insertion will 'fill a hole', i.e. replace an
 * existing grout,we make a best-effort approach to transfer
 * the UUID. See also Destruct.capture. The spaces the hole owes
 * go where it was. */
let preserve_grout_id = (char: string, z: t): (Id.t, t) => {
  let owed = g => List.map(Grout.owed_spaces(g), ~f=Piece.secondary);
  switch (Siblings.neighbors(z.relatives.siblings)) {
  | _ when Token.is_comment_delim(char) || Token.is_secondary(char) => (
      Id.mk(),
      z,
    )
  | (Some(Grout(g)), _) => (
      g.id,
      update_siblings(
        ((l, r)) => (fst(ListUtil.split_last(l)) @ owed(g), r),
        z,
      ),
    )
  | (_, Some(Grout(g))) => (
      g.id,
      update_siblings(((l, r)) => (l, owed(g) @ List.tl_exn(r)), z),
    )
  | _ => (Id.mk(), z)
  };
};

/* This is special-case logic for advancing the caret to between
 * the quotes in newly-created stringlits. This should be done
 * before regrouting to avoid annoying edge cases. */
let move_into_string_or_comment = (char: string, z: t): t =>
  Token.is_string_or_comment_delim(char)
    ? switch (move(Left, z)) {
      | None => z
      | Some(z) => z |> Caret.set(Inner(0))
      }
    : z;

/* Split creates three tokens; two from splitting the existing one,
 * and a new single-character token (or grout) in the middle. */
let split =
    (~auto_indent: bool, z: t, char: string, idx: int, t: Token.t, ~root)
    : option(t) => {
  let insert_shard = insert_shard(~root);
  let (l, r) = Token.split_nth(t, idx);
  /* As at an outer caret, join the symbol on the left if possible.
     Inserting = in >|= gives >= followed by =. Inserting ) in (|)
     leaves a unit before the closing delimiter. */
  let prefix = Token.append(l, char);
  let joined =
    Token.is_potential_token(prefix)
    && (
      Token.is_potential_operator(prefix)
      || Token.is_empty_tuple(prefix)
      || Token.is_empty_list(prefix)
      || Token.is_empty_module(prefix)
    );
  let l = joined ? prefix : l;
  let id = Zipper.adjacent_monotile_or_new_id(Right, z);
  let+ z = z |> Caret.set(Outer) |> Zipper.delete(Right);
  let (_, label, _) = Form.Expansion.typed(place(~token=l, z, ~root), l);
  let z =
    /* If both are leading expanders and r is not a delimiter of l (as `test`
     * is of `hint`), put r down first to prevent possible theft of trailing
     * delimiters; see Issue #1907. Otherwise process ltr so l can claim r. */
    Form.Expansion.is_leading(l)
    && Form.Expansion.is_leading(r)
    && !List.mem(label, r, ~equal=String.equal)
      ? z
        |> insert_shard(~auto_indent, ~id=Id.mk(), ~d=Right, r)
        |> insert_shard(~auto_indent, ~id, ~d=Left, l)
      : {
        let put_down = (d, ~id, t, z) =>
          insert_shard_core(
            ~put_down=Zipper.put_down_seg(d),
            ~auto_indent,
            ~id,
            t,
            z,
            ~root,
          );
        /* The halves of a pair of brackets are one another's, whatever follows:
         * `f () a)`. But `test` and `end` are the `hint`'s, if it waits. */
        let is_pair =
          label == [l, r]
          && !
               Option.exists(Zipper.find_missing_shard(l, z), ~f=t =>
                 Tile.l_shard(t) > 0
               );
        let left =
          is_pair
            ? put_down(Left, ~id, l, z)
            : insert_shard(~auto_indent, ~id, ~d=Left, l, z);
        if (Form.Expansion.is_leading(l)
            && List.length(label) > 2
            && List.mem(label, r, ~equal=String.equal)) {
          /* The right one is a delimiter of the left one, which takes all that
           * it can from what follows before the two are put together: with the
           * right one in its place, it can stand around the caret, and what
           * follows is out of its reach (the `else` of `ifthen a else 1`). */
          left |> put_down(Right, ~id=Id.mk(), r) |> Zipper.rescan;
        } else {
          /* A form that waits for the right one takes it before what follows:
           * in `let xin a, b = a`, the `let` gets the `in`, not the `=` after
           * it. */
          left |> insert_shard(~auto_indent, ~id=Id.mk(), ~d=Right, r);
        };
      };
  /* The character reads what the halves make: which form it opens
   * (Relatives.sort), and a new line's indentation. So the forms are matched
   * again before it is there: a bracket closed by what follows would stand
   * around the caret then, and the forms outside it are out of reach (the last
   * `in` of `let x = 1 in )= 1 in`, with a `(` typed into the first). */
  let halves = Zipper.rescan(z);
  let z = Zipper.remold_regrout(Right, halves, ~root);
  switch (Siblings.neighbor(Left, z.relatives.siblings)) {
  | _ when joined => z
  /* A hole takes the place of the space typed. */
  | Some(Grout(g)) when String.equal(Token.space, char) =>
    let hole =
      Piece.Grout({
        ...g,
        spaces: 1,
      });
    Zipper.put_down_seg(Left, [hole], halves);
  | None
  | Some(Grout(_) | Tile(_) | Secondary(_) | Projector(_)) =>
    z
    |> insert_shard(~auto_indent, ~id=Id.mk(), ~d=Left, char)
    |> move_into_string_or_comment(char)
  };
};

/* If the caret is precisely between two tokens, which
 * can become a valid token if merged, merge those tokens.
 * Guarded against merging with a multi-shard right
 * sibling to prevent disassembly and shard theft. */
let will_merge = (z: t): option((Token.t, Token.t)) =>
  switch (Zipper.neighbor_tokens(z)) {
  | (Some(l), Some(r))
      when
        Token.is_potential_token(Token.append(l, r))
        && z.caret == Outer
        && !has_multishard_right_sibling(z) =>
    Some((l, r))
  | _ => None
  };

/* If the caret is precisely between two tokens, which
 * can become a valid token if merged, merge those tokens */
let merge_or_noop = (z: t, ~root): t =>
  switch (will_merge(z)) {
  | Some((l, r)) =>
    /* The merged token takes the place of both neighbors. When they are the
     * two shards of one tile (e.g. the `(` and `)` of an ap collapsing into
     * the nullary-ap token `()` when its argument is deleted), it keeps that
     * tile's id, so state keyed on the term's id (e.g. probes) survives. A
     * longer tile has another shard still holding the id (`if` and `then`
     * merging into `ifthen` leave `else`), and reassembly would take two
     * pieces sharing an id for one tile, so there replace_shard picks. */
    let id =
      switch (Zipper.generalized_neighbors(z)) {
      | (Some(Tile(lt)), Some(Tile(rt)))
          when lt.id == rt.id && Tile.arity(lt) == 2 =>
        Some(lt.id)
      | (Some(Tile(_)), Some(Tile(_))) => None
      | (
          None | Some(Grout(_) | Secondary(_) | Projector(_)),
          None | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_)),
        )
      | (Some(Tile(_)), None | Some(Grout(_) | Secondary(_) | Projector(_))) =>
        None
      };
    /* We remove the left manually, and then replace the right */
    let z = Zipper.delete(Left, z) |> Option.value_exn;
    let z =
      replace_shard(~id?, Right, Token.append(l, r), z, ~root)
      |> Option.value_exn;
    Caret.set(Inner(Token.length(l) - 1), z);
  | None => z
  };

/* Append char to a neighboring token if possible (biasing left, see
 * sibling_appendability), else insert it as a new token. */
let insert_or_append =
    (~auto_indent: bool, char: string, z: t, ~root): option(t) => {
  let z = step_over_hole(char, z);
  switch (sibling_appendability(char, z)) {
  | Some((Right, t))
      when
        Option.is_some(Zipper.adjacent_monotile_id(Right, z))
        && keep_caret_inside_on_append(z) =>
    /* Prepend to a right monotile, keeping the caret Inner(0) inside the
     * merged token. The in-place insert skips adj_pos, whose move(Left)
     * would escape the enclosing tile/form (e.g. length(¦oo) + f). */
    Caret.set(Inner(0), z) |> replace_shard_inplace(Right, t, ~root)
  | appendability =>
    let z =
      Caret.set(
        switch (appendability) {
        | Some((Right, _)) => Inner(0)
        | None
        | Some((Left, _)) => Outer
        },
        z,
      );
    let+ z =
      switch (appendability) {
      | None =>
        let (id, z') = preserve_grout_id(char, z);
        let z' = insert_shard(~auto_indent, ~id, ~d=Left, char, z', ~root);
        /* What the bracket is to hold keeps it apart from the one there */
        let hole = [Piece.mk_grout(Convex)];
        Some(
          parens_edge_case(char, z)
            ? Zipper.update_siblings(((l, r)) => (l, hole @ r), z') : z',
        );
      | Some((d, t)) => replace_shard(~auto_indent, d, t, z, ~root)
      };
    z |> move_into_string_or_comment(char) |> merge_or_noop(~root);
  };
};

/* === SELECTION WRAPPING ===
 * When the user types an opening delimiter with an active selection,
 * wrap the selection in that delimiter rather than replacing it.
 * Balanced delimiters (parens, brackets, braces) create a wrapping
 * tile with the selection as child. Quote delimiters (double-quote,
 * backtick, hash) serialize the selection to text and create a
 * token or secondary piece. */

let is_opening_delimiter = Token.is_opening_bracket;

let delimiter_label = (char: string): FormLabel.t =>
  switch (Token.label_of_opening_bracket(char)) {
  | Some(lbl) => lbl
  | None => failwith("not a delimiter: " ++ char)
  };

/* Wrap selection in balanced delimiters. Creates the wrapping tile
 * as an ancestor with the content inside, retaining the selection. */
let wrap_balanced = (char: string, z: t, ~root): t => {
  /* Sort is read before the remainders move: they are fragments of the
   * tokens already at this position, so the wrapping tile's mold is the
   * one it would get without them. */
  let sort = Relatives.sort(~root, z.relatives);
  /* A char-level selection holds whole boundary pieces; only the selected
   * characters go inside the new tile, the rest stay outside it. */
  let (left_rem, content, right_rem) = Zipper.split_char_selection(z);
  /* Taking the selection out takes forms and tokens apart, and lets others
   * come together around it: the `let` and `in` that had the `=` between. And
   * what is left of a word can be a delimiter that a form there waits for: the
   * `in` of `let x = 1 inx`. So before the new form is put there: it stands
   * between them then, where they do not find one another. */
  let outside =
    Zipper.rescan({
      ...z,
      selection: Selection.empty,
      relatives:
        z.relatives
        |> Relatives.prepend(Left, left_rem)
        |> Relatives.prepend(Right, right_rem),
    }).
      relatives;
  let label = delimiter_label(char);
  let (form, sort) = Form.classify_label(sort, label);
  let ancestor: Ancestor.t = {
    id: Id.mk(),
    form,
    sort,
    shards: ([0], [1]),
    children: ([], []),
  };
  /* Re-ID incomplete shards in the content whose counterparts remain
   * outside, beside or around it. Wrapping places these at different nesting
   * levels, and shared IDs would cause MakeTerm to create duplicate
   * terms, leading to infinite recursion in the elaborator. Asks what was
   * there before `outside` came together: the counterpart can be anywhere
   * after, such as beside a new `(` `)` around the caret, or have another
   * token in place of the shard selected.
   * A selection by characters has the shards of a form apart
   * (Selection.push_raw): together, they get one new id. */
  let outer_ids =
    (
      Siblings.zip(z.relatives.siblings)
      |> Segment.incomplete_tiles
      |> List.map(~f=(t: Tile.t) => t.id)
    )
    @ List.map(z.relatives.ancestors, ~f=((a, _)) => a.id);
  let content =
    List.map(
      ~f=
        fun
        | Piece.Tile(t)
            when
              !Tile.is_complete(t)
              && List.mem(outer_ids, t.id, ~equal=Poly.equal) =>
          Piece.Tile({
            ...t,
            id: Id.mk(),
          })
        | (Piece.Tile(_) | Grout(_) | Secondary(_) | Projector(_)) as p => p,
      Segment.reassemble(content),
    );
  {
    ...z,
    caret: Outer,
    selection: Selection.mk(~focus=Right, content),
    relatives: {
      siblings: ([], []),
      ancestors: [(ancestor, outside.siblings), ...outside.ancestors],
    },
  };
};

/* Get the text of a segment for wrapping in the given quote. A string's or a
 * label's is what was typed, with nothing for a hole; a comment has a space
 * for each hole. */
let segment_text = (delim: string, content: Segment.t): string => {
  let hole = Token.is_comment_delim(delim) ? " " : "";
  Segment.to_string(
    ~holes=hole,
    ~concave_holes=hole,
    ~refractor_seg_to_seg=Triggers.refractor_seg_to_seg,
    ~projector_to_segment=Triggers.projector_to_invoke,
    content,
  );
};

/* Text actually covered by the selection: a char-level selection keeps whole
 * boundary pieces in `selection.content`, so trim their unselected parts. */
let selected_text = (delim: string, z: t): string =>
  Zipper.trim_selected_text(z, segment_text(delim, z.selection.content));

/* Check if text is valid for wrapping in the given delimiter.
 * Comments allow linebreaks; strings and labels remain single-line. */
let is_valid_quote_content = (delim: string, text: string): bool =>
  (Token.is_comment_delim(delim) || !String.contains(text, '\n'))
  && !String.contains(text, delim.[0]);

/* Wrap selection in a quote delimiter (string, label, or comment).
 * Returns None if the text contains invalid characters, causing
 * fallthrough to normal insert behavior (selection replacement). */
let wrap_quote = (~auto_indent: bool, char: string, z: t, ~root): option(t) => {
  let text = selected_text(char, z);
  if (!is_valid_quote_content(char, text)) {
    None;
  } else {
    /* Delete exactly the selected characters. For a char-level selection
     * this splits the boundary tokens and keeps their exterior, leaving the
     * caret Inner at the seam when both halves survive in one token. */
    let z = Zipper.normalize_char_selection(z);
    let z =
      Selection.is_empty(z.selection)
        /* Already normalized away; an Inner caret here is the seam. */
        ? z
        /* Whole-piece selection: an Inner caret left over from the destroyed
         * selection would be misread against whatever ends up on the right. */
        : destroy_selection(z) |> Caret.set(Outer);
    let token =
      Token.is_comment_delim(char)
        ? "#" ++ text ++ "#" : char ++ text ++ char;
    switch (z.caret, Zipper.neighbor_tokens(z)) {
    | (Inner(idx), (_, Some(t))) =>
      /* Seam inside a surviving token: split it around the new one. */
      split(~auto_indent, z, token, idx + 1, t, ~root)
    | _ =>
      let piece =
        if (Token.is_comment_delim(char)) {
          Piece.mk_secondary(Id.mk(), token);
        } else {
          let sort = Relatives.sort(~root, z.relatives);
          let (form, sort) = Form.classify_label(sort, [token]);
          Piece.Tile({
            id: Id.mk(),
            form,
            sort,
            shards: [0],
            children: [],
          });
        };
      Some(Zipper.insert_segment(z, [piece]));
    };
  };
};

/* Try to wrap selection in a delimiter. Returns Some if wrapping
 * occurred, None to fall through to normal insert behavior. */
let try_wrap_selection =
    (~auto_indent: bool=true, char: string, z: t, ~root): option(t) =>
  if (is_opening_delimiter(char)) {
    Some(wrap_balanced(char, z, ~root));
  } else if (Token.is_string_or_comment_delim(char)) {
    wrap_quote(~auto_indent, char, z, ~root);
  } else {
    None;
  };

/* Normalizing a selection across tokens restores a cut quote or hash.
   Typing that delimiter closes the surviving token. A delimiter typed
   beside an intact token still starts a new one, as in "a""b". */
let closes_selection = (char, z: t) =>
  switch (z.selection.content) {
  | [first, _, ..._] as content =>
    let (l, r) = char_selection_offsets(z);
    let closes = p =>
      Option.exists(
        Piece.token_of(p),
        ~f=Token.closing_stringlit_or_comment(char),
      );
    Option.is_some(l)
    && closes(first)
    || Option.is_some(r)
    && closes(List.last_exn(content));
  | _ => false
  };

let go = (~auto_indent: bool, char: string, z: t, ~root): option(t) => {
  /* If there's a selection, try wrapping before falling through */
  let replacing = !List.is_empty(z.selection.content);
  switch (replacing ? try_wrap_selection(~auto_indent, char, z, ~root) : None) {
  | Some(z) => Some(z)
  | None =>
    /* Normal path: normalize char selection then delete (if any) */
    let closing =
      replacing
      && Token.is_string_or_comment_delim(char)
      && closes_selection(char, z);
    let z = replacing ? Zipper.normalize_and_destroy_selection(z, ~root) : z;
    switch (z.caret, neighbor_tokens(z)) {
    /* If we try to insert a quote inside an existing string, or a #
     * in a comment, we are instead moved to the righthand side of
     * the operand. Note that this behavior is load-bearing for the
     * current parsing approach including Paste */
    | (_, (_, Some(t))) when Token.closing_stringlit_or_comment(char, t) =>
      z |> Caret.set(Outer) |> Zipper.move(Right)
    | (Outer, (Some(t), _))
        when closing && Token.closing_stringlit_or_comment(char, t) =>
      Some(z)
    | (Inner(idx), (_, Some(t))) =>
      let idx = idx + 1;
      let char =
        if (auto_indent && char == "\n" && Token.is_comment(t)) {
          let (prefix, _) = Token.split_nth(t, idx);
          let lines = String.split(prefix, ~on='\n');
          let indent =
            if (List.length(lines) == 1) {
              let measured =
                Measured.of_segment(
                  Zipper.unselect_and_zip(z),
                  Id.Map.empty,
                  Id.Map.empty,
                );
              switch (Zipper.generalized_neighbor(Right, z)) {
              | Some(p) => Measured.find_p(p, measured).origin.col
              | None => 0
              };
            } else {
              Token.leading_spaces(List.last_exn(lines));
            };
          "\n" ++ String.make(indent, ' ');
        } else {
          char;
        };
      /* A leading combining mark merges into the cluster before idx, so the
         inner caret position must be measured on the combined prefix. */
      let (before, after) = Token.split_nth(t, idx);
      let prefix = before ++ char;
      let new_token = prefix ++ after;
      let z = Caret.set(Inner(max(0, Token.length(prefix) - 1)), z);
      Token.is_potential_token(new_token)
        ? z |> replace_shard_inplace(Right, new_token, ~root)
        : split(~auto_indent, z, char, idx, t, ~root);
    | (Inner(_), (_, None)) => None
    | (Outer, _) => insert_or_append(~auto_indent, char, z, ~root)
    };
  };
};

/* What it leaves is not settled, and may trigger something then: see
 * Settle.trigger. */
let go = (~auto_indent: bool=true, char: string, z: t, ~root): option(t) => {
  /* Grapheme segmentation keeps a CRLF pair together during paste. */
  let char = char == "\r\n" ? "\n" : char;
  go(~auto_indent, char, z, ~root);
};
