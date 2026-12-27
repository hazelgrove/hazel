open Util.OptUtil.Syntax;
open Poly;

/* Segment cache for paste optimization. When a copy/cut captures a
   complete segment, it's cached here. On paste, if the clipboard text
   matches the cached text, we splice the segment directly instead of
   reparsing. CodeEditable caches whole selections without probes. */
let segment_cache: ref(option((string, Segment.t))) = ref(None);

/* Clipboard preprocessing must retain indentation in text bodies,
   including fragments pasted at an existing comment's inner caret. */
let prepare_clipboard = (z: Zipper.t, text: string): string =>
  switch (z.caret, Zipper.caret_token(z)) {
  | (Inner(_), Some(token))
      when Token.is_comment(token) || Token.is_string(token) => text
  | _ => Token.trim_leading_code_whitespace(text)
  };

let set_segment_cache = (seg: option(Segment.t), str: string): unit =>
  switch (seg) {
  | Some(seg) when Segment.deep_tile_complete(seg) =>
    segment_cache := Some((str, seg))
  | _ => ()
  };

/* Would splicing [text] at the caret merge with a neighboring token
   (e.g. pasting `+2` right after `x1`), as if typed there? Shared by the
   segment-cache paste, the FastParse paste gate and the splice-paste gate. A whole-piece
   selection is replaced by the paste, so its own edge tokens are not
   neighbors. A char-level selection (an edge inside a token) cannot be
   spliced over at all — replacing its pieces would drop their unselected
   characters — so it counts as a merge; Perform's Paste splits such a
   selection off (normalize_char_selection) before any path runs. */
let boundary_merges = (text: string, z: Zipper.t): bool => {
  switch (Token.to_list(text)) {
  | _ when Zipper.has_char_selection(z) => true
  | [] => false
  | [first_char, ..._] as chars =>
    let z = Zipper.destroy_selection(z);
    let last_char = List.last_exn(chars);
    /* Typed, it would join what is on the other side of a hole too, where that
       is all there is between them. */
    let is_gap = (p: Piece.t) =>
      switch (p) {
      | Grout({ spaces: 0, _ }) => true
      | Grout(_)
      | Tile(_)
      | Secondary(_)
      | Projector(_) => false
      };
    let z =
      Zipper.update_siblings(
        ((l, r)) =>
          (
            List.rev(l) |> List.drop_while(~f=is_gap) |> List.rev,
            List.drop_while(r, ~f=is_gap),
          ),
        z,
      );
    let left =
      Option.exists(Zipper.neighbor_token(Left, z), ~f=t =>
        Token.is_potential_token(Token.append(t, first_char))
      );
    let right =
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        Token.is_potential_token(Token.append(last_char, t))
      );
    left || right;
  };
};

/* Reuse a complete copy only if its forms agree with typing here.
   Give it fresh IDs on every paste. */
let try_segment_paste =
    (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let* (cached, seg) = segment_cache^;
  let trim = Token.trim_leading_code_whitespace;
  let text = trim(clipboard);
  if (z.caret != Outer
      || String.is_empty(text)
      || !List.is_empty(Zipper.local_missing_shards(z))
      || !String.equal(trim(cached), text)
      || boundary_merges(text, z)) {
    None;
  } else {
    /* A signature's let can open a different form here. */
    let place = Insert.place(z, ~root);
    let place =
      place.local == Label
        ? {
          ...place,
          local: Relatives.sort(~root, ~skip_labels=true, z.relatives),
        }
        : place;
    let+ seg = FastParse.as_typed(~place, seg);
    let (seg, _) = Segment.IDs.replace(seg);
    Zipper.insert_segment(z, seg);
  };
};

/* A grapheme can hold the closing delimiter with combining marks
   (e.g. `#️⃣`), which also breaks the token's regexp if batched. */
let in_text = (delim, c) =>
  !String.contains(c, delim)
  && !String.is_prefix(c, ~prefix="\r")
  && (Char.equal(delim, '#') || !String.equal(c, Token.linebreak));

/* The next characters to type at once, and those after them: one, but inside a
   string, a comment or a quoted label all that only make it longer. The rest of
   a program after an odd quote is such a token, and typed key by key, each key
   would go over the whole of it. */
let next_keys = (z: Zipper.t, cs: list(string)) => {
  let is_text =
    switch (z.caret, z.selection.content, Zipper.neighbor_token(Right, z)) {
    | (Inner(_), [], Some(t)) when Token.is_string_or_comment(t) =>
      in_text(t.[0])
    | _ => (_ => false)
    };
  switch (List.split_while(cs, ~f=is_text), cs) {
  | (([_, ..._], _) as run, _) => run
  | (([], _), [c, ...cs]) => ([c], cs)
  | (([], _), []) => ([], [])
  };
};

/* Type without auto_indent, so the input is reproduced faithfully. */
let type_keys = (~name: string, ~root, z: Zipper.t, keys: list(string)) =>
  try(
    keys == ["\r"]
      ? Some(z)
      : Settle.type_text(
          ~auto_indent=false,
          [String.concat(keys)],
          z,
          ~root,
        )
  ) {
  | exn =>
    print_endline("WARN: Parser." ++ name ++ ": " ++ Exn.to_string(exn));
    None;
  };

/* What has to hold at a cut. Reading goes on after a cut with the same zipper,
   only without the settled pieces at its left. So the caret's place (between
   tokens, or inside an unclosed string or comment), all that is right of it
   (the quote that closes a string, or the hole that the next operand fills),
   and the pieces just left of it are as they would be, and the cut has to be
   right only where it is made, somewhere in the left siblings. What comes later
   depends on the pieces before that place in three ways:

   - Delimiters are matched to tiles that wait for them. Keep any that
     still wait in the zipper. Tiles put aside have their last delimiter,
     and hold no unfinished form if they are unfinished themselves: `rescan` takes
     those apart.
   - A character joins, replaces or closes the token next to the caret, or
     fills the hole there or takes it away, which can join two tokens. A blank
     or a comment stays where it is, so nothing is done past one: there is one
     between the cut and the caret. A blank that a hole took the place of, and
     owes, is none.
   - Each key is settled (Settle): remolded from the first tile that it changed,
     and regrouted. Both go left to right, with a sort and a shape, and where
     they start makes no difference to what they give. A piece is read from the
     root sort and a concave shape. So the cut is where that is their state, or
     where the state's shape makes no difference:
     + after a tile of the root sort that expects an operand of it (`in`, `;`,
       `+`), and after the blanks and comments that follow that tile, up to a
       hole: a hole's place among the blanks is settled from the tile on;
     + before an operand of the root sort, if the tile before it also has that
       sort, and expects nothing or something of it. A projector is such an
       operand at any sort: it is convex, and remolding does not change it.
       The same operand after an operand of another sort, as in
       `x : (T) ... U`, is not one: there the sort is another. Nor is it after
       a token that no sort has a form for, as in `x : ^w^ T`, where the run of
       another sort goes on.
     The shape does make a difference to a name after the cut that may still
     become a tuple's label: an `=` after it takes `a` as one at the start or
     after a `,`, but not after a `+`. See [reads_alike].

   The left siblings are as remolding and regrouting leave them, as each key is
   settled, and what it triggers (a `)` that expands a `^^probe(...)`) too. */

/* Whether what is after a cut is read the same with [shape] before it as with
   the concave shape that reading starts from. If only one of them lets an `=`
   have the first operand as its label, what follows that operand has to show
   that it is none. A `^^probe` does not show it: when its `)` comes, it goes,
   and what it was applied to takes its place. */
let reads_alike = (shape: Nib.Shape.t, seg: Segment.t): bool => {
  let rec first_piece = (seg: Segment.t) =>
    switch (seg) {
    | [Secondary(_) | Grout(_), ...rest] => first_piece(rest)
    | [(Tile(_) | Projector(_)) as p, ...rest] => Some((p, rest))
    | [] => None
    };
  Segment.label_fits_after(shape)
  || (
    switch (first_piece(seg)) {
    | None => false
    | Some((Tile(t), _)) when Triggers.is_refractor_invoke(t) => false
    | Some((Tile(t), rest)) =>
      Option.is_none(Segment.remold_tile(Label, Nib.Shape.concave(), t))
      || (
        switch (first_piece(rest)) {
        | None => false
        | Some((Tile(next), _)) =>
          !Tile.has_label_of(next, TupleLabeled)
          && !Triggers.is_refractor_invoke(next)
        | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
        }
      )
    | Some((Projector(_) | Secondary(_) | Grout(_), _)) => true
    }
  );
};

/* Cut as if starting from the root, or just after a particular operator.
   In the latter case cut only after another occurrence of the same form
   in the same sort. Its right nib and the run it starts are the same. */
let cut_at_blank = (~root, ~after: option(Tile.t)=?, l) => {
  let has_root_sort = (t: Tile.t) =>
    Sort.equal(t.sort, root) && Sort.equal(snd(Tile.nibs(t)).sort, root);
  let is_operand = (t: Tile.t) =>
    Nib.Shape.equal(fst(Tile.shapes(t)), Convex)
    && (
      switch (Segment.remold_tile(root, Nib.Shape.concave(), t)) {
      | Some(t') => t'.form == t.form && Sort.equal(t'.sort, t.sort)
      | None => false
      }
    );
  /* [before] is what is left of [seg], reversed. [cut] is the last place that
     has a blank or a comment after it, and [next] a later one still without.
     [at_root]: the state's sort is the root's. [due]: its shape is also
     concave, with no hole since. [shape]: that shape. */
  let rec go =
          (
            ~cut,
            ~next,
            ~at_root,
            ~due,
            ~shape,
            before: Segment.t,
            seg: Segment.t,
          ) =>
    switch (seg) {
    | [] => cut
    | [Secondary(_) as p, ...rest] =>
      let before = [p, ...before];
      go(
        ~cut=Option.is_some(next) ? next : cut,
        ~next=due && reads_alike(shape, rest) ? Some((before, rest)) : None,
        ~at_root,
        ~due,
        ~shape,
        before,
        rest,
      );
    | [Grout(_) as p, ...rest] =>
      go(~cut, ~next, ~at_root, ~due=false, ~shape, [p, ...before], rest)
    | [Projector(pr) as p, ...rest] =>
      let (l, r) = ProjectorCore.shapes(pr);
      let is_operand =
        Nib.Shape.equal(l, Convex) && Nib.Shape.equal(r, Convex);
      let next = at_root && is_operand ? Some((before, seg)) : next;
      go(~cut, ~next, ~at_root, ~due=false, ~shape=r, [p, ...before], rest);
    | [Tile(t), ..._]
        when
          !Tile.has_end(Right, t)
          || !Tile.is_complete(t)
          && !List.for_all(t.children, ~f=Segment.deep_tile_complete) => cut
    | [Tile(t) as p, ...rest] =>
      /* When due, [next] already tested this very cut after the
         preceding piece. */
      let next =
        !due && at_root && is_operand(t) && reads_alike(shape, seg)
          ? Some((before, seg)) : next;
      let before = [p, ...before];
      let at_root = has_root_sort(t);
      let shape = snd(Tile.shapes(t));
      let due =
        switch (after) {
        | None => at_root && !Nib.Shape.equal(shape, Convex)
        | Some(a) =>
          Sort.equal(t.sort, root) && t.form == a.form && Tile.is_complete(t)
        };
      go(
        ~cut,
        ~next=due && reads_alike(shape, rest) ? Some((before, rest)) : next,
        ~at_root,
        ~due,
        ~shape,
        before,
        rest,
      );
    };
  let at_root = Option.is_none(after);
  let shape = Nib.Shape.concave();
  switch (go(~cut=None, ~next=None, ~at_root, ~due=at_root, ~shape, [], l)) {
  | None
  | Some(([], _)) => None
  | Some((settled, rest)) => Some((List.rev(settled), rest))
  };
};

/* Keep the delimiter before the child visible to insertion and rescan.
   For an unfinished form it is among the left siblings, where remold_after
   restarts. Inside existing brackets it is part of the parent instead.
   Both start a child with the sort of that delimiter's right nib. */
type opener =
  | Sibling(int, Tile.t)
  | Parent(Ancestor.t);

type cut = {
  opener,
  offset: int,
  piece: Segment.t,
};

let inside = (ancestors, l) => {
  let* (opener, root, prefix, child) =
    switch (Segment.last_unclosed(l)) {
    | Some((before_rev, t, child)) =>
      let prefix = List.rev([Piece.Tile(t), ...before_rev]);
      Some((
        Sibling(List.length(before_rev), t),
        snd(Tile.nibs(t)).sort,
        prefix,
        child,
      ));
    | None =>
      let+ a = Ancestors.parent(ancestors);
      (Parent(a), Ancestor.sort(a), [], l);
    };
  let cut = (prefix, (piece, rest)) => {
    let offset = List.length(prefix);
    (
      {
        opener,
        offset,
        piece,
      },
      prefix @ rest,
    );
  };
  switch (cut_at_blank(~root, child)) {
  /* A leading blank alone saves no work on the contents, but would
     still make us redo the closing key. */
  | Some((piece, _) as split)
      when !List.for_all(piece, ~f=Piece.is_secondary) =>
    Some(cut(prefix, split))
  | Some(_)
  | None =>
    /* Some sorts have no separator returning to that sort. Keep the
       first operator too, e.g. the first rule in a case. */
    let (pre, rest) =
      List.split_while(child, ~f=p =>
        !Option.exists(Piece.is_tile(p), ~f=t => Sort.equal(t.sort, root))
      );
    switch (rest) {
    | [Tile(t) as p, ...tl]
        when
          Tile.is_complete(t)
          && !Nib.Shape.equal(snd(Tile.shapes(t)), Convex) =>
      let+ split = cut_at_blank(~root, ~after=t, tl);
      cut(prefix @ pre @ [p], split);
    | [Tile(_) | Grout(_) | Secondary(_) | Projector(_), ..._]
    | [] => None
    };
  };
};

let split_left = (z: Zipper.t, split) => {
  let (l, r) = z.relatives.siblings;
  let+ (piece, l) = split(l);
  (piece, Zipper.update_siblings(_ => (l, r), z));
};

let split_settled = (~root, z: Zipper.t) =>
  switch (z.relatives.ancestors) {
  | [_, ..._] => None
  | [] => split_left(z, l => cut_at_blank(~root, l))
  };

/* Settle.keep_argument may still group an operator's operands when a
   tighter operator arrives. Keep that range together. A single operand
   or a probe inside an already closed tile cannot span a cut here. */
let probed_operator = (z, p) =>
  !Piece.is_secondary(p)
  && !Piece.is_convex(p)
  && Zipper.has_manual(z, Piece.id(p));

let open_probe = (z: Zipper.t) =>
  !List.is_empty(z.refractors.manuals)
  && List.exists(fst(z.relatives.siblings), ~f=probed_operator(z));

/* A top-level semicolon can end an expression with probes. Check
   that shunting the settled prefix alone has finished every probed
   operator. For instance, a let can still take the next expression.
   Keep tighter boundaries such as * intact: a later probe in a type
   ascription can reach back across them. */
let probes_settled = (~root, piece, rest) =>
  Sort.equal(root, Exp)
  && !open_probe(rest)
  && List.for_all(snd(rest.relatives.siblings), ~f=Piece.is_grout)
  && Option.exists(
       Segment.prev_content(
         ~skip=Piece.is_secondary,
         piece,
         List.length(piece),
       ),
       ~f=((_, p)) =>
       Piece.is_semi(p)
     )
  && (
    try(
      !
        List.exists(
          Segment.pending(~sort=root, piece),
          ~f=probed_operator(rest),
        )
    ) {
    | Skel.Nonconvex_segment
    | Failure(_) => false
    }
  );

let split = (~root, settled, cuts, z) =>
  switch (List.is_empty(cuts) ? split_settled(~root, z) : None) {
  | Some((piece, rest)) =>
    !open_probe(z) || probes_settled(~root, piece, rest)
      ? Some(([piece, ...settled], cuts, rest)) : None
  | None when open_probe(z) => None
  | None =>
    let+ (cut, z) = split_left(z, inside(z.relatives.ancestors));
    (settled, [cut, ...cuts], z);
  };

/* Keys inside a child remold from after its opener. A delimiter can
   keep the same id while gaining a shard, even a missing middle shard
   of a parent (the '=' of a 'let ... in'). */
let still_open = (z: Zipper.t, cut) =>
  switch (cut.opener) {
  | Parent(a) =>
    Option.exists(Ancestors.parent(z.relatives.ancestors), ~f=b =>
      Util.Id.equal(a.id, b.id) && a.shards == b.shards
    )
  | Sibling(index, opener) =>
    switch (List.nth(fst(z.relatives.siblings), index)) {
    | Some(Tile(t)) =>
      Util.Id.equal(t.id, opener.id) && t.shards == opener.shards
    | Some(Grout(_) | Secondary(_) | Projector(_))
    | None => false
    }
  };

let put_back = (z, cuts) => {
  let insert = (l, cut) => {
    let (pre, rest) = List.split_n(l, cut.offset);
    pre @ cut.piece @ rest;
  };
  let add = ((l, r)) => (List.fold(cuts, ~init=l, ~f=insert), r);
  List.is_empty(cuts) ? z : Zipper.update_siblings(add, z);
};

type read_error =
  | Budget_exceeded
  | Typing_failed;

/* A CRLF pair is one character here, and read as a linebreak. */
let is_blank = c =>
  List.mem([Token.space, Token.linebreak, "\r\n"], c, ~equal=String.equal);

/* A child cut keeps the prefix up to its opener. A new shard ends
   that child. Use insertion's expansion table to count the outstanding
   shards. Only the top frame is inspected and labels have bounded length. */
type frame = {
  prefix: int,
  probes: int,
  waiting: list((Token.t, Form.Expansion.place)),
};

let place = (~root, stack) =>
  switch (stack) {
  | [{ waiting: [(_, p), ..._], _ }, ..._] => p
  | _ => {
      local: root,
      parent: root,
      in_case: lazy(false),
    }
  };

let advance = (~root, stack, token, prefix, probes) => {
  let push = (rest, probes, waiting) => [
    {
      prefix,
      probes,
      waiting,
    },
    ...rest,
  ];
  let closes =
    switch (stack) {
    | [{ waiting, probes, _ }, ...rest] =>
      /* An `in` can close a `let` even when its `=` is missing. */
      switch (
        List.drop_while(waiting, ~f=((d, _)) => !String.equal(d, token))
      ) {
      | [] => None
      | [_, ...more] =>
        let stack = List.is_empty(more) ? rest : push(rest, probes, more);
        Some((stack, List.length(more) - List.length(waiting), probes));
      }
    | [] => None
    };
  switch (closes) {
  | Some(next) => next
  | None =>
    let place = place(~root, stack);
    switch (Form.Expansion.typed(place, token)) {
    | (sort, [_, _, ..._] as label, Left) =>
      let (form, sort) = Form.classify_label(sort, label);
      let mold = Form.mold_of(form, sort);
      let waiting =
        List.mapi(List.tl_exn(label), ~f=(i, d) =>
          (d, Form.Expansion.inside(place, form, mold, i))
        );
      (push(stack, probes, waiting), List.length(waiting), probes);
    /* A right shard without its opener is also incomplete. Insertion
       searches it again on later keys, but it opens no new child. */
    | (_, [_, _, ..._] as label, Right) => (
        stack,
        List.length(label) - 1,
        probes,
      )
    | _ => (stack, 0, probes)
    };
  };
};

/* Probes still among the siblings can cause an extra walk of the
   exposed tokens each. Count inside their arguments too: the trigger
   and parentheses disappear, leaving the operators in the zipper.
   Even a hidden probe stays in the manual list. Settle.keep_argument
   calls Zipper.has_manual (a list search) for every one of them. */
type probes = {
  total: int,
  visible: int,
  tokens: int,
  after_semi: bool,
};

let hidden = total => {
  total,
  visible: 0,
  tokens: 0,
  after_semi: false,
};

/* A top-level semicolon can let probes go once the next expression
   has started. Only credit it after a subsequent complete form. */
let expose = (~root, stack, before, visible, token, closed) => {
  let top = List.is_empty(stack) && Sort.equal(root, Exp);
  if (visible == 0
      || top
      && before.after_semi
      && closed
      && (token == "in" || token == "end")) {
    hidden(before.total);
  } else {
    {
      ...before,
      visible,
      tokens: before.tokens + (is_blank(token) ? 0 : 1),
      after_semi: before.after_semi || top && token == ";",
    };
  };
};

/* Roughly five seconds of recovery calls. This is an estimate.
   Tile.label and Tile.mold visits grow with the retained tokens,
   so a sum costs more than a name of the same length. Also allow
   for extending a token and for the missing shards searched by
   Siblings.local_missing_shards. Charge a run at its mean prefix
   length. Float avoids wraparound on rejected inputs. */
let recovery_limit = 32000000.;
let charge = (n, token, span, missing, probes) => {
  let per_batch = 8;
  let prefix = span + per_batch * n + (is_blank(token) ? 0 : 40);
  let cost = {
    open Float;
    let width =
      of_int(span) +. of_int(per_batch) *. (of_int(n) +. 1.) /. 2.;
    let scan = 120. +. 75. *. of_int(missing) +. width;
    let arguments = 96. *. of_int(probes.visible) *. of_int(probes.tokens);
    let all = of_int(probes.total);
    of_int(n) *. (scan +. arguments +. 2. *. all *. all);
  };
  (prefix, cost);
};

/* Credit only common separators followed by a blank. At an inner
   boundary the prefix before this child still costs work on every
   key. The reader itself decides cuts, as for ordinary typing. */
let boundary = (~root, stack, token, closed) =>
  switch (token, place(~root, stack).local) {
  | ("in", Exp) => closed
  | ("=>", Rul) => closed
  | (";", Exp | Mod | Sig)
  | (",", Exp | Typ | Pat)
  | ("+", Exp) => true
  | _ => false
  };

/* A run has only one expansion to look up. Never test successively
   longer prefixes. For a quoted token, use only its delimiter and
   the opening, body and closing batches recognized by next_keys. */
let run = (c, rest) =>
  if (Token.is_string_or_comment_delim(c)) {
    let (body, rest) = List.split_while(rest, ~f=in_text(c.[0]));
    let n = List.is_empty(body) ? 1 : 2;
    switch (rest) {
    | [d, ...rest] when String.equal(c, d) => (c, n + 1, rest)
    | _ => (c, n, rest)
    };
  } else {
    let (tail, rest) =
      Token.is_potential_operand(c)
        ? List.split_while(rest, ~f=Token.is_potential_operand)
        : Token.is_potential_operator(c)
            ? List.split_while(rest, ~f=Token.is_potential_operator)
            : ([], rest);
    (String.concat([c, ...tail]), 1 + List.length(tail), rest);
  };

let recovery_cost = (~root, str) => {
  let rec go = (stack, missing, probes, span, cost, cs) =>
    switch (cs) {
    | [] => cost
    | [c, ...rest] =>
      let (token, n, rest) = run(c, rest);
      let (prefix, work) = charge(n, token, span, missing, probes);
      let probes =
        Triggers.is_refractor_trigger(token)
          ? {
            ...probes,
            visible: probes.visible + 1,
            total: probes.total + 1,
            after_semi: probes.after_semi && !List.is_empty(stack),
          }
          : probes;
      let (stack, change, visible) =
        advance(~root, stack, token, prefix, probes.visible);
      let blank = Option.exists(List.hd(rest), ~f=is_blank);
      let probes =
        expose(~root, stack, probes, visible, token, change < 0 && blank);
      let span =
        blank && boundary(~root, stack, token, change < 0)
          ? switch (stack) {
            | [f, ..._] => f.prefix
            | [] => 0
            }
          : prefix;
      go(stack, missing + change, probes, span, cost +. work, rest);
    };
  go([], 0, hidden(0), 0, 0., Token.to_list(str));
};

/* Keep settled pieces in reverse order. Outer pieces stay aside until
   the end. Inner cuts last as long as their opener is unchanged. Restore
   newest first so each offset refers to the zipper that made the cut. */
let read = (~name, ~observe=ignore, ~min_segment_size, ~root, z, str) => {
  let rec go = (settled, cuts, chars, z: Zipper.t, cs) =>
    switch (cs) {
    | [] => Ok((settled, put_back(z, cuts)))
    | [_, ..._] =>
      observe(z);
      let (keys, rest) = next_keys(z, cs);
      switch (type_keys(~name, ~root, z, keys)) {
      | None => Error(Typing_failed)
      | Some(next) =>
        /* Let the ordinary insertion decide which delimiter this is. If
           it took in a cut, settle that key with its full contents. */
        switch (List.split_while(cuts, ~f=c => !still_open(next, c))) {
        | ([_, ..._] as closed, cuts) =>
          go(settled, cuts, chars, put_back(z, closed), cs)
        | ([], _) =>
          let chars = chars + List.length(keys);
          let split =
            chars >= min_segment_size
            && Option.exists(List.last(keys), ~f=is_blank)
              ? split(~root, settled, cuts, next) : None;
          switch (split) {
          | None => go(settled, cuts, chars, next, rest)
          | Some((settled, cuts, z)) => go(settled, cuts, 0, z, rest)
          };
        }
      };
    };
  go([], [], 0, z, Token.to_list(str));
};

/* A cut was made at the top level. Put the pieces back there, even if
   typing has since taken the caret inside a form. Zipping and unzipping
   would lose that place, including which side of a hole the caret is on. */
let restore = ((settled, z: Zipper.t)) =>
  switch (settled) {
  | [] => z
  | [_, ..._] =>
    let prepend = ((l, r)) => (
      List.fold(settled, ~init=l, ~f=(l, piece) => piece @ l),
      r,
    );
    let { siblings, ancestors }: Relatives.t = z.relatives;
    switch (Util.ListUtil.split_last_opt(ancestors)) {
    | None => Zipper.update_siblings(prepend, z)
    | Some((inner, (a, outer))) =>
      let ancestors = inner @ [(a, prepend(outer))];
      {
        ...z,
        relatives: {
          siblings,
          ancestors,
        },
      };
    };
  };

/* Insert characters one-by-one into a zipper. Used for paste and
   other operations that start from an existing zipper state. `was` is the
   settled code before, if some of it is gone from `zipper_init`. */
let to_zipper =
    (
      ~root,
      ~was: option(Zipper.t)=?,
      ~zipper_init=Zipper.init(),
      str: string,
    )
    : option(Zipper.t) => {
  let z =
    Option.value_map(was, ~default=zipper_init, ~f=was =>
      Settle.go(~was, zipper_init, ~root)
    );
  read(~name="to_zipper", ~min_segment_size=1, ~root, z, str)
  |> Result.ok
  |> Option.map(~f=restore);
};

let read_in_pieces =
    (~min_segment_size=100, ~observe=?, str: string, ~root)
    : result((list(Segment.t), Refractors.t), read_error) => {
  open Util.Result.Syntax;
  let+ (settled, z) =
    read(
      ~name="to_segment",
      ~min_segment_size,
      ~observe?,
      ~root,
      Zipper.init(),
      str,
    );
  let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  (List.rev([final_seg, ...settled]), z.refractors);
};

let to_pieces = (~min_segment_size=?, str, ~root) =>
  read_in_pieces(~min_segment_size?, str, ~root)
  |> Result.ok
  |> Option.map(~f=fst);

/* The pieces, concatenated, with a final top-level regrout to make shapes
   consistent across the boundaries. */
let join_pieces = (pieces: list(Segment.t)): Segment.t =>
  Segment.regrout(Nib.Shape.(concave(), concave()), List.concat(pieces));

let read_segment = (~min_segment_size=?, ~observe=?, str, ~root) => {
  open Util.Result.Syntax;
  let+ (pieces, { manuals, _ }) =
    read_in_pieces(~min_segment_size?, ~observe?, str, ~root);
  (join_pieces(pieces), manuals);
};

let to_segment = (~min_segment_size=?, str, ~root) =>
  read_segment(~min_segment_size?, str, ~root)
  |> Result.ok
  |> Option.map(~f=fst);

/* Decide before the first key. Try every blank during recovery:
   otherwise a temporary cut inside each item can repeatedly displace
   the lasting one between items. */
let recover = (~observe=?, str, ~root) =>
  recovery_cost(~root, str) > recovery_limit
    ? Error(Budget_exceeded)
    : read_segment(~observe?, ~min_segment_size=1, str, ~root);

/* An open quote or bracket needs typing at the caret: splicing a
   segment parsed in isolation leaves the caret after its closing quote.
   Only comments can carry quoted text across a line break. */
let has_balanced_delimiters = (s: string): bool => {
  let chars = Token.to_list(s);
  let stack = ref([]);
  let ok = ref(true);
  /* What closes the text that the character is in */
  let quote = ref(None);
  List.iter(
    ~f=
      c =>
        switch (c) {
        | _ when quote^ == Some(c) => quote := None
        | "\n"
        | "\r"
        | "\r\n" when Option.is_some(quote^) && quote^ != Some("#") =>
          ok := false
        | _ when Option.is_some(quote^) => ()
        | _ when Token.is_string_or_comment_delim(c) => quote := Some(c)
        | "(" => stack := [")", ...stack^]
        | "[" => stack := ["]", ...stack^]
        | "{" => stack := ["}", ...stack^]
        | ")"
        | "]"
        | "}" =>
          switch (stack^) {
          | [top, ...rest] when String.equal(top, c) => stack := rest
          | _ => ok := false
          }
        | _ => ()
        },
    chars,
  );
  ok^ && List.is_empty(stack^) && Option.is_none(quote^);
};

/* Gate for the FastParse paste attempt (segment splice at the caret).
   Requires: caret between tokens, no incomplete tiles, Exp sort, no
   token merging at boundaries, and balanced delimiters in the clipboard.
   Unlike dev's can_fast_paste this does NOT require a top-level caret:
   the splice + remold doesn't depend on ancestors beyond the sort check,
   so nested pastes (inside parens, case arms) take the fast path too.
   Returns the first failing condition (console telemetry), or None when
   the splice is safe. */
let fast_paste_blocker =
    (clipboard: string, z: Zipper.t, ~root): option(string) =>
  if (String.length(clipboard) == 0) {
    Some("empty clipboard");
  } else if (z.caret != Outer) {
    Some("caret is inside a token");
  } else if (!List.is_empty(Zipper.local_missing_shards(z))) {
    Some("incomplete tiles (missing shards) at the caret");
  } else if (Relatives.sort(~root, z.relatives) != Sort.Exp) {
    Some("caret sort is not Exp");
  } else if (!has_balanced_delimiters(clipboard)) {
    Some("clipboard delimiters unbalanced");
  } else if (boundary_merges(clipboard, z)) {
    Some("clipboard would merge with a token at the caret boundary");
  } else {
    None;
  };

/* Fast paste: linear Menhir zip of the clipboard spliced at the caret.
   A failed attempt costs ~1ms, and a hit turns the worst paste case (a
   whole external program) into milliseconds with formatting kept
   verbatim. Error carries why the fast path lost — a gate refusal or the
   parser's bail note — so the call site can report it; the failure POLICY
   (falling back to the slower typing parser) lives there too. */
let fast_paste =
    (clipboard: string, z: Zipper.t, ~root): result(Zipper.t, string) =>
  switch (fast_paste_blocker(clipboard, z, ~root)) {
  | Some(why) => Error("gate refused — " ++ why)
  | None =>
    /* untrimmed: an edge linebreak is pasted text, and the gate's
       boundary check was made on these edges */
    switch (
      FastParse.parsed_of_text(
        ~materialize=Triggers.invoked_projector,
        ~collect_refractors=true,
        ~context=z.relatives.siblings,
        ~root,
        clipboard,
      )
    ) {
    | Error(why) => Error("parse bailed — " ++ why)
    | Ok({ segment, refractors }) =>
      switch (FastParse.as_typed(~place=Insert.place(z, ~root), segment)) {
      | None => Error("typed, it has other tokens")
      | Some(segment) =>
        Ok(
          Zipper.insert_segment(z, segment)
          |> Triggers.apply_refractors(refractors),
        )
      }
    }
  };

/* Typing-parser splice paste: parse the clipboard in isolation with the
   segmented typing parser, then splice the segment and regrout. Slower
   than fast_paste's Menhir path but handles INCOMPLETE forms (flush
   let chains, dangling defs) that Menhir rejects, while producing the
   splice-shaped grout layout the partition-aware auto-indent reads as
   evidence (Test_Indentation flush pins). Sits between fast_paste and
   the char-by-char to_zipper fallback. */
let can_splice_paste = (clipboard: string, z: Zipper.t, ~root): bool => {
  let len = String.length(clipboard);
  len > 0
  && z.caret == Outer
  && List.is_empty(z.relatives.ancestors)
  && List.is_empty(Zipper.local_missing_shards(z))
  && Relatives.sort(~root, z.relatives) == Sort.Exp
  && has_balanced_delimiters(clipboard)
  && !boundary_merges(clipboard, z);
};

let splice_paste = (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let+ (segment, manuals) = read_segment(clipboard, ~root) |> Result.ok;
  Zipper.insert_segment(z, segment)
  |> ZipperBase.update_manuals(were => manuals @ were);
};

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
