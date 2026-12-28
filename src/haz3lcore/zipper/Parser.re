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
    let z =
      Zipper.update_siblings(
        ((l, r)) =>
          (
            List.rev(l) |> List.drop_while(~f=Piece.is_gap) |> List.rev,
            List.drop_while(r, ~f=Piece.is_gap),
          ),
        z,
      );
    let left =
      Option.exists(Zipper.neighbor_token(Left, z), ~f=t =>
        Form.is_potential_token(Token.append(t, first_char))
      );
    let right =
      Option.exists(Zipper.neighbor_token(Right, z), ~f=t =>
        Form.is_potential_token(Token.append(last_char, t))
      );
    left || right;
  };
};

/* The operand that would fill a hole, were [seg] typed there: the first one,
   as typing an operator, or the minus in `- 1`, leaves a probed hole. */
let rec first_operand = (seg: Segment.t): option(Id.t) =>
  switch (seg) {
  | [] => None
  | [Secondary(_) | Grout(_), ...rest] => first_operand(rest)
  | [Projector(pr), ..._] => Some(pr.id)
  | [Tile(t), ...rest] =>
    let is_operand =
      Nib.Shape.equal(fst(Tile.shapes(t)), Convex)
      && !Token.is_potential_operator(Tile.token(t, Tile.l_shard(t)));
    is_operand ? Some(t.id) : first_operand(rest);
  };

/* Regrouting protects a probed hole. Transfer its probe before splicing. */
let splice = (z: Zipper.t, seg: Segment.t): Zipper.t => {
  let filled = {
    let* (hole, z) = Insert.take_grout(~accept=Zipper.has_manual(z), z);
    let+ id = first_operand(seg);
    ProjectorPerform.migrate_refractor(hole, id, z);
  };
  Zipper.insert_segment(Option.value(filled, ~default=z), seg);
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
    splice(z, seg);
  };
};

/* The keys that type a text. */
let keys_of = (text: string): list(string) =>
  Token.to_list(Util.StringUtil.unix_linebreaks(text));

/* Read a run of characters together when it can only lengthen a token.
   In a string, comment or quoted label this also avoids walking the
   whole rest of the program for each key after an odd quote. */
let next_keys = (z: Zipper.t, cs: list(string)) => {
  let continues =
    switch (z.caret, z.selection.content, Zipper.neighbor_token(Right, z)) {
    | (Inner(_), [], Some(t)) when Token.is_string_or_comment(t) =>
      /* A grapheme cluster can hold the closing delimiter with combining marks
         (e.g. `#️⃣`), which also breaks the token's regexp if batched. */
      let delim =
        if (Token.is_comment(t)) {
          '#';
        } else if (Token.is_string(t)) {
          '"';
        } else {
          '`';
        };
      (c => !String.contains(c, delim));
    /* Before existing code, a prefix of a pasted name must not claim a
       delimiter to its right (`forall2` before `->`). Where a character
       can join the right token, insertion must still place the caret
       inside it one character at a time. */
    | (Outer, [], Some(right))
        when
          !Token.is_potential_operand(right)
          && !String.is_prefix(right, ~prefix=".") => Token.is_potential_operand
    | (Outer | Inner(_), _, _) => (_ => false)
    };
  switch (List.split_while(cs, ~f=continues), cs) {
  /* A delimiter the surrounding form awaits has to fill the hole at
     the caret on its first key, before the form closes. */
  | (([_, _, ..._] as keys, _), [c, ...rest])
      when
        z.caret == Outer
        && Option.is_some(Zipper.find_missing_shard(String.concat(keys), z)) => (
      [c],
      rest,
    )
  | (([_, ..._], _) as run, _) => run
  | (([], _), [c, ...cs]) => ([c], cs)
  | (([], _), []) => ([], [])
  };
};

/* Whether the key typed last ended an operand that the next one would go on
   with, or be taken for the end of. A `)` did if it is gone from the left of the
   caret, with the `^^probe` that it completed: the `in` of `^^probe(1)in` is no
   part of the `1`. A quote did if the caret is not between quotes: another one
   opens the `"b"` of `"a""b"`. */
let ended = (~last: string, z: Zipper.t): bool =>
  z.caret == Outer
  && (
    Token.is_string_or_comment_delim(last)
    || String.equal(last, ")")
    && !
         Option.exists(
           Zipper.neighbor_token(Left, z),
           ~f=String.is_suffix(~suffix=")"),
         )
  );

/* On disk a trigger also separates its argument on the left (Lexer.gap_matters).
   Look ahead before the first caret can join a name, as in `in^^probe((x))`. */
let starts_trigger = cs =>
  switch (cs) {
  | ["^", "^", ...rest] =>
    switch (List.split_while(rest, ~f=Token.is_wordish)) {
    | (body, ["(", ..._]) =>
      let token = "^^" ++ String.concat(body);
      Token.is_projector_invoke(token)
      || Triggers.is_refractor_trigger(token);
    | _ => false
    }
  | _ => false
  };

/* Type the first of `cs`, after `last`, without auto_indent, so that the input
   is reproduced faithfully, with no spaces added. Also what was typed and what is
   left. */
let type_keys =
    (
      ~loading=false,
      ~name: string,
      ~root,
      ~last: string,
      z: Zipper.t,
      cs: list(string),
    ) => {
  let (keys, rest) = next_keys(z, cs);
  let z =
    try(
      Settle.type_text(
        ~loading,
        ~auto_indent=false,
        ~apart=
          ended(~last, z)
          || loading
          && z.caret == Outer
          && starts_trigger(cs),
        [String.concat(keys)],
        z,
        ~root,
      )
    ) {
    | exn =>
      print_endline("WARN: Parser." ++ name ++ ": " ++ Exn.to_string(exn));
      None;
    };
  Option.map(z, ~f=z => (z, keys, rest));
};

/* The brackets that loading put around the arguments of probes, taken away where
   the finished text does not need them */
let open_groups = (~root, z: Zipper.t): Zipper.t => {
  let (seg, manuals) =
    ProbeTerms.open_groups(
      ~root,
      Zipper.unselect_and_zip(~erase_buffer=true, z),
      z.refractors.manuals,
    );
  {
    ...Zipper.unzip(seg),
    refractors: {
      ...z.refractors,
      manuals,
    },
  };
};

/* Insert characters one-by-one into a zipper. Used for paste and
   other operations that start from an existing zipper state. `was` is the
   settled code before, if some of it is gone from `zipper_init`. */
let to_zipper =
    (
      ~root,
      ~loading=false,
      ~was: option(Zipper.t)=?,
      ~zipper_init=Zipper.init(),
      str: string,
    )
    : option(Zipper.t) => {
  let rec go = (~last, z, cs) =>
    switch (cs) {
    | [] => Some(z)
    | [_, ..._] =>
      /* No bind: it would leave a frame on the stack for each key. */
      switch (type_keys(~loading, ~name="to_zipper", ~root, ~last, z, cs)) {
      | None => None
      | Some((z, keys, cs)) => go(~last=List.last_exn(keys), z, cs)
      }
    };
  let+ z =
    go(
      ~last="",
      Option.value_map(was, ~default=zipper_init, ~f=was =>
        Settle.step(~was, zipper_init, ~root)
      ),
      keys_of(str),
    );
  loading ? open_groups(~root, z) : z;
};

/* What has to hold at a cut. Reading goes on after a cut with the same zipper,
   only without the settled pieces at its left. So the caret's place (between
   tokens, or inside an unclosed string or comment), all that is right of it
   (the quote that closes a string, or the hole that the next operand fills),
   and the pieces just left of it are as they would be, and the cut has to be
   right only where it is made, somewhere in the left siblings. What comes later
   depends on the pieces before that place in three ways:

   - Delimiters are matched to tiles that wait for them. So the caret is at the
     top level, and all tiles before the cut have their last delimiter, and
     hold no unfinished form if they are unfinished themselves: `rescan` takes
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

/* The last place for a cut in the left siblings: the settled pieces, and the
   zipper without them. None if there is none, or no piece before it. */
let split_settled =
    (~root: Sort.t, z: Zipper.t): option((Segment.t, Zipper.t)) => {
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
      let next =
        at_root && is_operand(t) && reads_alike(shape, seg)
          ? Some((before, seg)) : next;
      let before = [p, ...before];
      let at_root = has_root_sort(t);
      let shape = snd(Tile.shapes(t));
      let due = at_root && !Nib.Shape.equal(shape, Convex);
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
  switch (z.relatives) {
  | { ancestors: [_, ..._], _ } => None
  | { ancestors: [], siblings: (l, r) } =>
    switch (
      go(
        ~cut=None,
        ~next=None,
        ~at_root=true,
        ~due=true,
        ~shape=Nib.Shape.concave(),
        [],
        l,
      )
    ) {
    | None
    | Some(([], _)) => None
    | Some((settled, l)) =>
      Some((
        List.rev(settled),
        {
          ...z,
          relatives: {
            ancestors: [],
            siblings: (l, r),
          },
        },
      ))
    }
  };
};

/* Each inserted character goes over all the pieces read so far several times,
   so the time would grow with the square of the length. The settled pieces are
   put aside at the first blank [min_segment_size] characters or more after the
   last time. What triggers made of the text, such as a probe, is kept beside
   the pieces. */
let read_in_pieces =
    (~min_segment_size=100, ~loading=false, str: string, ~root)
    : option((list(Segment.t), Refractors.t)) => {
  let is_blank = c =>
    List.mem([Token.space, Token.linebreak], c, ~equal=String.equal);
  let rec go = (~last, settled, chars_since_split, z: Zipper.t, cs) =>
    switch (cs) {
    | [] =>
      let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
      Some((List.rev([final_seg, ...settled]), z.refractors));
    | [_, ..._] =>
      switch (type_keys(~loading, ~name="to_segment", ~root, ~last, z, cs)) {
      | None => None
      | Some((z, keys, cs)) =>
        let chars = chars_since_split + List.length(keys);
        let last = List.last_exn(keys);
        switch (
          chars >= min_segment_size && is_blank(last)
            ? split_settled(~root, z) : None
        ) {
        | None => go(~last, settled, chars, z, cs)
        | Some((piece, z)) => go(~last, [piece, ...settled], 0, z, cs)
        };
      }
    };
  go(~last="", [], 0, Zipper.init(), keys_of(str));
};

let to_pieces = (~min_segment_size=?, str, ~root) =>
  read_in_pieces(~min_segment_size?, str, ~root) |> Option.map(~f=fst);

/* The pieces, concatenated, with a final top-level regrout to make shapes
   consistent across the boundaries. */
let join_pieces = (pieces: list(Segment.t)): Segment.t =>
  Segment.regrout(Nib.Shape.(concave(), concave()), List.concat(pieces));

let read_segment = (~min_segment_size=?, ~loading=false, str, ~root) => {
  let+ (pieces, { manuals, _ }) =
    read_in_pieces(~min_segment_size?, ~loading, str, ~root);
  let seg = join_pieces(pieces);
  loading ? ProbeTerms.open_groups(~root, seg, manuals) : (seg, manuals);
};

let to_segment = (~min_segment_size=?, str: string, ~root): option(Segment.t) =>
  read_segment(~min_segment_size?, str, ~root) |> Option.map(~f=fst);

/* An open quote or bracket needs typing at the caret: splicing a
   segment parsed in isolation leaves the caret after its closing quote. */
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
   (falling back to the quadratic typing parser) lives there too. */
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
        ~root,
        clipboard,
      )
    ) {
    | Error(why) => Error("parse bailed — " ++ why)
    | Ok({ segment, refractors }) =>
      switch (FastParse.as_typed(~place=Insert.place(z, ~root), segment)) {
      | None => Error("typed, it has other tokens")
      | Some(segment) =>
        Ok(splice(z, segment) |> Triggers.apply_refractors(refractors))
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
  let+ (segment, manuals) = read_segment(clipboard, ~root);
  /* A probe pasted on the operand that fills a probed hole replaces its own. */
  List.fold_right(
    manuals, ~init=splice(z, segment), ~f=((id, entry: Refractors.entry), z) =>
    ZipperBase.add_manual(~model=entry.model, id, entry.kind, z)
  );
};

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
