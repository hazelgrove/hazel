/* The zipper-facing completion queries: what obligation is the caret
 * pinned to, and what would Tab type for it. Kept apart from
 * CanonicalCompletion so the engine stays segment-in/segment-out
 * (this is the only completion code that reads a Zipper.t). */

open Util;

/* These gapless pairs are single atomic tokens, with no child hole. */
let empty_pair = (a: string, b: string): bool =>
  List.mem(
    [
      Token.empty_tuple,
      Token.empty_list,
      Token.empty_module,
      Token.empty_string,
    ],
    a ++ b,
    ~equal=String.equal,
  );

let unprobed_gap = (z: Zipper.t, p: Piece.t): bool =>
  Piece.is_gap(p) && !Zipper.has_manual(z, Piece.id(p));

let fuses_empty_left = (z: Zipper.t, left: Segment.t, text: string): bool =>
  List.drop_while(List.rev(left), ~f=unprobed_gap(z))
  |> List.hd
  |> Option.bind(~f=SpaceNormalize.last_token)
  |> Option.exists(~f=token => empty_pair(token, text));

/* With no insertions there is no ownership question to answer. */
let available = (~seg=?, z: Zipper.t) =>
  switch (z.caret) {
  | Inner(_) => None
  | Outer =>
    let seg =
      Option.value_or_thunk(seg, ~default=() =>
        Zipper.unselect_and_zip(~erase_buffer=true, z)
      );
    let result = CanonicalCompletion.for_query(seg);
    List.is_empty(result.insertions) ? None : Some(result);
  };

/* The chip is at the focus of the selection. Keep the text on its own
   side of that point when finding, displaying and accepting the offer. */
let insertion_caret = z => {
  let z = z |> Zipper.clear_unparsed_buffer |> Move.unselect_at_focus;
  /* An empty hole after an unfinished comment has no width. As for
     typing, its close still belongs here, before any code delimiter. */
  Option.value(Zipper.in_comment(z), ~default=z);
};

/* A closing shard can take away the gap on its right. Keep an
   operand hole if the delimiter needs one. When writing a definition's
   final shard would make the next member its body, commit the offered
   separator too. Both answers are about the very same shard. */
let after_delimiter =
    (
      completed,
      d: CanonicalCompletion.delimiter_info,
      rest: list(CanonicalCompletion.delimiter_info),
    ) => {
  let tile =
    Option.bind(d.of_shard, ~f=((id, shard)) =>
      switch (Segment.find_ctx(completed, id)) {
      | Some((_, _, Tile(t))) => Some((t, shard))
      | _ => None
      }
    );
  switch (tile) {
  | None => (false, None)
  | Some((t, shard)) =>
    let (_, rn) = Mold.nibs(~index=shard, Tile.mold(t));
    let keep =
      switch (rn.shape) {
      | Concave(_) => true
      | Convex => false
      };
    let boundary =
      switch (List.last(rest)) {
      | Some({ text: ";", of_shard: None, _ })
          when Tile.is_definition_form(t) && shard == Tile.arity(t) - 1 =>
        Some(";")
      | _ => None
      };
    (keep, boundary);
  };
};

/* Every obligation whose insertion zone contains the caret, in ENGINE
   order — landing-site order in the completed program, which is both
   the order the quiver bubble draws them and the order Tab applies.
   The zone is the caret's inter-content run: whitespace/grout
   siblings on either side match insertions anchored on them from
   either side; the bounding content pieces match only insertions on
   their caret-facing side. One stack can split into several records
   sharing the zone (a single-line form glues its closer back to
   content while multiline forms append past the linebreak: `else`
   after `4`, `end in` after the next line's indentation), so the
   nearest anchor is NOT the answer — it flips with the caret's
   column inside the indentation and disagrees with the bubble. */
let at_caret =
    (~seg: option(Segment.t)=?, z: Zipper.t)
    : (list(CanonicalCompletion.insertion), option(Tile.t)) =>
  switch (available(~seg?, z)) {
  | None => (
      [],
      Zipper.equal_caret(z.caret, Outer)
        ? Zipper.missing_shards_hd(z) : None,
    )
  | Some(result) =>
    let indexed = List.mapi(~f=(i, ins) => (i, ins), result.insertions);
    /* a witness in progress (typed prefix of a delimiter): its Tab
       text is the token REMAINDER, which only extends the prefix when
       the caret abuts the typed token — past the hole after it
       (`e ?|`) the remainder would land as a stray `lse`. Owned only
       when adjacent. */
    let is_witness = (ins: CanonicalCompletion.insertion) =>
      switch (ins.delimiters) {
      | [{ typed_len: Some(n), text, _ }, ..._] => n < String.length(text)
      | _ => false
      };
    /* What follows the remainder waits for it at the same token. */
    let has_witness = id =>
      List.exists(result.insertions, ~f=ins =>
        Id.equal(ins.adjacent_id, id) && is_witness(ins)
      );
    let matching = (~adjacent: bool, id: Id.t, sides: list(Direction.t)) =>
      indexed
      |> List.filter(~f=((_, ins: CanonicalCompletion.insertion)) =>
           Id.equal(ins.adjacent_id, id)
           && List.mem(sides, ins.side, ~equal=Direction.equal)
           && (adjacent || !has_witness(id))
         );
    /* adjacent = this piece touches the caret (first step of the left
       walk only: witnesses anchor on their token's right side) */
    let rec probe = (ps: list(Piece.t), ~facing: Direction.t, ~adjacent) =>
      switch (ps) {
      | [] => []
      | [p, ..._] when Piece.is_unclosed_comment(p) =>
        /* Its close belongs immediately after the text. No chip for
           surrounding code can be typed inside an open comment. */
        adjacent ? matching(~adjacent, Piece.id(p), [facing]) : []
      | [p, ...rest] =>
        Piece.is_content(p)
          ? matching(~adjacent, Piece.id(p), [facing])
          : matching(
              ~adjacent,
              Piece.id(p),
              [Direction.Left, Direction.Right],
            )
            @ probe(rest, ~facing, ~adjacent=false)
      };
    let caret = insertion_caret(z);
    let (l, r) = caret.relatives.siblings;
    let reversed_left = List.rev(l);
    /* PARTITION GATE: the caret's segment, partitioned as the engine
       partitions it. A linebreak that starts a new partition is where
       the completion's reading changes, so a delimiter typed past it
       lands in a different program when that side has content
       (`if ⏎ ¦1`: then typed at the 1 absorbs it as the branch, which
       the bubble never promised). Contentless partitions after the
       anchor (an empty trailing line) change nothing and stay owned. */
    let same_reading =
      lazy({
        let parts =
          CanonicalCompletion.partition_segment(l @ r)
          |> List.map(~f=fst)
          |> Array.of_list;
        let part_of = (id: Id.t): option(int) => {
          let rec go = k =>
            k >= Array.length(parts)
              ? None
              : List.exists(
                  ~f=(q: Piece.t) => Id.equal(Piece.id(q), id),
                  parts[k],
                )
                  ? Some(k) : go(k + 1);
          go(0);
        };
        let caret_part =
          switch (reversed_left, r) {
          | ([p, ..._], _)
          | ([], [p, ..._]) => part_of(Piece.id(p))
          | ([], []) => None
          };
        let same_reading = (ins: CanonicalCompletion.insertion) =>
          switch (part_of(ins.adjacent_id), caret_part) {
          | (Some(j), Some(k)) =>
            j == k
            || j < k
            && List.for_all(
                 ~f=i => !List.exists(~f=Piece.is_content, parts[i]),
                 List.init(k - j, ~f=i => j + 1 + i),
               )
          | _ => false
          };
        same_reading;
      });
    /* In a type an open list can end before a semicolon. A Tab
       turning it into an expression would take the semicolon into
       the list. Wait for the closer to land at the planned spot. */
    let moves_closer = () =>
      switch (List.find(r, ~f=Piece.is_content)) {
      | Some(Tile(t))
          when
            !Tile.has_end(Right, t)
            && Token.is_opening_bracket(Tile.token(t, 0))
            && CanonicalCompletion.clippable_sort(snd(Tile.nibs(t)).sort) =>
        switch (Segment.find_ctx(result.completed_seg, t.id)) {
        | Some((seg, i, Tile(u))) =>
          let slot = Mold.child_sort(Tile.mold(u), 0);
          !CanonicalCompletion.clippable_sort(slot)
          && List.exists(List.drop(seg, i + 1), ~f=Piece.is_content);
        | Some((_, _, Grout(_) | Secondary(_) | Projector(_)))
        | None => false
        }
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => false
      };
    /* A missing opener can move across the newly finished form
       if the slot starts at a stranded closer, as in `let x y}`. */
    let loose = (p: Piece.t) =>
      switch (p) {
      | Tile(t) => !Tile.has_end(Left, t)
      | Grout(_)
      | Secondary(_)
      | Projector(_) => false
      };
    let stable = (t: Tile.t) => {
      (
        Tile.has_end(Right, t)
        || !
             Option.exists(
               List.find(reversed_left, ~f=Piece.is_content),
               ~f=loose,
             )
      )
      && (
        switch (caret.relatives.ancestors) {
        | [(_, (_, after)), ..._] => !List.exists(after, ~f=loose)
        | [] => true
        }
      )
      && !moves_closer();
    };
    /* Where a missing opener goes depends on the forms before its closer:
       `fun -> {x}`, but `{fun -> x}` once the arrow is there. And in a
       module brace `let x = 1` needs no `in`. Stacked delimiters can
       move too: in `if a then type t = Int 1`, accepting `in` moves
       the planned `else` past the 1. */
    let keeps_plan = (~stacked, ~head, ~more, id, i) =>
      switch (List.find(l @ r, ~f=p => Id.equal(Piece.id(p), id))) {
      | Some(Tile(t))
          when
            List.exists(r, ~f=loose)
            || stacked
            && List.exists(r, ~f=Piece.is_content) =>
        let sort = Ancestors.sort(Exp, caret.relatives.ancestors);
        let plan = seg =>
          CanonicalCompletion.complete_segment_deep(~sort, seg).completed_seg
          |> Reassociate.tokens_of_segment;
        let shard = Piece.Tile(Tile.shard_of(t, i));
        /* Test the same landing that Tab will make. A supplied member
           separator keeps the following declaration out of the new body. */
        let (_, boundary) =
          after_delimiter(result.completed_seg, head, more);
        let suffix =
          switch (boundary) {
          | Some(_) => [
              Piece.mk_tile((Compound(CellJoin), sort), []),
              ...r,
            ]
          | None => r
          };
        let accepted =
          Segment.reassemble(l @ [shard, ...suffix])
          |> Segment.settle(~was=[], _, sort)
          |> Segment.regrout((Nib.Shape.concave(), Nib.Shape.concave()));
        List.equal(String.equal, plan(l @ r), plan(accepted));
      | Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_))
      | None => true
      };
    /* Typing the first chip must fill that shard of that form.
       In `test a test b en c`, the inner test would take an outer end. */
    let ready = (owned: list(CanonicalCompletion.insertion)) =>
      switch (owned) {
      | [
          { delimiters: [{ of_shard: Some((id, i)), text, _ }, ..._], _ },
          ..._,
        ]
          when i > 0 =>
        switch (Zipper.missing_shards_hd(caret)) {
        | None => owned
        | Some(t) =>
          let next =
            Id.equal(t.id, id)
              ? Tile.l_shard(t) == i && stable(t)
              /* Skip an inner obligation only if the enclosing
                 form still has the sort it has at the caret. */
              : Option.exists(
                  Zipper.find_missing_shard(text, caret), ~f=(u: Tile.t) =>
                  Id.equal(u.id, id)
                  && stable(u)
                  && (
                    switch (Segment.find_ctx(result.completed_seg, id)) {
                    | Some((_, _, Tile(v))) => Sort.equal(u.sort, v.sort)
                    | Some((_, _, Grout(_) | Secondary(_) | Projector(_)))
                    | None => false
                    }
                  )
                );
          next ? owned : [];
        }
      /* An opener has no earlier delimiter to wait for, and other offers belong to no form. */
      | _ => owned
      };
    let owned =
      probe(reversed_left, ~facing=Direction.Right, ~adjacent=true)
      @ probe(r, ~facing=Direction.Left, ~adjacent=false)
      |> List.filter(~f=((_, ins)) => Lazy.force(same_reading, ins))
      |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
      |> List.map(~f=snd);

    let keeps = (owned: list(CanonicalCompletion.insertion)) =>
      switch (owned) {
      | [
          {
            delimiters:
              [
                { of_shard: Some((id, i)), typed_len: None, _ } as head,
                ...more,
              ],
            _,
          },
          ...rest,
        ] =>
        /* Only another form's delimiter can move past its body. A
           supplied semicolon alone can disappear after a closer: a
           completed call can stand before the next member unaided. */
        let stacked =
          List.exists(more, ~f=(d: CanonicalCompletion.delimiter_info) =>
            Option.is_some(d.of_shard)
          )
          || !List.is_empty(rest);
        keeps_plan(~stacked, ~head, ~more, id, i) ? owned : [];
      /* A typed prefix already holds its place in the plan. Without an offer or its form there is nothing to compare. */
      | _ => owned
      };

    /* Put_down is available away from an offer. When the first offer
       must wait, the missing shard would bypass that same check. */
    let fallback = List.is_empty(owned) ? Zipper.missing_shards_hd(z) : None;
    owned
    |> ready
    |> keeps
    |> List.mapi(~f=(k, ins: CanonicalCompletion.insertion) =>
         k != 0
           ? ins
           : (
             switch (ins.delimiters) {
             | [] => ins
             | [d, ...rest] =>
               let left =
                 reversed_left |> List.find(~f=p => !Piece.is_secondary(p));
               let leading_hole =
                 switch (left, d.of_shard, d.typed_len) {
                 | (Some(p), Some((id, shard)), None) =>
                   switch (
                     Piece.nibs(p),
                     Segment.find_ctx(result.completed_seg, id),
                   ) {
                   | (Some((_, rn)), Some((_, _, Piece.Tile(t)))) =>
                     let (ln, _) = Mold.nibs(~index=shard, Tile.mold(t));
                     switch (rn.shape, ln.shape) {
                     | (Concave(_), Concave(_)) =>
                       !fuses_empty_left(z, l, d.text)
                     | _ => false
                     };
                   | _ => d.leading_hole
                   }
                 | _ => d.leading_hole
                 };
               {
                 ...ins,
                 delimiters: [
                   {
                     ...d,
                     leading_hole,
                   },
                   ...rest,
                 ],
               };
             }
           )
       )
    |> (
      owned => {
        /* The rightmost preview boundary meets the existing buffer even
           across spaces/newlines. A hole already there is not an insertion.
           Keep holes BETWEEN delimiters: they belong to the completion. */
        let right_hole =
          switch (List.find(~f=p => !Piece.is_secondary(p), r)) {
          | Some(Grout({ shape, _ })) => Some(shape)
          | Some(Tile(t)) when Tile.is_explicit_hole(t) =>
            Some(Grout.Convex)
          | _ => None
          };
        List.mapi(
          ~f=
            (i, ins: CanonicalCompletion.insertion) =>
              Option.is_none(right_hole) || i != List.length(owned) - 1
                ? ins
                : {
                  ...ins,
                  delimiters:
                    List.mapi(
                      ~f=
                        (j, d: CanonicalCompletion.delimiter_info) =>
                          j == List.length(ins.delimiters)
                          - 1
                          && Option.equal(
                               Grout.equal_shape,
                               d.trailing_hole,
                               right_hole,
                             )
                            ? {
                              ...d,
                              trailing_hole: None,
                            }
                            : d,
                      ins.delimiters,
                    ),
                },
          owned,
        );
      }
    )
    |> (chips => (chips, fallback));
  };

let chips_at_caret = (~seg=?, z) => fst(at_caret(~seg?, z));

/* The record Tab dispatches: the first of the caret's chips. The
   quiver draws the same list as the bubble at the caret (QuiverDec
   takes it as ~owned), so the bubble's first delimiter is Tab's by
   construction. */
let chip_at_caret =
    (~seg: option(Segment.t)=?, z: Zipper.t)
    : option(CanonicalCompletion.insertion) =>
  List.nth(chips_at_caret(~seg?, z), 0);

let spaced_delimiter = text =>
  SpaceNormalize.spaced(text)
  || List.mem(["=", "->"], text, ~equal=String.equal);

/* Padding is shared by Tab and the caret's preview. Existing whitespace
   belongs to the buffer; only missing padding belongs to the chip. The
   implicit-hole marker is converted to Grout by ApplyCompletion(Next). */
let padding =
    (z: Zipper.t, d: CanonicalCompletion.delimiter_info): (string, string) => {
  let relatives = insertion_caret(z).relatives;
  let word = spaced_delimiter(d.text);
  /* no space between the hole and a closer or separator: `(1, ?)`, not
     `(1, ? )` (the marker is not a token SpaceNormalize.needs_space can
     judge, so the tight-before list is consulted directly) */
  let hole =
    d.leading_hole
      ? Token.implicit_hole_marker
        ++ (
          List.mem(SpaceNormalize.tight_before, d.text, ~equal=String.equal)
            ? "" : " "
        )
      : "";
  /* At the edge of a child the next token is an enclosing delimiter,
     as in `case(0)¦in`. Look through empty holes unless the delimiter
     needs a space even beside a hole. */
  let beside = dir => Relatives.neighbor(~skip_gaps=!word, dir, relatives);
  let before =
    switch (beside(Left)) {
    | Some(p) when Piece.ends_line(p) && !Token.is_comment_close(d.text) => "\n"
    | Some(Piece.Secondary(_))
    | None => ""
    | Some(p) =>
      switch (SpaceNormalize.last_token(p)) {
      /* Touching brackets would turn the planned operand into a literal. */
      | Some(t) when empty_pair(t, d.text) => d.leading_hole ? "" : " "
      | Some(t) =>
        !List.mem(SpaceNormalize.tight_after, t, ~equal=String.equal)
        && (word || SpaceNormalize.needs_space(t, d.text))
          ? " " : ""
      | None => word ? " " : ""
      }
    };
  let after =
    switch (beside(Right)) {
    | Some(Piece.Secondary(_)) =>
      Option.is_some(d.trailing_hole) && word ? " " : ""
    | Some(p) =>
      switch (SpaceNormalize.first_token(p)) {
      | Some(t) when empty_pair(d.text, t) =>
        /* In `) )` the first closer need not be the partner. */
        switch (d.of_shard) {
        | Some((id, 0)) when Id.equal(id, Piece.id(p)) => " "
        | Some(_)
        | None => ""
        }
      | Some(t) => SpaceNormalize.needs_space(d.text, t) || word ? " " : ""
      | None => word ? " " : ""
      }
    | None => word ? " " : ""
    };
  (before ++ hole, after);
};

let next_delimiter = chips =>
  switch ((List.hd(chips): option(CanonicalCompletion.insertion))) {
  | None
  | Some({ delimiters: [], _ }) => None
  | Some({ delimiters: [{ typed_len: Some(n), text, _ }, ..._], _ })
      when n >= String.length(text) =>
    None
  | Some({ delimiters: [d, ...rest], _ }) => Some((d, rest))
  };

/* Type only the rest of a witnessed delimiter. Insertions
   keep any intervening holes and spaces in place. A missing opener
   carries its shown partner id so typing pairs it with that closer. */
let next_input = z => {
  open OptUtil.Syntax;
  let z = insertion_caret(z);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let+ (d, rest) = next_delimiter(chips_at_caret(~seg, z));
  let partner =
    switch (d.of_shard, d.typed_len) {
    | (Some((tid, 0)), None) => Some(tid)
    | (Some((_, _)) | None, Some(_) | None) => None
    };
  let plain =
    Option.is_some(d.typed_len)
    || fuses_empty_left(z, fst(z.relatives.siblings), d.text);
  /* A lone prefix or empty pair has no holes or later separator to check. */
  let (protect_right, separator) =
    plain && List.is_empty(rest)
      ? (false, None)
      : after_delimiter(
          CanonicalCompletion.for_query(seg).completed_seg,
          d,
          rest,
        );
  let input =
    switch (d.typed_len) {
    | Some(n) => `Plain(String.drop_prefix(d.text, n))
    | None when Token.is_comment_close(d.text) => `Plain(d.text)
    | None =>
      let (before, after) = padding(z, d);
      let text = before ++ d.text;
      plain
        ? `Plain(text ++ after) : `ProtectHoles((text, after, protect_right));
    };
  (z, partner, input, separator);
};

let chip_action = chips =>
  Option.map(next_delimiter(chips), ~f=_ => Action.ApplyCompletion(Next));

[@for_tests]
let tab_action = (~seg=?, z) => chip_action(chips_at_caret(~seg?, z));

/* A Tab that edits is recorded in history. Otherwise Tab navigates. */
let tab_edit = (z: Zipper.t): option(Action.t) =>
  if (Selection.is_buffer(z.selection)) {
    Some(Buffer(Accept));
  } else {
    let (chips, fallback) = at_caret(z);
    switch (fallback) {
    | Some(_) => Some(Put_down)
    | None => chip_action(chips)
    };
  };
