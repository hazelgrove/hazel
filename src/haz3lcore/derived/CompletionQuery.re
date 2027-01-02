/* The zipper-facing completion queries: what obligation is the caret
 * pinned to, and what would Tab type for it. Kept apart from
 * CanonicalCompletion so the engine stays segment-in/segment-out
 * (this is the only completion code that reads a Zipper.t). */

open Util;

/* These gapless pairs are single atomic tokens, with no child hole. */
let fuses_empty = (left: Segment.t, text: string): bool =>
  List.last(left)
  |> Option.bind(~f=SpaceNormalize.last_token)
  |> Option.exists(~f=token =>
       List.mem(
         [
           Token.empty_tuple,
           Token.empty_list,
           Token.empty_module,
           Token.empty_string,
         ],
         token ++ text,
         ~equal=String.equal,
       )
     );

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
let insertion_caret = z =>
  z |> Zipper.clear_unparsed_buffer |> Move.unselect_at_focus;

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
let chips_at_caret =
    (~seg: option(Segment.t)=?, z: Zipper.t)
    : list(CanonicalCompletion.insertion) =>
  switch (available(~seg?, z)) {
  | None => []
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
    let matching = (~adjacent: bool, id: Id.t, sides: list(Direction.t)) =>
      indexed
      |> List.filter(~f=((_, ins: CanonicalCompletion.insertion)) =>
           Id.equal(ins.adjacent_id, id)
           && List.mem(sides, ins.side, ~equal=Direction.equal)
           && (adjacent || !is_witness(ins))
         );
    let is_content = (p: Piece.t): bool =>
      switch (p) {
      | Secondary(_)
      | Grout(_) => false
      | _ => true
      };
    /* adjacent = this piece touches the caret (first step of the left
       walk only: witnesses anchor on their token's right side) */
    let rec probe = (ps: list(Piece.t), ~facing: Direction.t, ~adjacent) =>
      switch (ps) {
      | [] => []
      | [p, ...rest] =>
        is_content(p)
          ? matching(~adjacent, Piece.id(p), [facing])
          : matching(
              ~adjacent,
              Piece.id(p),
              [Direction.Left, Direction.Right],
            )
            @ probe(rest, ~facing, ~adjacent=false)
      };
    let (l, r) = insertion_caret(z).relatives.siblings;
    let reversed_left = List.rev(l);
    /* PARTITION GATE: the caret's segment, partitioned as the engine
       partitions it. A linebreak that starts a new partition is where
       the completion's reading changes, so a delimiter typed past it
       lands in a different program when that side has content
       (`if ⏎ ¦1`: then typed at the 1 absorbs it as the branch, which
       the bubble never promised). Contentless partitions after the
       anchor (an empty trailing line) change nothing and stay owned. */
    /* Partition only if the walk found a candidate near the caret. */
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
        (
          (ins: CanonicalCompletion.insertion) =>
            switch (part_of(ins.adjacent_id), caret_part) {
            | (Some(j), Some(k)) =>
              j == k
              || j < k
              && List.for_all(
                   ~f=i => !List.exists(~f=is_content, parts[i]),
                   List.init(k - j, ~f=i => j + 1 + i),
                 )
            | _ => false
            }
        );
      });
    probe(reversed_left, ~facing=Direction.Right, ~adjacent=true)
    @ probe(r, ~facing=Direction.Left, ~adjacent=false)
    |> List.filter(~f=((_, ins)) => Lazy.force(same_reading, ins))
    |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
    |> List.map(~f=snd)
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
                     | (Concave(_), Concave(_)) => !fuses_empty(l, d.text)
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
    );
  };

/* The record Tab dispatches: the first of the caret's chips. The
   quiver draws the same list as the bubble at the caret (QuiverDec
   takes it as ~owned), so the bubble's first delimiter is Tab's by
   construction. */
let chip_at_caret =
    (~seg: option(Segment.t)=?, z: Zipper.t)
    : option(CanonicalCompletion.insertion) =>
  List.nth(chips_at_caret(~seg?, z), 0);

/* A closing shard can take away the gap on its right. Keep an
   operand hole if the delimiter needs one. When writing a definition's
   final shard would make the next member its body, commit the offered
   separator too. Both answers are about the very same shard. */
let after_delimiter =
    (
      seg,
      d: CanonicalCompletion.delimiter_info,
      rest: list(CanonicalCompletion.delimiter_info),
    ) => {
  let tile =
    Option.bind(d.of_shard, ~f=((id, shard)) =>
      switch (
        Segment.find_ctx(
          CanonicalCompletion.for_query(seg).completed_seg,
          id,
        )
      ) {
      | Some((_, _, Tile(t))) => Some((t, shard))
      | Some((_, _, Grout(_) | Secondary(_) | Projector(_))) => None
      | None => None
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

/* Padding is shared by Tab and the caret's preview. Existing whitespace
   belongs to the buffer; only missing padding belongs to the chip. The
   implicit-hole marker is converted to Grout by ApplyCompletion(Next). */
let padding =
    (z: Zipper.t, d: CanonicalCompletion.delimiter_info): (string, string) => {
  let relatives = insertion_caret(z).relatives;
  let word =
    SpaceNormalize.spaced(d.text)
    || List.mem(["=", "->"], d.text, ~equal=String.equal);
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
  let rec beside = (dir, rs) =>
    switch (Relatives.pop(dir, rs)) {
    | Some((p, rest)) when !word && Piece.is_gap(p) => beside(dir, rest)
    | Some((p, _)) => Some(p)
    | None => None
    };
  let before =
    switch (beside(Left, relatives)) {
    | Some(Piece.Secondary(_))
    | None => ""
    | Some(p) =>
      switch (SpaceNormalize.last_token(p)) {
      | Some(t) =>
        !List.mem(SpaceNormalize.tight_after, t, ~equal=String.equal)
        && (word || SpaceNormalize.needs_space(t, d.text))
          ? " " : ""
      | None => word ? " " : ""
      }
    };
  let after =
    switch (beside(Right, relatives)) {
    | Some(Piece.Secondary(_)) =>
      Option.is_some(d.trailing_hole) && word ? " " : ""
    | Some(p) =>
      switch (SpaceNormalize.first_token(p)) {
      | Some(t) => SpaceNormalize.needs_space(d.text, t) || word ? " " : ""
      | None => word ? " " : ""
      }
    | None => word ? " " : ""
    };
  /* Finishing a prefix types just the suffix. When the chip also
     supplies a new hole, keep the space between it and the word. */
  switch (d.typed_len, d.trailing_hole) {
  | (None, _) => (before ++ hole, after)
  | (Some(_), None) => ("", "")
  | (Some(_), Some(_)) => ("", after)
  };
};

let next_delimiters = (~seg=?, z) =>
  switch (chip_at_caret(~seg?, z)) {
  | None
  | Some({ delimiters: [], _ }) => None
  | Some({ delimiters: [{ typed_len: Some(n), text, _ }, ..._], _ })
      when n >= String.length(text) =>
    None
  | Some({ delimiters: [d, ...rest], _ }) => Some((d, rest))
  };

/* Type only the rest of a witnessed delimiter. For an empty pair, the
   placeholder disappears as its brackets join. All other insertions
   keep any intervening holes and spaces in place. */
let next_input = z => {
  open OptUtil.Syntax;
  let z = insertion_caret(z);
  let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let+ (d, rest) = next_delimiters(~seg, z);
  let plain =
    Option.is_some(d.typed_len)
    || fuses_empty(fst(z.relatives.siblings), d.text);
  /* A lone prefix or empty pair has no holes or later separator to check. */
  let (protect_right, separator) =
    plain && List.is_empty(rest)
      ? (false, None) : after_delimiter(seg, d, rest);
  let (before, after) = padding(z, d);
  let text =
    switch (d.typed_len) {
    | Some(n) => String.drop_prefix(d.text, n)
    | None => before ++ d.text
    };
  let input =
    plain
      ? `Plain(text ++ after) : `ProtectHoles((text, after, protect_right));
  (z, input, separator);
};

let tab_action = (~seg: option(Segment.t)=?, z: Zipper.t): option(Action.t) =>
  switch (next_delimiters(~seg?, z)) {
  | None => None
  /* A missing opener follows the plan for the whole form. Typing it
     could pair it with a different closer from the one shown. */
  | Some(({ of_shard: Some((tid, 0)), typed_len: None, _ }, _)) =>
    Some(Action.ApplyCompletion(One(tid)))
  | Some(_) => Some(Action.ApplyCompletion(Next))
  };
