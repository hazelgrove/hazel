open Util.OptUtil.Syntax;
open Poly;

/* Segment cache for paste optimization. When a copy/cut captures a
   complete segment, it's cached here. On paste, if the clipboard text
   matches the cached text, we splice the segment directly instead of
   reparsing. Cache is set from Page.re on copy/cut. */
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
   (e.g. pasting `+2` right after `x1`)? Shared by the segment-cache
   paste, the FastParse paste gate and the splice-paste gate. A whole-piece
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

/* Try pasting from segment cache. Returns Some if cache hits and
   guards pass (caret Outer, no token merging at boundaries).
   The segment gets fresh IDs to support multiple pastes. */
let try_segment_paste =
    (clipboard: string, z: Zipper.t, ~root): option(Zipper.t) => {
  let trim = Token.trim_leading_code_whitespace;
  switch (segment_cache^) {
  | Some((cached, seg)) when String.equal(trim(cached), trim(clipboard)) =>
    if (z.caret != Outer) {
      None;
    } else if (!String.equal(trim(clipboard), "")
               && !boundary_merges(trim(clipboard), z)) {
      let seg = Segment.IDs.replace(seg);
      Some(Zipper.insert_segment(z, seg, ~root));
    } else {
      None;
    }
  | _ => None
  };
};

/* The editor keeps line breaks as "\n". Token.to_list segments by grapheme,
   and "\r\n" is one grapheme, so Windows text arrives as "\r\n" (never a
   lone "\r"); inserted as is, it would be an unknown token. A lone "\r"
   (old Mac endings, or a stray one) is also a line break: dropping it
   would glue `in\rx` into `inx`. */
let line_ending = (c: string): string =>
  switch (c) {
  | "\r\n"
  | "\r" => "\n"
  | c => c
  };

/* The longest prefix of [chars] that stays one operand, or one operator,
   at every step: exactly the characters typing would keep appending to
   the token they start. Brackets, quotes, comment delimiters and
   whitespace are in neither class, so they always come one at a time. */
let take_run = (chars: list(string)): option((string, list(string))) => {
  let same_class =
    switch (chars) {
    | [c, ..._] when Token.is_potential_operand(c) =>
      Some(Token.is_potential_operand)
    | [c, ..._] when Token.is_potential_operator(c) =>
      Some(Token.is_potential_operator)
    | _ => None
    };
  let+ same_class = same_class;
  let fits = t => Token.is_potential_token(t) && same_class(t);
  let rec go = (acc, rest) =>
    switch (rest) {
    | [c, ...rest'] when fits(acc ++ c) => go(acc ++ c, rest')
    | _ => (acc, rest)
    };
  go(List.hd_exn(chars), List.tl_exn(chars));
};

/* Insert characters one-by-one into a zipper. Used for paste and
   other operations that start from an existing zipper state.
   With ~by_run, a run from take_run goes in as one insertion whenever
   the caret is between tokens, and insertions skip their regrout, which
   is done once at the end: regrouting walks the whole sibling run, so
   doing it per insertion made loading quadratic in the run's length. */
let to_zipper =
    (~by_run=false, ~root, ~zipper_init=Zipper.init(), str: string)
    : option(Zipper.t) => {
  /* Insert.go's first arm reads a quote typed just left of a string or
     quoted label as closing it, and skips over it. A line break inside an
     unclosed string or quoted label splits it, leaving a stray `""` (or
     ``) right of the caret. Typing regrouts after each insertion, which
     puts grout between the caret and that stray as soon as the text needs
     a hole, so a later quote opens a new string. So while the caret sits
     just left of a string, quoted label or comment, ~by_run loads as
     typing does (a character at a time, each regrouted), or a next line
     `x"s"` would read its first quote as closing the stray. Well-formed text
     has the caret there only inside the literal, where it is Inner. A
     comment runs across line breaks, so it leaves no such stray. Look past
     grout: after `1 +` a convex hole sits before the stray, and a token
     that fills it (`(`, `let`, ...) would, unregrouted, leave the stray as
     the caret's neighbour again. */
  let before_string_or_comment = (z: Zipper.t): bool =>
    z.caret == Outer
    && (
      switch (
        List.find(snd(z.relatives.siblings), ~f=p => !Piece.is_grout(p))
      ) {
      | Some(p) =>
        Option.exists(Piece.token_of(p), ~f=Token.is_string_or_comment)
      | None => false
      }
    );
  let insert = (~regrout, z: Zipper.t, c: string): option(Zipper.t) =>
    /* Disable auto_indent so Parser faithfully reproduces input without adding spaces */
    try(Insert.go(~auto_indent=false, ~regrout, line_ending(c), z, ~root)) {
    /* Running out of stack or memory is not a parse failure: re-raise, so
       a regression on large slides fails loudly instead of as a WARN. */
    | (Stack_overflow | Out_of_memory) as exn => raise(exn)
    | exn =>
      print_endline("WARN: Parser.to_zipper: " ++ Exn.to_string(exn));
      None;
    };
  let rec go = (z: Zipper.t, chars: list(string)): option(Zipper.t) =>
    switch (chars) {
    | [] => Some(z)
    | [c, ...rest] =>
      let as_typed = !by_run || before_string_or_comment(z);
      let (s, rest) =
        switch (
          !as_typed && z.caret == Outer && z.selection.content == []
            ? take_run(chars) : None
        ) {
        | Some(run) => run
        | None => (c, rest)
        };
      /* A direct self call, which js_of_ocaml compiles to a loop. Through
         `let*` it was a call inside Option.bind's closure: a stack frame per
         run of characters, each holding the zipper it started from, so a
         20 KB slide overflowed the stack or ran out of memory. */
      switch (insert(~regrout=as_typed, z, s)) {
      | None => None
      | Some(z) => go(z, rest)
      };
    };
  let+ z = go(zipper_init, Token.to_list(str));
  /* ~by_run skipped most per-insertion regrouts (all but those
     before_string_or_comment asks for, and rescan_reassemble's when a
     rescan changed something); do it once here. */
  let z = by_run ? Zipper.remold_regrout(Left, z, ~root) : z;
  Zipper.rescan_reassemble(~with_parent=true, Left, z, ~root);
};

/* What has to hold at a cut. Reading goes on after a cut with the same zipper,
   only without the settled pieces at its left. So the caret's place (between
   tokens, or inside an unclosed string or comment), all that is right of it
   (the quote that closes a string), and the pieces just left of it are as
   they would be, and the cut has to be right only where it is made, somewhere
   in the left siblings. What comes later depends on the pieces before that
   place in three ways:

   - Delimiters are matched to tiles that wait for them. So the caret is at the
     top level, and all tiles before the cut are complete.
   - A character joins, replaces or closes the token next to the caret, or
     fills the hole there. A blank or a comment stays where it is, so nothing
     is done past one: there is one between the cut and the caret.
   - Remolding and regrouting go left to right, with a sort and a shape. A
     piece is read from the root sort and a concave shape. So the cut is where
     that is their state, or where the state's shape makes no difference:
     + after a tile of the root sort that expects an operand of it (`in`, `;`,
       `+`), and after the blanks and comments that follow that tile, up to a
       hole: a hole's place among the blanks is settled from the tile on;
     + before an operand of the root sort, if the tile before it also has that
       sort, and expects nothing or something of it. A projector is such an
       operand at any sort: it is convex, and remolding does not change it.
       The same operand after an operand of another sort, as in
       `x : (T) ... U`, is not one: there the sort is another.
     The shape does make a difference to a name after the cut that may still
     become a tuple's label: an `=` after it takes `a` as one at the start or
     after a `,`, but not after a `+`. See [reads_alike].

   The left siblings must also be as remolding and regrouting leave them, which
   is not so just after a `)` that expanded a `^^probe(...)`. They are after a
   blank, however it was inserted: [to_pieces] cuts only then. */

/* Whether what is after a cut is read the same with [shape] before it as with
   the concave shape that reading starts from. If only one of them lets an `=`
   have the first operand as its label, what follows that operand has to show
   that it is none. */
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
    | Some((Tile(t), rest)) =>
      Option.is_none(Segment.remold_tile(Label, Nib.Shape.concave(), t))
      || (
        switch (first_piece(rest)) {
        | None => false
        | Some((Tile(next), _)) => !Tile.has_label_of(next, TupleLabeled)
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
    | [Tile(t), ..._] when !Tile.is_complete(t) => cut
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
   last time. */
let to_pieces =
    (~min_segment_size=100, str: string, ~root): option(list(Segment.t)) => {
  let segments = ref([]);
  let current_z = ref(Some(Zipper.init()));
  let chars_since_split = ref(0);

  let insert_char = (z: option(Zipper.t), c: string): option(Zipper.t) => {
    let* z = z;
    /* Disable auto_indent so Parser faithfully reproduces input without
     * adding spaces. Matches to_zipper's behavior. */
    try(Insert.go(~auto_indent=false, line_ending(c), z, ~root)) {
    /* As in to_zipper: not a parse failure. */
    | (Stack_overflow | Out_of_memory) as exn => raise(exn)
    | exn =>
      print_endline("WARN: Parser.to_segment: " ++ Exn.to_string(exn));
      None;
    };
  };
  /* Applied after line_ending, so a CRLF pair or a lone CR is a linebreak. */
  let is_blank = c =>
    List.mem([Token.space, Token.linebreak], c, ~equal=String.equal);

  List.iter(
    ~f=
      c => {
        current_z := insert_char(current_z^, c);
        incr(chars_since_split);
        if (chars_since_split^ >= min_segment_size
            && is_blank(line_ending(c))) {
          switch (Option.bind(current_z^, ~f=split_settled(~root))) {
          | None => ()
          | Some((settled, z)) =>
            segments := [settled, ...segments^];
            current_z := Some(z);
            chars_since_split := 0;
          };
        };
      },
    Token.to_list(str),
  );

  let+ z = current_z^;
  let z = Zipper.remold_regrout(Left, z, ~root);
  let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  List.rev([final_seg, ...segments^]);
};

/* The pieces, concatenated, with a final top-level regrout to make shapes
   consistent across the boundaries. */
let to_segment = (~min_segment_size=?, str: string, ~root): option(Segment.t) => {
  let+ pieces = to_pieces(~min_segment_size?, str, ~root);
  Segment.regrout(Nib.Shape.(concave(), concave()), List.concat(pieces));
};

/* Quick O(n) check that clipboard has balanced parens/brackets/braces.
   Under the Menhir path unbalanced text just fails to parse and falls
   back, so this is a cheap pre-filter (skip the parse attempt), not a
   correctness requirement. Conservative: delimiters inside string
   literals cause false negatives, falling back to the slow path. */
let has_balanced_delimiters = (s: string): bool => {
  let chars = Token.to_list(s);
  let stack = ref([]);
  let ok = ref(true);
  List.iter(
    ~f=
      c =>
        switch (c) {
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
  ok^ && List.is_empty(stack^);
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
      /* Like Zipper.insert_segment, but regrout with Left so the caret
         lands BEFORE any grout a body-less fragment opens (matching the
         typing path), not after it. */
      Ok(
        Zipper.rescan_reassemble(
          ~with_parent=true,
          Left,
          z
          |> Zipper.replace_selection(Right, segment)
          |> Zipper.unselect
          |> Zipper.remold_regrout(Left, ~root),
          ~root,
        )
        |> Triggers.apply_refractors(refractors),
      )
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
  let+ seg = to_segment(clipboard, ~root);
  let z = Zipper.insert_segment(z, seg, ~root);
  Zipper.rescan_reassemble(Left, z, ~root);
};

let to_term = (s: string, ~root): option(Language.Exp.t) => {
  let+ seg = to_segment(s, ~root);
  let z = Zipper.unzip(seg);
  MakeTerm.from_zip_for_sem(z, ~root).term;
};
