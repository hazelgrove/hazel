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
    let last_char = Util.ListUtil.last(chars);
    let left =
      switch (Zipper.neighbor_token(Left, z)) {
      | None => false
      | Some(t) => Token.is_potential_token(Token.append(t, first_char))
      };
    let right =
      switch (Zipper.neighbor_token(Right, z)) {
      | None => false
      | Some(t) => Token.is_potential_token(Token.append(last_char, t))
      };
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

/* Line endings as the editor keeps them. Token.to_list segments by
   grapheme, and "\r\n" is ONE grapheme, so text with Windows line endings
   arrives as "\r\n" characters, never as a lone "\r": each was inserted as
   an unknown token, leaving an operator hole at the start of every line.
   A lone "\r" (old Mac endings, or a stray one) is a line break too:
   skipping it, as this used to, would glue `in\rx` into `inx`. */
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
      | Some(z) =>
        /* The guard reads the state before an insertion, so an unregrouted
           one (the `\n` ending an unclosed comment, inserted Inner; a `(`
           or `-` right after it) can leave the caret before the stray `##`
           without typing's regrout, and the next token would regroup with
           the grout past the `##`. Regrout then, as typing would have. */
        let z =
          !as_typed && before_string_or_comment(z)
            ? Zipper.remold_regrout(Left, z, ~root) : z;
        go(z, rest);
      };
    };
  let+ z = go(zipper_init, Token.to_list(str));
  /* ~by_run skipped most per-insertion regrouts (all but those
     before_string_or_comment asks for, and rescan_reassemble's when a
     rescan changed something); do it once here. */
  let z = by_run ? Zipper.remold_regrout(Left, z, ~root) : z;
  Zipper.rescan_reassemble(~with_parent=true, Left, z, ~root);
};

/* Check if the zipper is at a "safe split point": top level with
   no incomplete tiles (empty backpack), caret between tokens,
   and we just inserted a whitespace char (ensuring we're at a real
   token boundary, not mid-identifier like 't' before 'type'). At a Mod
   root a member's definition follows its `let … =` at the top level, so
   only a member's `;` ends one there. */
let is_split_point = (~root: Sort.t, c: string, z: Zipper.t): bool =>
  Token.is_secondary(c)
  && z.caret == Outer
  && z.relatives.ancestors == []
  && Zipper.local_missing_shards(z) == []
  && (
    root != Sort.Mod
    || (
      switch (
        Siblings.neighbor(
          Left,
          Siblings.trim_secondary(z.relatives.siblings),
        )
      ) {
      | Some(Tile(t)) => Tile.is_semi(t)
      | None
      | Some(Grout(_) | Projector(_) | Secondary(_)) => false
      }
    )
  );

/* Strip trailing convex grout from a segment. This grout is the
   artifact of Zipper.init()'s initial placeholder that was never
   consumed because we split before content filled it. */
let strip_trailing_grout = (seg: Segment.t): Segment.t => {
  let rec strip_right = (rev_seg: Segment.t): Segment.t =>
    switch (rev_seg) {
    | [Grout({shape: Convex, _}), ...rest] => rest
    | [Secondary(_) as s, ...rest] =>
      switch (strip_right(rest)) {
      | stripped when stripped != rest => [s, ...stripped]
      | _ => rev_seg
      }
    | _ => rev_seg
    };
  seg |> List.rev |> strip_right |> List.rev;
};

/* Segmented parser: splits into independent segments at top-level
   delimiter-complete boundaries to avoid O(n^2) scaling. Each segment
   is parsed independently; trailing grout (from Zipper.init) is
   stripped, segments are concatenated, and a final top-level regrout
   ensures shape consistency across boundaries. */
let to_segment = (str: string, ~root): option(Segment.t) => {
  let chars = str |> Token.to_list;
  let segments = ref([]);
  let current_z = ref(Some(Zipper.init()));
  let chars_since_split = ref(0);
  let min_segment_size = 100;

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

  List.iter(
    ~f=
      c => {
        current_z := insert_char(current_z^, c);
        incr(chars_since_split);
        switch (current_z^) {
        | None => ()
        | Some(z) =>
          if (chars_since_split^ >= min_segment_size
              && is_split_point(~root, line_ending(c), z)) {
            let z = Zipper.remold_regrout(Left, z, ~root);
            let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
            segments := [strip_trailing_grout(seg), ...segments^];
            current_z := Some(Zipper.init());
            chars_since_split := 0;
          }
        };
      },
    chars,
  );

  let+ z = current_z^;
  let z = Zipper.remold_regrout(Left, z, ~root);
  let final_seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
  let all_segments = List.rev([final_seg, ...segments^]);
  let combined = List.concat(all_segments);
  Segment.regrout(Nib.Shape.(concave(), concave()), combined);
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
  ok^ && stack^ == [];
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
  } else if (Zipper.local_missing_shards(z) != []) {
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
    | Ok({segment, refractors}) =>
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
  && z.relatives.ancestors == []
  && Zipper.local_missing_shards(z) == []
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
