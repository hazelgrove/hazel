open Util.OptUtil.Syntax;
open TyDiSuggestion;
open Language;
open Poly;

/* Minimum number of characters required before showing completions.
 * Adjust this value to control when suggestions first appear. */
let min_prefix_len = 2;

/* Delimiter suggestions come from the completion engine: a witness
   insertion anchored at the token left of the caret is the engine
   recognizing that token, so ghost and quiver share one recognition
   source. Syntax-derived; needs no statics. */
let suggest_witnesses = (z: Zipper.t): list(t) =>
  switch (z.caret, z.relatives.siblings |> fst |> List.rev) {
  | (Outer, [Tile({ id, _ } as t), ..._]) when Tile.arity(t) == 1 =>
    let tok = Tile.token(t, 0);
    let seg = Zipper.unselect_and_zip(~erase_buffer=true, z);
    let result = CanonicalCompletion.for_editor(seg);
    result.insertions
    |> List.filter_map(~f=(i: CanonicalCompletion.insertion) =>
         Id.equal(i.adjacent_id, id) && i.side == Util.Direction.Right
           ? switch (i.delimiters) {
             | [{ typed_len: Some(n), text, _ }, ..._]
                 when n == Token.length(tok) =>
               Some({
                 content: text,
                 strategy: Any(FromMissingShards),
                 tail: [],
               })
             | _ => None
             }
           : None
       );
  | _ => []
  };

/* Check if the expected type is unknown (no type annotation context) */
let has_unknown_expectation = (ci: Info.t): bool =>
  switch (ci) {
  | InfoExp({ ana, _ })
  | InfoPat({ ana, _ }) =>
    switch (Typ.term_of(ana)) {
    | Unknown(_) => true
    | _ => false
    }
  | _ => false
  };

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest = (~prefix=?, ci: Info.t, z: Zipper.t): list(t) => {
  /* NOTE: Sorting ensures that if we have an exact match already,
   * we won't suggest extending it, but straight-up lexical sorting
   * may not be desirable in other ways, for example maybe we want
   * recency bias in ctx. Revisit this later. I'm sorting before
   * combination because we want missing-shard suggestions to show up first */
  switch (ci) {
  | InfoExp({ dot_labels, _ }) when !List.is_empty(dot_labels) =>
    List.map(
      ~f=
        label =>
          TyDiSuggestion.{
            content: label,
            strategy: Exp(Common(FromCtx(Label(label) |> Typ.fresh))),
            tail: [],
          },
      dot_labels,
    )
  | InfoTyp({
      expects: TypExpectation.LabelProjectionExpected(Some(labels)),
      _,
    })
      when !List.is_empty(labels) =>
    List.map(
      ~f=
        label =>
          TyDiSuggestion.{
            content: label,
            strategy: Typ(FromCtx),
            tail: [],
          },
      labels,
    )
  | InfoExp({ label_sort: true, _ })
  | InfoPat({ label_sort: true, _ })
  | InfoExp({ cls: Exp(Label), _ })
  | InfoPat({ cls: Pat(Label), _ })
  | InfoTyp({ cls: Typ(Label), _ })
  | InfoExp({ cls: Exp(TupLabel), _ })
  | InfoPat({ cls: Pat(TupLabel), _ })
  | InfoTyp({ cls: Typ(TupLabel), _ }) => []
  | _ =>
    /* When the expected type is unknown (e.g., no type annotation),
     * prioritize keywords/forms over context variables. This prevents
     * e.g. 'f' completing to 'false' when the user likely wants 'fun'. */
    let forms =
      TyDiForms.suggest_leading(ci)
      @ TyDiForms.suggest_operand(ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    let ctx_suggestions =
      TyDiCtx.suggest_variable(~prefix?, ci)
      @ TyDiCtx.suggest_lookahead_variable(~prefix?, ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    let operators =
      TyDiForms.suggest_operator(ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    if (has_unknown_expectation(ci)) {
      /* Unknown type: keywords first, then context, then operators */
      suggest_witnesses(z) @ forms @ ctx_suggestions @ operators;
    } else {
      /* Known type: context variables first (type-directed), then forms */
      suggest_witnesses(z) @ ctx_suggestions @ forms @ operators;
    };
  };
};

/* The monotile to the left of the caret (with its id) — the anchor
 * for suggestions; we currently only suggest in such situations */
let anchor_to_left = (z: Zipper.t): option((Id.t, string)) =>
  switch (z.caret, z.relatives.siblings |> fst |> List.rev) {
  | (Outer, [Tile({ id, _ } as t), ..._]) when Tile.arity(t) == 1 =>
    Some((id, Tile.token(t, 0)))
  | _ => None
  };

let token_to_left = (z: Zipper.t): option(string) =>
  anchor_to_left(z) |> Option.map(~f=snd);

/* The top type-directed suggestion at the caret, STRUCTURED: the
 * completed head token, the typed-prefix length, and any lookahead
 * tail delimiters (")" / "::" / ","). Presentation and acceptance
 * both run through the unified assist/ghost channel: DisplayFork
 * appends this as a witness insertion (T2), so the inline ghost,
 * chips, and Tab all read one stream — the selection-buffer
 * mechanism this replaced is gone. */
let suggestion =
    (~ci: option(Info.t), z: Zipper.t)
    : option((Token.t, int, list(TyDiSuggestion.tail_delim))) => {
  /* no suggestion over a non-empty selection */
  let* _ = Selection.is_empty(z.selection) ? Some() : None;
  let* tok_to_left = token_to_left(z);
  /* witness suggestions need no statics — ci is None on exactly the
     states they serve (completion consumed the prefix token) */
  let suggestions =
    switch (ci) {
    | Some(ci) => suggest(~prefix=tok_to_left, ci, z)
    | None => suggest_witnesses(z)
    };
  let suggestions =
    suggestions
    |> List.filter(~f=({ content, _ }: TyDiSuggestion.t) =>
         String.is_prefix(content, ~prefix=tok_to_left)
       );
  /* expectation-backed suggestions bypass the length gate: a 1-char
     prefix of a delimiter the syntax expects is high-signal */
  let expectation_backed =
    List.exists(
      ~f=
        ({ strategy, _ }: TyDiSuggestion.t) =>
          strategy == Any(FromMissingShards),
      suggestions,
    );
  /* Graphemes, not bytes: a single `é` or `日` must not clear a 2-char gate. */
  let* _ =
    Util.Unicode.length(tok_to_left) >= min_prefix_len || expectation_backed
      ? Some() : None;
  /* If any suggestion is an exact match for the current token, suppress
   * all suggestions. This check must scan the full list, not just the
   * top suggestion, because exact-match variables and keyword suggestions
   * come from different pipelines and may be ordered differently. */
  let has_exact_match =
    List.exists(
      ~f=
        ({ content, _ }: TyDiSuggestion.t) =>
          String.equal(content, tok_to_left),
      suggestions,
    );
  let* _ = has_exact_match ? None : Some();
  let* top_suggestion = suggestions |> List.hd;
  /* prefix-filtered and not exact ⇒ strictly longer than the prefix.
     A typed prefix reaching into the tail's flat text can't happen
     for current tails (token breaks at "(" "," "::"), but fall back
     to the flat form rather than promise a malformed head */
  let head = TyDiSuggestion.head_of(top_suggestion);
  let (head, tail) =
    String.length(tok_to_left) <= String.length(head)
      ? (head, top_suggestion.tail) : (top_suggestion.content, []);
  Some((head, String.length(tok_to_left), tail));
};
