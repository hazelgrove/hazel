open Util.OptUtil.Syntax;
open TyDiSuggestion;
open Language;
open Poly;

/* Minimum number of characters required before showing completions.
 * Adjust this value to control when suggestions first appear. */
let min_prefix_len = 2;

/* Graphemes, not bytes: a single `é` or `日` must not clear a 2-char gate. */
let is_long_enough = (prefix: string): bool =>
  Util.Unicode.length(prefix) >= min_prefix_len;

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

/* If there is a monotile to the left of the caret, return it. We
 * currently only make suggestions in such situations */
let token_to_left = (z: Zipper.t): option(string) =>
  switch (z.caret, List.last(fst(z.relatives.siblings))) {
  | (Outer, Some(Tile(t))) when Tile.arity(t) == 1 =>
    Some(Tile.token(t, 0))
  | (Outer, Some(Tile(_) | Grout(_) | Secondary(_) | Projector(_)) | None)
  | (Inner(_), _) => None
  };

/* `label=` for a tuple entry being typed where a label is expected: the
   label statics inferred for an unlabeled entry, or the labels of the
   product an expression or pattern is expected to be. A label that needs
   backticks cannot extend a bare prefix, so it is not offered, nor is one
   already typed in full: that entry may be a punned variable, and its `=`
   is written by hand. */
let suggest_entry_labels = (~typed: option(string), ci: Info.t): list(t) => {
  let labels = (ctx, ana, inferred_label) =>
    switch (inferred_label) {
    | Some(label) => [label]
    | None =>
      LabeledTupleStaticsHelpers.labels_of_ana(ctx, ana)
      |> Option.value(~default=[])
    };
  let entries = (labels, strategy) =>
    labels
    |> List.filter(~f=label =>
         String.equal(Token.quote_label_when_necessary(label), label)
         && !Option.equal(String.equal, typed, Some(label))
       )
    |> List.map(~f=label =>
         {
           content: label ++ "=",
           strategy,
         }
       );
  switch (ci) {
  | InfoExp({ ctx, ana, inferred_label, _ }) =>
    entries(labels(ctx, ana, inferred_label), Exp(Common(NewForm(ana))))
  | InfoPat({ ctx, ana, inferred_label, _ }) =>
    entries(labels(ctx, ana, inferred_label), Pat(Common(NewForm(ana))))
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };
};

/* A label as it is completed. The name of a type function that has to be applied
 * comes with the parenthesis of its arguments, as in TyDiCtx.bound_types. */
let label_completion = (labels_to_apply: list(string), label: string): string =>
  List.mem(labels_to_apply, label, ~equal=String.equal)
    ? label ++ "(" : label;

/* Label positions only offer dot-projected labels (never witnesses, forms,
 * variables, or operators). Returns Some(suggestions) at label positions,
 * None elsewhere. */
let label_suggestions = (ci: Info.t): option(list(t)) =>
  switch (ci) {
  | InfoLabel({ dot_labels, labels_to_apply, _ })
      when !List.is_empty(dot_labels) =>
    Some(
      List.map(
        ~f=
          label =>
            TyDiSuggestion.{
              content: label_completion(labels_to_apply, label),
              strategy: Exp(Common(FromCtx(Label(label) |> Typ.fresh))),
            },
        dot_labels,
      ),
    )
  | InfoLabel(_)
  | InfoExp({ cls: Exp(LabelLit), _ })
  | InfoPat({ cls: Pat(LabelLit), _ })
  | InfoTyp({ cls: Typ(Label), _ }) => Some([])
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => None
  };

let suggest_general =
    (~prefix: string, ~witnesses: list(t), ci: Info.t, z: Zipper.t): list(t) => {
  /* NOTE: Sorting ensures that if we have an exact match already,
   * we won't suggest extending it, but straight-up lexical sorting
   * may not be desirable in other ways, for example maybe we want
   * recency bias in ctx. Revisit this later. I'm sorting before
   * combination because we want missing-shard suggestions to show up first */
  /* When the expected type is unknown (e.g., no type annotation),
   * prioritize keywords/forms over context variables. This prevents
   * e.g. 'f' completing to 'false' when the user likely wants 'fun'. */
  let forms =
    TyDiForms.suggest_leading(ci)
    @ TyDiForms.suggest_operand(ci)
    |> List.sort(~compare=TyDiSuggestion.compare);
  let ctx_suggestions =
    TyDiCtx.suggest_variable(~prefix, ci)
    @ TyDiCtx.suggest_lookahead_variable(~prefix, ci)
    |> List.sort(~compare=TyDiSuggestion.compare);
  let operators =
    TyDiForms.suggest_operator(ci)
    |> List.sort(~compare=TyDiSuggestion.compare);
  /* An expected label is the most specific signal there is */
  let entry_labels =
    suggest_entry_labels(~typed=token_to_left(z), ci)
    |> List.sort(~compare=TyDiSuggestion.compare);
  if (has_unknown_expectation(ci)) {
    /* Unknown type: keywords first, then context, then operators */
    witnesses @ entry_labels @ forms @ ctx_suggestions @ operators;
  } else {
    /* Known type: context variables first (type-directed), then forms */
    witnesses @ entry_labels @ ctx_suggestions @ forms @ operators;
  };
};

/* The selection buffer used by TyDi is currently unstructured; it simply
 * holds an unparsed string, which is parsed via the same mechanism as
 * Paste only when a suggestion is accepted. */
let mk_unparsed_buffer = (t: Token.t): Segment.t => {
  [
    Secondary({
      id: Id.mk(),
      content: Comment(t),
    }),
  ];
};

/* If 'current' is a proper prefix of 'candidate', return the
 * suffix such that current ++ suffix == candidate */
let suffix_of = (candidate: Token.t, current: Token.t): option(Token.t) => {
  let candidate_suffix =
    String.sub(
      candidate,
      ~pos=String.length(current),
      ~len=String.length(candidate) - String.length(current),
    );
  String.equal(candidate_suffix, "") ? None : Some(candidate_suffix);
};

/* Completing a label that needs backticks, e.g. `a b` from the typed `a`,
   cannot extend the typed token: the whole quoted label replaces it */
let quoted_label_completion =
    (~ci: option(Info.t), z: Zipper.t, completion: Token.t): option(Token.t) => {
  let* tok_to_left = token_to_left(z);
  switch (ci) {
  /* The name of a type, with a parenthesis that is not part of it */
  | Some(InfoLabel({ labels_to_apply, _ }))
      when
        List.exists(labels_to_apply, ~f=label =>
          String.equal(
            label_completion(labels_to_apply, label),
            tok_to_left ++ completion,
          )
        ) =>
    None
  | Some(InfoLabel(_)) =>
    let label = tok_to_left ++ completion;
    let quoted = Token.quote_label_when_necessary(label);
    String.equal(quoted, label) ? None : Some(quoted);
  | Some(
      InfoExp(_) | InfoPat(_) | InfoTyp(_) | InfoTPat(_) | InfoMod(_) |
      InfoSig(_) |
      InfoMPat(_) |
      InfoDrv(_) |
      Secondary(_),
    )
  | None => None
  };
};

/* Returns the text content of the suggestion buffer */
let get_unparsed_buffer = (z: Zipper.t): option(Token.t) =>
  switch (z.selection.mode, z.selection.content) {
  | (Buffer(Unparsed), [Secondary({ content: Comment(completion), _ })]) =>
    Some(completion)
  | _ => None
  };

/* Caret/selection precondition for TyDi suggestions: requires an empty
 * normal selection or an existing unparsed TyDi buffer (so a user
 * selection or parsed LLM buffer is never clobbered), and a monotile
 * token immediately to the left of the caret. */
let token_for_buffer = (z: Zipper.t): option(string) =>
  switch (z.selection.mode) {
  | Buffer(Unparsed) => token_to_left(z)
  | Normal when Selection.is_empty(z.selection) => token_to_left(z)
  | Normal
  | Buffer(Parsed) => None
  };

let suggestions = (~ci: option(Info.t), z: Zipper.t): list(t) =>
  switch (token_for_buffer(z)) {
  | None => []
  | Some(prefix) =>
    let matching_prefix =
      List.filter(~f=({ content, _ }: TyDiSuggestion.t) =>
        String.is_prefix(content, ~prefix)
      );
    switch (Option.bind(ci, ~f=label_suggestions)) {
    | Some(labels) => is_long_enough(prefix) ? matching_prefix(labels) : []
    | None =>
      /* Witness suggestions (FromMissingShards) are expectation-backed and
       * bypass min_prefix_len. Decide the length rule before scanning the
       * typing context on 1-char tokens. */
      let witnesses = matching_prefix(suggest_witnesses(z));
      switch (ci) {
      /* witness suggestions need no statics — ci is None on exactly the
         states they serve (completion consumed the prefix token) */
      | None => witnesses
      | Some(ci) =>
        is_long_enough(prefix) || !List.is_empty(witnesses)
          ? matching_prefix(suggest_general(~prefix, ~witnesses, ci, z)) : []
      };
    };
  };

/* Populates the suggestion buffer with a type-directed suggestion */
let set_buffer = (~ci: option(Info.t), z: Zipper.t): option(Zipper.t) => {
  let* tok_to_left = token_for_buffer(z);
  let suggestions = suggestions(~ci, z);
  let* top_suggestion = suggestions |> List.hd;
  /* If any suggestion is an exact match for the current token, suppress
   * all suggestions. This check must scan the full list, not just the
   * top suggestion, because exact-match variables and keyword suggestions
   * come from different pipelines and may be ordered differently.
   * Not where the syntax expects a longer delimiter, though: there the `=`
   * of `case 1 | x =` is the start of `=>`, whatever else it could be. */
  let is_expected_delimiter =
    switch (top_suggestion.strategy) {
    | Any(FromMissingShards) => true
    | Exp(_)
    | Pat(_)
    | Typ(_) => false
    };
  let has_exact_match =
    List.exists(
      ~f=
        ({ content, _ }: TyDiSuggestion.t) =>
          String.equal(content, tok_to_left),
      suggestions,
    );
  let* _ = has_exact_match && !is_expected_delimiter ? None : Some();
  let* suggestion_suffix = suffix_of(top_suggestion.content, tok_to_left);
  let content = mk_unparsed_buffer(suggestion_suffix);
  let z = Zipper.set_buffer(z, ~content, ~mode=Unparsed);
  Some(z);
};
