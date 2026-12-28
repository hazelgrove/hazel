open Util.OptUtil.Syntax;
open TyDiSuggestion;
open Language;
open Poly;

/* Minimum number of characters required before showing completions.
 * Adjust this value to control when suggestions first appear. */
let min_prefix_len = 2;

/* Only a delimiter of a compound form can be missing. The prefix
   supplied by the caller must be able to start one, including a leading
   delimiter. Without pruning, ask completion on every token. */
let can_start_delimiter = {
  let prefixes =
    Form.forms
    |> List.concat_map(~f=((_, form: Form.def)) =>
         List.length(form.label) > 1 ? form.label : []
       )
    |> Token.sort_uniq
    |> List.concat_map(~f=Token.prefixes);
  let known = Hash_set.of_list((module String), ["", ...prefixes]);
  tok => Hash_set.mem(known, tok);
};

/* The token immediately before an outer caret, if it stands alone. */
let tile_to_left = (z: Zipper.t) =>
  switch (z.caret, Siblings.neighbor(Left, z.relatives.siblings)) {
  | (Outer, Some(Tile(t))) when Tile.arity(t) == 1 => Some(t)
  | _ => None
  };

let token_to_left = z =>
  Option.map(tile_to_left(z), ~f=t => Tile.token(t, 0));

/* Delimiter suggestions come from the completion engine: a witness
   insertion anchored at the token left of the caret is the engine
   recognizing that token, so ghost and quiver share one recognition
   source. Syntax-derived; needs no statics. [seg]: [z]'s zip, when the
   caller has the frame's (CompletionQuery.engine_seg). */
let suggest_witnesses =
    (~root: Sort.t, ~seg: option(Segment.t)=?, ~prefix=?, z: Zipper.t)
    : list(t) =>
  switch (tile_to_left(z)) {
  | Some({ id, _ } as t) when Option.for_all(prefix, ~f=can_start_delimiter) =>
    let tok = Tile.token(t, 0);
    let seg = Zipper.completion_source(~seg?, z);
    let result = CanonicalCompletion.for_editor(~root, seg);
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
  /* Whether nothing is known: any type but ? says something. */
  | _ => false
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

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest =
    (~root: Sort.t, ~seg=?, ~prefix=?, ci: Info.t, z: Zipper.t): list(t) => {
  /* NOTE: Sorting ensures that if we have an exact match already,
   * we won't suggest extending it, but straight-up lexical sorting
   * may not be desirable in other ways, for example maybe we want
   * recency bias in ctx. Revisit this later. I'm sorting before
   * combination because we want missing-shard suggestions to show up first */
  switch (ci) {
  | InfoLabel({ dot_labels, labels_to_apply, _ })
      when !List.is_empty(dot_labels) =>
    List.map(
      ~f=
        label =>
          TyDiSuggestion.{
            content: label_completion(labels_to_apply, label),
            strategy: Exp(Common(FromCtx(Label(label) |> Typ.fresh))),
          },
      dot_labels,
    )
  | InfoLabel(_)
  | InfoExp({ cls: Exp(LabelLit), _ })
  | InfoPat({ cls: Pat(LabelLit), _ })
  | InfoTyp({ cls: Typ(Label), _ }) => []
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) =>
    /* When the expected type is unknown (e.g., no type annotation),
     * prioritize keywords/forms over context variables. This prevents
     * e.g. 'f' completing to 'false' when the user likely wants 'fun'. */
    let forms =
      TyDiForms.suggest_leading(~prefix?, ci)
      @ TyDiForms.suggest_operand(~prefix?, ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    let ctx_suggestions =
      TyDiCtx.suggest(~prefix?, ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    let operators =
      TyDiForms.suggest_operator(~prefix?, ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    /* An expected label is the most specific signal there is */
    let entry_labels =
      suggest_entry_labels(~typed=token_to_left(z), ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    if (has_unknown_expectation(ci)) {
      /* Unknown type: keywords first, then context, then operators */
      suggest_witnesses(~root, ~seg?, ~prefix?, z)
      @ entry_labels
      @ forms
      @ ctx_suggestions
      @ operators;
    } else {
      /* Known type: context variables first (type-directed), then forms */
      suggest_witnesses(~root, ~seg?, ~prefix?, z)
      @ entry_labels
      @ ctx_suggestions
      @ forms
      @ operators;
    };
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

/* Populates the suggestion buffer with a type-directed suggestion */
let set_buffer =
    (~root: Sort.t, ~seg=?, ~ci: option(Info.t), z: Zipper.t)
    : option(Zipper.t) => {
  let* _ =
    switch (z.selection.mode) {
    /* Make sure not to populate the completion buffer if there is a non-empty
     * selection, otherwise it will get clobbered by the buffer */
    | Buffer(Unparsed | Parsed) => Some()
    | Normal when Selection.is_empty(z.selection) => Some()
    | Normal => None
    };
  let* tok_to_left = token_to_left(z);
  /* witness suggestions need no statics — ci is None on exactly the
     states they serve (completion consumed the prefix token) */
  let suggestions =
    switch (ci) {
    | Some(ci) => suggest(~root, ~seg?, ~prefix=tok_to_left, ci, z)
    | None => suggest_witnesses(~root, ~seg?, ~prefix=tok_to_left, z)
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
  let* suggestion_suffix = suffix_of(top_suggestion.content, tok_to_left);
  let content = mk_unparsed_buffer(suggestion_suffix);
  let z = Zipper.set_buffer(z, ~content, ~mode=Unparsed);
  Some(z);
};
