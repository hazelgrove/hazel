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

/* If there is a monotile to the left of the caret, return it. We
 * currently only make suggestions in such situations */
let token_to_left = (z: Zipper.t): option(string) =>
  switch (
    z.caret,
    z.relatives.siblings |> fst |> List.rev,
    z.relatives.siblings |> snd,
  ) {
  | (Outer, [Tile(t), ..._], _) when Tile.arity(t) == 1 =>
    Some(Tile.token(t, 0))
  | _ => None
  };

/* A label or comma must bind here, without taking in a surrounding
   operator. A list absorbs commas, and a comma after a rule body can
   start a derivation judgment. Check both assembled and open forms. */
let tuple_position = (z: Zipper.t) => {
  let siblings =
    switch (Siblings.pop(Left, z.relatives.siblings)) {
    | Some((_, rest)) => Siblings.trim_secondary(rest)
    | None => z.relatives.siblings
    };
  switch (Siblings.shapes(siblings)) {
  | (Concave(left) as left_shape, Concave(right)) =>
    let label =
      Segment.label_fits_after(left_shape)
      && Precedence.compare(Precedence.lab, right) > 0;
    let comma =
      Precedence.compare(left, Precedence.comma) < 0
      && Precedence.compare(right, Precedence.comma) < 0
      && (
        switch (
          Siblings.neighbor(Left, siblings),
          Ancestors.parent(z.relatives.ancestors),
        ) {
        /* A left sibling is the immediate left boundary, so the enclosing
           parent cannot consume a comma here. */
        | (Some(Tile(t)), _) =>
          !Tile.has_label_of(t, ListLit)
          && !(Tile.is_case_rule(t) && Tile.has_end(Right, t))
        | (Some(Grout(_) | Secondary(_) | Projector(_)), _) => true
        | (None, None) => true
        /* At an empty left edge the enclosing form is the immediate boundary.
           A form consumes a comma only when its own child syntax uses commas
           as element separators rather than tuple punctuation (ListLit). */
        | (None, Some({ form: Compound(ListLit), _ })) => false
        | (None, Some(_)) => true
        }
      );
    (label, comma);
  | (Convex, Concave(_))
  | (Concave(_), Convex)
  | (Convex, Convex) => (false, false)
  };
};

/* `label=` for a tuple entry being typed where a label is expected: the
   label statics inferred for an unlabeled entry, or the labels of the
   product an expression or pattern is expected to be. A label that needs
   backticks cannot extend a bare prefix, so it is not offered, nor is one
   already typed in full: that entry may be a punned variable, and its `=`
   is written by hand. */
let suggest_entry_labels =
    (~typed: option(string), ~position, ci: Info.t): list(t) => {
  let labels = (ctx, ana, inferred_label) =>
    switch (inferred_label) {
    | Some(label) => [label]
    | None =>
      switch (LabeledTupleStaticsHelpers.labels_of_ana(ctx, ana)) {
      | None
      | Some([]) => []
      | Some(labels) =>
        switch (Lazy.force(position)) {
        | (false, _) => []
        | (true, true) => labels
        | (true, false) =>
          /* One known label can still belong to a product of several fields. */
          LabeledTupleStaticsHelpers.sole_labeled_field(ctx, ana)
          |> Option.value_map(~default=[], ~f=((_, label, _)) => [label])
        }
      }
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
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | InfoLabel(_)
  | Secondary(_) => []
  };
};

/* Before an arrow the apparent argument can be the binder of a type
   form. The parentheses must be immediately after the keyword. */
let type_binder_arrow = (z: Zipper.t) => {
  let right = snd(z.relatives.siblings);
  let arrow = {
    let next = Segment.next_content(~skip=Segment.skip_secondary, right);
    let* (i, p) = next(0);
    let* parens = Piece.is_tile(p);
    let* () =
      Tile.is_paren_shaped(parens) && Tile.is_complete(parens)
        ? Some() : None;
    let* (_, p) = next(i + 1);
    Piece.is_tile(p);
  };
  Option.filter(arrow, ~f=t => Tile.has_label_of(t, TypeArrow));
};

/* A label as it is completed. A type function or a constructor with a payload
 * comes with the parenthesis of its arguments, as in TyDiCtx.bound_types. */
let label_completion =
    (labels_to_apply: lazy_t(list(string)), label: string): string =>
  List.mem(Lazy.force(labels_to_apply), label, ~equal=String.equal)
    ? label ++ "(" : label;

/* ~prefix: the caller keeps only suggestions starting with it, so the
 * expensive ones that cannot are not computed. */
let suggest = (~info_map, ~prefix=?, ci: Info.t, z: Zipper.t): list(t) => {
  /* NOTE: Sorting ensures that if we have an exact match already,
   * we won't suggest extending it, but straight-up lexical sorting
   * may not be desirable in other ways, for example maybe we want
   * recency bias in ctx. Revisit this later. I'm sorting before
   * combination because we want missing-shard suggestions to show up first */
  switch (ci) {
  | InfoLabel({ dot_labels, labels_to_apply, _ })
      when !List.is_empty(Lazy.force(dot_labels)) =>
    List.map(
      ~f=
        label =>
          TyDiSuggestion.{
            content: label_completion(labels_to_apply, label),
            strategy: Exp(Common(FromCtx(Label(label) |> Typ.fresh))),
          },
      Lazy.force(dot_labels),
    )
  | InfoHyp(_)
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
    let is_ap_head = Indicated.is_ap_head(z);
    let position = lazy(tuple_position(z));
    let forms =
      TyDiForms.suggest_leading(ci)
      @ TyDiForms.suggest_operand(ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    let ctx_suggestions =
      TyDiCtx.suggest_variable(
        ~info_map,
        ~lookahead=true,
        ~prefix?,
        ~is_ap_head,
        ~allow_tuple=() => snd(Lazy.force(position)),
        ci,
      )
      |> List.sort(~compare=TyDiSuggestion.compare);
    let operators =
      TyDiForms.suggest_operator(ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    /* An expected label is the most specific signal there is */
    let entry_labels =
      suggest_entry_labels(~typed=token_to_left(z), ~position, ci)
      |> List.sort(~compare=TyDiSuggestion.compare);
    switch (ci) {
    | InfoTyp(_) when is_ap_head =>
      /* Prefer a callee that fits the written arguments. */
      let binders =
        switch (type_binder_arrow(z)) {
        | None => []
        | Some(arrow) =>
          /* The binder would replace the entire arrow. Its left operand
             always expects a type, even in a higher-kinded alias body. */
          let site =
            Statics.Map.lookup_typ(arrow.id, info_map)
            |> Option.value_map(~default=ci, ~f=info => Info.InfoTyp(info));
          List.filter(
            TyDiForms.suggest_leading(site),
            ~f=(s: TyDiSuggestion.t) => {
              let keyword = String.rstrip(s.content);
              Tile.is_prefix_arrow_label(
                fst(Form.Expansion.get(Typ, keyword)),
              );
            },
          )
          |> List.sort(~compare=TyDiSuggestion.compare);
        };
      suggest_witnesses(z) @ ctx_suggestions @ binders;
    | InfoExp(_)
    | InfoPat(_) =>
      if (has_unknown_expectation(ci)) {
        /* Unknown type: keywords first, then context, then operators */
        suggest_witnesses(z)
        @ entry_labels
        @ forms
        @ ctx_suggestions
        @ operators;
      } else {
        /* Known type: context variables first (type-directed), then forms */
        suggest_witnesses(z)
        @ entry_labels
        @ ctx_suggestions
        @ forms
        @ operators;
      }
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoMod(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | InfoLabel(_)
    | Secondary(_) =>
      suggest_witnesses(z)
      @ entry_labels
      @ ctx_suggestions
      @ forms
      @ operators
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
  /* A further projection, with a dot that is not part of the name. */
  | Some(InfoLabel({ cls: Typ(ModuleMember), _ }))
      when String.is_suffix(completion, ~suffix=".") =>
    None
  /* The name of a type, with a parenthesis that is not part of it */
  | Some(InfoLabel({ labels_to_apply, _ }))
      when
        List.exists(Lazy.force(labels_to_apply), ~f=label =>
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
      InfoHyp(_) |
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
    (~info_map, ~ci: option(Info.t), z: Zipper.t): option(Zipper.t) => {
  let* _ =
    switch (z.selection.mode) {
    /* Make sure not to populate the completion buffer if there is a non-empty
     * selection, otherwise it will get clobbered by the buffer */
    | Buffer(Unparsed | Parsed) => Some()
    | Normal when Selection.is_empty(z.selection) => Some()
    | Normal => None
    };
  let* tok_to_left = token_to_left(z);
  let starts_with_typed = ({ content, _ }: TyDiSuggestion.t) =>
    String.is_prefix(content, ~prefix=tok_to_left);
  /* Graphemes, not bytes: a single `é` or `日` must not clear a 2-char gate. */
  let long_enough = Util.Unicode.length(tok_to_left) >= min_prefix_len;
  /* A single letter is completed only to a delimiter the syntax expects (see
     expectation_backed below). Where none begins with it, as for the first
     letter of nearly every name, the other suggestions are not computed. */
  let* _ =
    long_enough || List.exists(suggest_witnesses(z), ~f=starts_with_typed)
      ? Some() : None;
  /* witness suggestions need no statics — ci is None on exactly the
     states they serve (completion consumed the prefix token) */
  let suggestions =
    switch (ci) {
    | Some(ci) => suggest(~info_map, ~prefix=tok_to_left, ci, z)
    | None => suggest_witnesses(z)
    };
  let suggestions = List.filter(suggestions, ~f=starts_with_typed);
  /* expectation-backed suggestions bypass the length gate: a 1-char
     prefix of a delimiter the syntax expects is high-signal */
  let expectation_backed =
    List.exists(
      ~f=
        ({ strategy, _ }: TyDiSuggestion.t) =>
          strategy == Any(FromMissingShards),
      suggestions,
    );
  let* _ = long_enough || expectation_backed ? Some() : None;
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
