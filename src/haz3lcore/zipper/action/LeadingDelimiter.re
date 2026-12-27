/* A typed leading delimiter dedents its line.
 *
 * Indentation.re keeps a line inside the block it is typed in until a
 * delimiter is actually typed (pending delimiters come last), so Enter
 * puts the caret at the block's level. When typing then makes the first
 * token of a line a delimiter of an enclosing tile (`in`, `end`, `then`,
 * `else`, a closing paren or bracket, a case rule's `|` once its `=>` is
 * typed, a tuple or list's `,`), that line moves to the level
 * Indentation.re gives it: the enclosing tile's level (for `,`, its
 * elements' level). Lines typed after it follow from there.
 *
 * Only lines whose leading delimiter changes with this edit move, so a
 * line the user has re-indented by hand is not moved back on the next
 * keystroke. That includes a delimiter going away: typing `input` at the
 * start of a line makes `in` a delimiter for one keystroke, and the
 * line returns to the block's level when it becomes `inp`. Not gated by
 * auto_reindent: it is the other half of the Enter rule, which is not
 * gated either. */

/* The first token of a line, when it is a delimiter of a tile that
   started before it: (tile id, shard index). */
type key = option((Id.t, int));

let is_first_shard_delimiter = (t: Tile.t): bool =>
  switch (t.form) {
  | Tok(_)
  | TokInfix(_) => false
  | Compound(fam) =>
    switch (fam) {
    /* a comma separates the elements of the enclosing tuple or list */
    | Comma => true
    /* a rule's `|` is its first shard; it counts once `=>` makes the
       rule (a bare `|` may yet become `|>`) */
    | Rule => Indentation.is_rule_delimiter(t)
    /* operators, openers, and `;` (CellJoin) do not dedent as a first
       shard; later shards of multi-shard forms are handled above */
    | TypeArrow
    | CellJoin
    | Plus
    | Minus
    | Times
    | Power
    | FPower
    | Divide
    | Equals
    | StringConcat
    | Lt
    | Gt
    | NotEquals
    | Gte
    | Lte
    | FPlus
    | FMinus
    | FTimes
    | FDivide
    | FEquals
    | FLt
    | FGt
    | FNotEquals
    | FGte
    | FLte
    | LogicalAnd
    | LogicalOrLegacy
    | LogicalOr
    | ListConcat
    | Cons
    | TypeAsc
    | TupleLabeled
    | Dot
    | TupleExtension
    | Not
    | SumSingle
    | UnaryMinus
    | ListLit
    | Parens
    | ApEmpty
    | Ap
    | ApExpTyp
    | Case
    | Test
    | ProofOf
    | ProofObject
    | HintedTest
    | Fun
    | Fix
    | TypFun
    | Poly
    | Forall
    | Rec
    | Pipeline
    | FilterHide
    | FilterEval
    | FilterPause
    | FilterDebug
    | Use
    | OfProp
    | OfCtx
    | OfJdmt
    | OfAlfaExp
    | OfAlfaTyp
    | OfAlfaPat
    | OfAlfaTPat
    | Subst
    | Glb
    | Val
    | Eval
    | Entail
    | UnaryEntail
    | Consistent
    | MatchedArrow
    | MatchedProd
    | MatchedSum
    | Valid
    | Syn
    | And
    | Impl
    | If
    | Let
    | Theorem
    | TypeAlias
    | ModBody
    | ModLet
    | ModType
    | ModuleExp
    | ModuleMod
    | TypAbs
    | SigModule
    | SigLet => false
    }
  };

let is_delimiter = (t: Tile.t, shard: int): bool =>
  switch (t.shards) {
  | [] => false
  | [first, ..._] when shard != first => true
  | [_, ..._] => is_first_shard_delimiter(t)
  };

/* Each linebreak's line's first token (textual order through tiles:
   shard 0, child 0, shard 1, ...). Grout is not typed, so it is
   skipped; blank lines and lines starting with anything else map to
   None. */
let first_tokens = (seg: Segment.t): Id.Map.t(key) => {
  let map = ref(Id.Map.empty);
  let open_lb = ref(None);
  let see = (k: key) =>
    switch (open_lb^) {
    | Some(id) =>
      map := Id.Map.set(map^, ~key=id, ~data=k);
      open_lb := None;
    | None => ()
    };
  let rec walk = (seg: Segment.t) =>
    List.iter(
      seg,
      ~f=
        fun
        | Piece.Secondary(w) when Secondary.is_linebreak(w) => {
            see(None);
            open_lb := Some(w.id);
          }
        | Secondary(w) when Secondary.is_space(w) => ()
        | Grout(_) => ()
        /* Comments, non-space/non-linebreak whitespace, and projectors
           are never tile delimiters, so any variant here ends the line's
           first-token search with None. */
        | Secondary({ content: Comment(_) | Whitespace(_), _ })
        | Projector(_) => see(None)
        | Tile(t) =>
          List.iteri(
            t.shards,
            ~f=(i, shard) => {
              see(is_delimiter(t, shard) ? Some((t.id, shard)) : None);
              switch (List.nth(t.children, i)) {
              | Some(child) => walk(child)
              | None => ()
              };
            },
          ),
    );
  walk(seg);
  see(None);
  map^;
};

/* Normal typing inside a token cannot change a leading delimiter.
   Inspect both sides of the edit: an opener or a completed rule can
   change a delimiter on a distant line. Skip whitespace and grout so
   deleting whitespace after a leading delimiter (merging `in ¦x` or
   `in\n¦x` into `inx`) still sees the delimiter. At a child boundary
   the neighboring shard is in the parent, outside the siblings. */
let touches_delimiter = (z: Zipper.t) => {
  let rec last_non_ws = (found: option(Piece.t), xs: Segment.t) =>
    switch (xs) {
    | [] => found
    | [Piece.Secondary({ content: Whitespace(_), _ }) | Grout(_), ...rest] =>
      last_non_ws(found, rest)
    | [
        (Tile(_) | Secondary({ content: Comment(_), _ }) | Projector(_)) as p,
        ...rest,
      ] =>
      last_non_ws(Some(p), rest)
    };
  let rec first_non_ws = (xs: Segment.t) =>
    switch (xs) {
    | [] => None
    | [Piece.Secondary({ content: Whitespace(_), _ }) | Grout(_), ...rest] =>
      first_non_ws(rest)
    | [
        (Tile(_) | Secondary({ content: Comment(_), _ }) | Projector(_)) as p,
        ..._,
      ] =>
      Some(p)
    };
  let candidate = (p: option(Piece.t)) =>
    switch (p) {
    | Some(Tile(t)) => Tile.is_multidelimiter(t) || Tile.is_comma(t)
    | Some(Grout(_) | Secondary(_) | Projector(_)) => false
    | None => !List.is_empty(z.relatives.ancestors)
    };
  let (l, r) = z.relatives.siblings;
  !Selection.is_empty(z.selection)
  || candidate(last_non_ws(None, l))
  || candidate(first_non_ws(r));
};

/* Undo a clamped shift only if the same comment is moving back and
   its contents have not been edited in the meantime. Keep clamped
   entries for comments that did not move on this edit, so an unrelated
   delimiter edit elsewhere does not drop them. */
let follow_comments = (~before_seg, z: Zipper.t) => {
  let clamped = ref(z.clamped_comments);
  let shift = (id, delta, text) => {
    let move = Token.shift_continuation_rows;
    let rest =
      List.filter(clamped^, ~f=((other, _, _)) => !Id.equal(id, other));
    if (delta < 0) {
      let shifted = move(delta, text);
      clamped :=
        String.equal(move(- delta, shifted), text)
          ? rest : [(id, delta, text), ...rest];
      shifted;
    } else {
      let prev =
        List.find(clamped^, ~f=((other, _, _)) => Id.equal(id, other));
      clamped := rest;
      switch (prev) {
      | Some((_, d, original))
          when d == - delta && String.equal(move(d, original), text) => original
      | Some(_)
      | None => move(delta, text)
      };
    };
  };
  let z = LocalReformat.follow_comments_seg(~shift, ~before_seg, z);
  {
    ...z,
    clamped_comments: clamped^,
  };
};

type edit =
  | Typing
  | Deletion
  | Paste
  | Completion;

/* Share one level map with the optional completion reformat. Only the
   region trigger owns new lines in a paste; its first line often starts
   at a linebreak already in the buffer. Deletion can reopen a tile but
   merely exposing an existing delimiter should not move it. */
let after_edit =
    (~enabled: bool, ~edit: edit, ~before: Zipper.t, z: Zipper.t): Zipper.t => {
  let check_leading =
    switch (edit) {
    | Completion
    | Paste => true
    | Typing => touches_delimiter(before) || touches_delimiter(z)
    | Deletion => touches_delimiter(before)
    };
  if (!enabled && !check_leading) {
    z;
  } else {
    let before = Zipper.unselect_and_zip(before);
    let full = Zipper.unselect_and_zip(z);
    let changed =
      if (!check_leading) {
        Id.Map.empty;
      } else {
        let old = first_tokens(before);
        first_tokens(full)
        |> Id.Map.filteri(~f=(~key as lb, ~data as k) =>
             switch (edit, k, Id.Map.find(old, lb)) {
             | (Deletion, Some(_), Some(_) | None)
             | (Paste, Some(_), None) => false
             | (Typing | Paste | Completion, Some(_), was) =>
               !Poly.equal(was, Some(k))
             | (Typing | Deletion | Paste | Completion, None, Some(Some(_))) =>
               true
             | (
                 Typing | Deletion | Paste | Completion,
                 None,
                 Some(None) | None,
               ) =>
               false
             }
           );
      };
    /* A lost delimiter left its line at the enclosing level. That
       temporary indentation cannot be evidence of a sibling partition,
       even when the previous line was the opener itself. */
    let lost = Id.Map.filter(changed, ~f=Option.is_none);
    let levels =
      lazy(Indentation.level_map(~ignore_indent=Id.Map.mem(lost), full));
    let updated =
      LocalReformat.go_with_seg(
        ~before=LocalReformat.snapshot_seg(~enabled, before),
        ~full,
        ~levels,
        z,
      );
    if (Id.Map.is_empty(changed)) {
      phys_equal(updated, z)
        ? z : LocalReformat.follow_comments_seg(~before_seg=full, updated);
    } else {
      let targets =
        Id.Map.filter_mapi(changed, ~f=(~key as lb, ~data as _) =>
          Id.Map.find(Lazy.force(levels), lb)
        );
      ZipperBase.MapSegment.go(
        LocalReformat.set_lb_indents(targets),
        updated,
      )
      |> follow_comments(~before_seg=full);
    };
  };
};
