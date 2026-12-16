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
    | Rule => Tile.is_complete(t)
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
        | Secondary(_)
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

let snapshot = (seg: Segment.t): Id.Map.t(key) => first_tokens(seg);

/* Each linebreak's line's indentation paired with the previous line's
   (0 for the first line). */
let previous_indents = (seg: Segment.t): Id.Map.t(int) =>
  LocalReformat.collect_lb_indents(seg)
  |> List.fold_left(
       ~f=((prev, acc), (id, n)) => (n, [(id, prev), ...acc]),
       ~init=(0, []),
     )
  |> snd
  |> Id.Map.of_alist_reduce(~f=(a, _) => a);

let go =
    (
      ~before: Id.Map.t(key),
      ~full: Segment.t,
      ~levels: Lazy.t(Id.Map.t(int)),
      z: Zipper.t,
    )
    : Zipper.t => {
  let changed =
    first_tokens(full)
    |> Id.Map.filteri(~f=(~key as lb, ~data as k) =>
         switch (k, Id.Map.find(before, lb)) {
         | (Some(_), was) => !Poly.equal(was, Some(k))
         | (None, Some(Some(_))) => true
         | (None, Some(None) | None) => false
         }
       );
  if (Id.Map.is_empty(changed)) {
    z;
  } else {
    /* A line that lost its delimiter sits where that delimiter put it,
       and Indentation.re reads its layout (a flush line under an open
       tile is a sibling of it). Start it from the previous line's
       indentation, as Enter would have, before reading its level. */
    let lost_keys = Id.Map.filter(changed, ~f=Option.is_none);
    let (z, levels) =
      if (Id.Map.is_empty(lost_keys)) {
        (z, Lazy.force(levels));
      } else {
        let prev = previous_indents(full);
        let lost =
          Id.Map.filter_mapi(lost_keys, ~f=(~key as lb, ~data as _) =>
            Id.Map.find(prev, lb)
          );
        if (Id.Map.is_empty(lost)) {
          (z, Lazy.force(levels));
        } else {
          let z =
            ZipperBase.MapSegment.go(LocalReformat.set_lb_indents(lost), z);
          (z, Indentation.level_map(Zipper.unselect_and_zip(z)));
        };
      };
    let targets =
      Id.Map.filter_mapi(changed, ~f=(~key as lb, ~data as _) =>
        Id.Map.find(levels, lb)
      );
    ZipperBase.MapSegment.go(LocalReformat.set_lb_indents(targets), z)
    |> LocalReformat.follow_comments_seg(~before_seg=full);
  };
};
