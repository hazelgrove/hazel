open Haz3lcore;
open Poly;

/* delimiters deleted as the editor deletes them, and what completion makes of
   what is left, for the tests of completion */

/* a delimiter: its text, and the point after it */
type target = (Token.t, Util.Point.t);

let settings = Test_Editing.default_settings;

/* tokens in order, whitespace and grout aside, shards in place */
let rec tokens = (seg: Segment.t): list(string) =>
  List.concat_map(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Secondary(_)
    | Grout(_)
    | Projector(_) => []
    | Tile(t) =>
      let rec weave = (ls, chs) =>
        switch (ls, chs) {
        | ([], _) => []
        | ([l, ...ls], []) => [l, ...weave(ls, [])]
        | ([l, ...ls], [c, ...chs]) => [l, ...tokens(c)] @ weave(ls, chs)
        };
      weave(Tile.effective_label(t), t.children);
    }
  );

/* the delimiters of every form with more than one: all, or each form's last */
let targets = (~closers=false, seg: Segment.t): list(target) => {
  let measured = CachedSyntax.init(Zipper.unzip(seg)).measured;
  let rec of_segment = (seg: Segment.t) =>
    List.concat_map(seg, ~f=(p: Piece.t) =>
      switch (p) {
      | Tile(t) =>
        List.concat_map(~f=of_segment, t.children)
        @ (
          Tile.arity(t) <= 1
            ? []
            : Measured.find_shards(~msg="Deletions", t, measured)
              |> List.filter(~f=((i, _)) =>
                   !closers || i == Tile.arity(t) - 1
                 )
              |> List.map(~f=((i, m: Measured.measurement)) =>
                   (Tile.token(t, i), m.last)
                 )
        )
      | Grout(_)
      | Secondary(_)
      | Projector(_) => []
      }
    );
  of_segment(seg);
};

/* None: the editor refuses the action. [syntax]: of a program with the same
   layout as [z], if there is one */
let perform =
    (~root: Sort.t, ~syntax=?, z: Zipper.t, a: Action.t): option(Zipper.t) =>
  switch (
    Perform.go(
      ~settings,
      ~statics=CachedStatics.empty,
      ~syntax=
        switch (syntax) {
        | Some(syntax) => syntax
        | None => CachedSyntax.init(z)
        },
      ~root,
      a,
      {
        zipper: z,
        col_target: None,
      },
    )
  ) {
  | Ok(z) => Some(z)
  /* the caret is there already */
  | Error(Cant_move) => Some(z)
  | Error(_) => None
  };

/* the last [n] characters (all, if not given) of the delimiter that ends at a
   point, deleted key by key. Only finding the point takes the layout, which
   [syntax] has if given */
let delete =
    (~root, ~n=?, ~syntax=?, z: Zipper.t, (text, after): target)
    : option(Zipper.t) => {
  let syntax =
    switch (syntax) {
    | Some(syntax) => syntax
    | None => CachedSyntax.init(z)
    };
  let n = Option.value(n, ~default=Token.length(text));
  List.fold_left(
    [
      Action.Move(Point(after, None)),
      ...List.init(n, ~f=_ => Action.Destruct(Local(Left, ByChar))),
    ],
    ~init=Some(z),
    ~f=(z, a) =>
    Option.bind(z, ~f=perform(~root, ~syntax, _, a))
  );
};

/* the deletion left the original tokens less the deleted one (or its
   prefix): else the edit itself merged tokens, which no completion of
   the visible state can undo */
let evidence_intact =
    (~replacement: option(string), original, mutated, tok): bool => {
  let rec go = (pre, rest) =>
    switch (rest) {
    | [] => false
    | [x, ...tl] =>
      x == tok
      && List.rev_append(pre, Option.to_list(replacement) @ tl) == mutated
      || go([x, ...pre], tl)
    };
  go([], original);
};

type outcome = {
  restored: int,
  /* the edit merged tokens: no miss of completion's */
  destroyed: int,
  total: int,
};
let show = (o: outcome) =>
  Stdlib.Printf.sprintf("%d/%d/%d", o.restored, o.destroyed, o.total);

/* each delimiter deleted (whole, or with ~prefix_only its last character) and
   the rest completed at the root: how often that gives the program back. What
   was missed is printed */
let sweep =
    (~root: Sort.t, ~prefix_only=false, name: string, seg: Segment.t): outcome => {
  let original = tokens(seg);
  let z = Zipper.unzip(seg);
  let syntax = CachedSyntax.init(z);
  targets(seg)
  |> List.filter(~f=((tok, _)) => !prefix_only || Token.length(tok) > 1)
  |> List.fold_left(
       ~init={
         restored: 0,
         destroyed: 0,
         total: 0,
       },
       ~f=(o, (tok, pt: Util.Point.t) as target) => {
         let missed = (why, tokens) =>
           Stdlib.Printf.printf(
             "[%s%s] %s %s at %d:%d %s\n",
             name,
             prefix_only ? ", prefix" : "",
             why,
             tok,
             pt.row,
             pt.col,
             String.concat(~sep=" ", tokens),
           );
         let o = {
           ...o,
           total: o.total + 1,
         };
         let n = prefix_only ? Some(1) : None;
         switch (delete(~root, ~n?, ~syntax, z, target)) {
         | None =>
           missed("INAPPLICABLE", []);
           o;
         | Some(z) =>
           let left = MakeTerm.semantic_source(z);
           let replacement =
             prefix_only ? Some(String.drop_suffix(tok, 1)) : None;
           let got =
             tokens(
               CanonicalCompletion.complete_items(~sort=root, left).
                 completed_seg,
             );
           if (!evidence_intact(~replacement, original, tokens(left), tok)) {
             missed("DESTROYED", tokens(left));
             {
               ...o,
               destroyed: o.destroyed + 1,
             };
           } else if (got == original) {
             {
               ...o,
               restored: o.restored + 1,
             };
           } else {
             missed("MISS", got);
             o;
           };
         };
       },
     );
};
