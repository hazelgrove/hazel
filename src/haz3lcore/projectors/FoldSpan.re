/* Folding a selection: any run of neighbouring pieces, grown to whole pieces where it cuts one. */

open Util;
open Poly;

let unfold_all = (seg: Segment.t): (Segment.t, list((Id.t, Id.t))) => {
  let folds = ref([]);
  let rec open_all = (seg: Segment.t): Segment.t =>
    List.concat_map(seg, ~f=p =>
      switch (p) {
      | Piece.Projector({ kind: Fold, _ } as pr) =>
        let inner = Piece.unparenthesize(pr.syntax);
        Option.iter(Segment.root_id_opt(inner), ~f=term =>
          folds := [(pr.id, term), ...folds^]
        );
        open_all(inner);
      | Tile(t) => [
          Piece.Tile({
            ...t,
            children: List.map(t.children, ~f=open_all),
          }),
        ]
      | Projector(_)
      | Grout(_)
      | Secondary(_) => [p]
      }
    );
  let seg = open_all(seg);
  (seg, folds^);
};

let fold_region = (~sort: Sort.t, seg: Segment.t): option(Piece.t) =>
  ProjectorInit.init(
    Fold,
    Segment.parenthesize(~sort, fst(unfold_all(seg))),
    Language.Grammar.Any(),
  );

let sort_of = (~default=Sort.Exp, seg: Segment.t): Sort.t =>
  switch (FoldRegion.written(seg)) {
  | [Tile(t), ..._] => Tile.is_case_rule(t) ? Rul : Tile.mold(t).out
  | [_, Tile(t), ..._] when !Tile.is_case_rule(t) => Tile.mold(t).out
  | _ => default == Sort.Rul ? Exp : default
  };

type span = {
  before: Segment.t,
  run: Segment.t,
  after: Segment.t,
  sort: Sort.t,
};

let rec covering =
        (~sort: Sort.t, ~ids: Id.Set.t, seg: Segment.t)
        : option((span, Segment.t => Segment.t)) => {
  let own = p => Id.Set.mem(ids, Piece.id(p));
  let touched = (p: Piece.t) =>
    !Piece.is_secondary(p)
    && List.exists(Segment.ids([p]), ~f=Id.Set.mem(ids));
  let (before, rest) = List.split_while(seg, ~f=p => !touched(p));
  let after = List.rev(rest) |> List.take_while(~f=p => !touched(p));
  let run = List.take(rest, List.length(rest) - List.length(after));
  let after = List.rev(after);
  let here = () =>
    Some((
      {
        before,
        run,
        after,
        sort: sort_of(~default=sort, run),
      },
      Fn.id,
    ));
  switch (run) {
  | [] => None
  | [Tile(t) as p] when !own(p) =>
    let hit = child => List.exists(Segment.ids(child), ~f=Id.Set.mem(ids));
    switch (List.count(t.children, ~f=hit)) {
    | 1 =>
      let sorts = List.map(Tile.sorted_children(t), ~f=fst);
      List.zip_exn(sorts, t.children)
      |> List.find_mapi(~f=(i, (sort, child)) =>
           hit(child)
             ? covering(~sort, ~ids, child)
               |> Option.map(~f=((span, rebuild)) =>
                    (
                      span,
                      (
                        child =>
                          before
                          @ [
                            Piece.Tile({
                              ...t,
                              children:
                                List.mapi(t.children, ~f=(j, c) =>
                                  i == j ? rebuild(child) : c
                                ),
                            }),
                            ...after,
                          ]
                      ),
                    )
                  )
             : None
         );
    | _ => here()
    };
  | _ => here()
  };
};

type folded = {
  zipper: Zipper.t,
  fold: Id.t,
  moved: list((Id.t, Id.t)),
};

let fold_selection = (z: Zipper.t): option(folded) => {
  open OptUtil.Syntax;
  let ids =
    FoldRegion.written(z.selection.content)
    |> List.map(~f=Piece.id)
    |> Id.Set.of_list;
  let* ({ before, run, after, sort }, rebuild) =
    covering(~sort=Exp, ~ids, Zipper.unselect_and_zip(z));
  switch (run, FoldRegion.written(z.selection.content)) {
  | ([Projector(_)], _) => None
  | _ when !Segment.deep_tile_complete(run) => None
  | ([_], [Tile(t)])
      when Tile.is_complete(t) && Tile.shapes(t) == (Convex, Convex) =>
    None
  | _ =>
    let* folded = fold_region(~sort, run);
    let fold = Piece.id(folded);
    let seg = before @ [folded] @ after;
    let (bare, opened) = unfold_all(run);
    let whole =
      !Id.Set.mem(FoldRegion.not_terms(~sort, seg), fold)
        ? Segment.root_id_opt(bare)
          |> Option.map(~f=term => (term, fold))
          |> Option.to_list
        : [];
    let zipper = {
      ...Zipper.unzip(rebuild(seg)),
      refractors: z.refractors,
    };
    let side = List.is_empty(whole) ? Direction.Left : z.selection.focus;
    let+ zipper = Move.jump_to_side_of_id(side, zipper, fold);
    {
      zipper,
      fold,
      moved: opened @ whole,
    };
  };
};
