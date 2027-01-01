/* Merging neighbouring folds: definitions, sequence items, case arms, and the items of a list or tuple. */

open Util;
open Poly;

let is_fold: Piece.t => bool =
  fun
  | Projector({ kind: Fold, _ } as pr) => !Piece.is_region(pr)
  | _ => false;

type content =
  | Folded
  | Hole
  | Open;

let content = (seg: Segment.t): content =>
  switch (List.filter(seg, ~f=p => !Piece.is_secondary(p))) {
  | [p] when is_fold(p) => Folded
  | []
  | [Grout(_)] => Hole
  | _ => Open
  };

let closed = (parts: list(Segment.t)): bool => {
  let parts = List.map(parts, ~f=content);
  List.mem(parts, Folded, ~equal=(==)) && !List.mem(parts, Open, ~equal=(==));
};

let is_definition = (t: Tile.t): bool =>
  Tile.is_complete(t)
  && (
    switch (t.form) {
    | Form.Compound(Let | TypeAlias | ModuleExp) => true
    | _ => false
    }
  );

let is_rule = (t: Tile.t): bool =>
  Tile.is_complete(t) && Tile.is_case_rule(t);

type region = {
  sort: Sort.t,
  contents: Segment.t,
};

let region: Piece.t => option(region) =
  fun
  | Projector({ kind: Fold, _ } as pr) when Piece.is_region(pr) => {
      let contents = Piece.unparenthesize(pr.syntax);
      let sort: Sort.t =
        switch (contents) {
        | [Tile(t), ..._] when is_rule(t) => Rul
        | _ => Exp
        };
      Some({
        sort,
        contents,
      });
    }
  | _ => None;

let is_arm_region = (p: Piece.t): bool =>
  Option.exists(region(p), ~f=r => r.sort == Rul);

let starts_item: option(Piece.t) => bool =
  fun
  | None => true
  | Some(Tile(t)) => is_definition(t) || is_rule(t) || Tile.is_semi(t)
  | Some(Projector(pr)) =>
    Piece.is_region(pr) && !is_arm_region(Projector(pr))
  | Some(_) => false;

let rec run_of = (r: region, rest: Segment.t): (region, Segment.t) => {
  let (gap, after) = Segment.take_while_secondary(rest);
  switch (after) {
  | [next, ...after] =>
    switch (region(next)) {
    | Some(next) when next.sort == r.sort =>
      run_of(
        {
          ...r,
          contents: r.contents @ gap @ next.contents,
        },
        after,
      )
    | _ => (r, rest)
    }
  | [] => (r, rest)
  };
};

let rec merge_regions = (seg: Segment.t): Segment.t =>
  switch (seg) {
  | [] => []
  | [p, ...rest] =>
    switch (region(p)) {
    | None => [p, ...merge_regions(rest)]
    | Some(first) =>
      let (all, after) = run_of(first, rest);
      let merged =
        List.length(after) == List.length(rest)
          ? None : FoldSpan.fold_region(~sort=all.sort, all.contents);
      switch (merged) {
      | Some(merged) => [merged, ...merge_regions(after)]
      | None => [p, ...merge_regions(rest)]
      };
    }
  };

let is_separator: Piece.t => bool =
  fun
  | Tile(t) =>
    Tile.is_comma(t)
    || Tile.has_label_of(t, Plus)
    && Mold.is_infix_op(Tile.mold(t))
    && Tile.mold(t).out == Sort.Typ
  | _ => false;

let merge_items =
    (~fold: (~sort: Sort.t, Segment.t) => option(Piece.t), seg: Segment.t)
    : Segment.t => {
  let rec items = (seg: Segment.t): list((Segment.t, option(Piece.t))) =>
    switch (List.split_while(seg, ~f=p => !is_separator(p))) {
    | (item, [sep, ...rest]) => [(item, Some(sep)), ...items(rest)]
    | (item, []) => [(item, None)]
    };
  let written = (group): Segment.t =>
    List.concat_map(group, ~f=((item, sep)) => item @ Option.to_list(sep));
  let merged = (group): option(Segment.t) =>
    switch (group, List.last(group)) {
    | ([(_, Some(Piece.Tile(sep))), _, ..._], Some((_, after))) =>
      let whole =
        written(group)
        |> (seg => Option.is_some(after) ? List.drop_last_exn(seg) : seg);
      let (left, right) = Segment.padding_of(whole);
      whole
      |> Segment.trim_secondary(Left)
      |> Segment.trim_secondary(Right)
      |> fold(~sort=Tile.mold(sep).out)
      |> Option.map(~f=folded =>
           left @ [folded] @ right @ Option.to_list(after)
         );
    | _ => None
    };
  items(seg)
  |> List.group(~break=((a, _), (b, _)) =>
       content(a) != Folded || content(b) != Folded
     )
  |> List.concat_map(~f=group =>
       merged(group) |> Option.value(~default=written(group))
     );
};

let collapse_segment = (~keep: Id.Set.t, seg: Segment.t): (Segment.t, bool) => {
  let changed = ref(false);
  let allowed = (group: Segment.t) =>
    !List.exists(Segment.ids(group), ~f=Id.Set.mem(keep));
  let fold = (~sort, group: Segment.t): option(Piece.t) =>
    if (allowed(group)) {
      let folded = FoldSpan.fold_region(~sort, group);
      if (Option.is_some(folded)) {
        changed := true;
      };
      folded;
    } else {
      None;
    };
  let rec go = (seg: Segment.t): Segment.t =>
    seg
    |> List.map(~f=inside)
    |> scan(~prev=None)
    |> merge_regions
    |> merge_items(~fold)
  and inside = (p: Piece.t): Piece.t =>
    switch (p) {
    | Tile(t) =>
      Tile({
        ...t,
        children: List.map(t.children, ~f=go),
      })
    | Projector(_)
    | Grout(_)
    | Secondary(_) => p
    }
  and scan = (~prev: option(Piece.t), seg: Segment.t): Segment.t =>
    switch (seg) {
    | [] => []
    | [p, ...rest] =>
      switch (group(~prev, p, rest)) {
      | Some((folded, rest)) => [folded, ...scan(~prev=Some(folded), rest)]
      | None =>
        let prev = Piece.is_secondary(p) ? prev : Some(p);
        [p, ...scan(~prev, rest)];
      }
    }
  and group =
      (~prev: option(Piece.t), p: Piece.t, rest: Segment.t)
      : option((Piece.t, Segment.t)) => {
    let (gap, after) = Segment.take_while_secondary(rest);
    switch (p, after) {
    | (Tile(t), _) when is_definition(t) && closed(t.children) =>
      fold(~sort=Exp, [p]) |> Option.map(~f=folded => (folded, rest))
    | (Tile(t), [body, ...after])
        when
          is_rule(t) && ends_arm(after) && closed([[body], ...t.children]) =>
      fold(~sort=Rul, [p, ...gap] @ [body])
      |> Option.map(~f=folded => (folded, after))
    | (_, [Tile(semi) as s, ...after])
        when is_fold(p) && Tile.is_semi(semi) && starts_item(prev) =>
      fold(~sort=Exp, [p, ...gap] @ [s])
      |> Option.map(~f=folded => (folded, after))
    | _ => None
    };
  }
  and ends_arm = (seg: Segment.t): bool =>
    switch (snd(Segment.take_while_secondary(seg))) {
    | [] => true
    | [Tile(t), ..._] => Tile.is_case_rule(t)
    | [p, ..._] => is_arm_region(p)
    };
  let seg = go(seg);
  (seg, changed^);
};

let go = (~keep: Id.Set.t=Id.Set.empty, z: Zipper.t): Zipper.t => {
  let keep =
    List.fold(z.refractors.manuals, ~init=keep, ~f=(acc, (id, _)) =>
      Id.Set.add(acc, id)
    );
  let (seg, changed) = collapse_segment(~keep, Zipper.unselect_and_zip(z));
  if (changed) {
    let folded = {
      ...Zipper.unzip(seg),
      refractors: z.refractors,
    };
    Option.bind(Indicated.for_index(z), ~f=({ piece, side, _ }) =>
      Move.jump_to_side_of_id(side, folded, Piece.id(piece))
    )
    |> Option.value(~default=folded);
  } else {
    z;
  };
};
