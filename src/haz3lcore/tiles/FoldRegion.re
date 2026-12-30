/* Partial folds: folds over a span that is not a term, like `let ? = ? in` or `3, 4` in `(1, 2, 3, 4)`. Parsing looks through them. */

open Util;

type flat = {
  seg: Segment.t,
  regions: list(Base.projector),
  hosts: Id.Map.t(Base.projector),
  owner: Id.Map.t(Piece.t),
};

let contents = (pr: Base.projector): Segment.t =>
  Piece.unparenthesize(pr.syntax);

let is_comma: Piece.t => bool =
  fun
  | Tile(t) => Tile.is_comma(t)
  | _ => false;

let has_items = (pr: Base.projector): bool =>
  ProjectorCore.Kind.equal(pr.kind, Fold)
  && List.exists(contents(pr), ~f=is_comma);

let is_open = (pr: Base.projector): bool =>
  Piece.is_region(pr) || has_items(pr);

let is_definition = (t: Tile.t): bool =>
  Tile.is_complete(t)
  && Option.exists(List.hd(Tile.label(t)), ~f=String.equal("let"));

let written = (seg: Segment.t): Segment.t =>
  List.filter(seg, ~f=p => !Piece.is_secondary(p));

let is_function_binder = (seg: Segment.t): bool =>
  List.exists(written(seg), ~f=(p: Piece.t) =>
    switch (p) {
    | Tile({ form: Compound(Ap | ApEmpty), _ }) => true
    | _ => false
    }
  );

let is_span = (pr: Base.projector): bool =>
  ProjectorCore.Kind.equal(pr.kind, Fold)
  && List.length(written(contents(pr))) > 1;

let rec subterms = (skel: Skel.t): list((int, int)) => {
  let (_, between) = Skel.root(skel);
  let beside: list(Skel.t) =
    switch (skel) {
    | Op(_) => []
    | Pre(_, r) => [r]
    | Post(l, _) => [l]
    | Bin(l, _, r) => [l, r]
    };
  [Skel.range(skel), ...List.concat_map(beside @ between, ~f=subterms)];
};

let not_terms = (~sort=Sort.Exp, seg: Segment.t): Id.Set.t => {
  let spans = ref([]);
  let count = ref(0);
  let rec expand = (seg: Segment.t): Segment.t =>
    List.concat_map(written(seg), ~f=(p: Piece.t) =>
      switch (p) {
      | Projector(pr) when is_open(pr) || is_span(pr) =>
        let first = count^;
        let inner = expand(contents(pr));
        spans := [(pr, (first, count^ - 1)), ...spans^];
        inner;
      | _ =>
        count := count^ + 1;
        [p];
      }
    );
  let expanded = expand(seg);
  if (List.is_empty(spans^)) {
    Id.Set.empty;
  } else {
    let terms =
      switch (subterms(Segment.skel(~sort, expanded))) {
      | terms => terms
      | exception _ => []
      };
    List.fold(spans^, ~init=Id.Set.empty, ~f=(acc, (pr, range)) =>
      is_open(pr) || !List.mem(terms, range, ~equal=Poly.equal)
        ? Id.Set.add(acc, pr.id) : acc
    );
  };
};

let folded_binder = (t: Tile.t): option(Base.projector) =>
  switch (is_definition(t), t.children) {
  | (true, [binder, ..._]) =>
    switch (written(binder)) {
    | [Projector({ kind: Fold, _ } as pr)]
        when is_function_binder(contents(pr)) =>
      Some(pr)
    | _ => None
    }
  | _ => None
  };

let head = (pr: Base.projector): option(Id.t) =>
  Piece.is_region(pr)
    ? Piece.region_head(pr)
    : (
      try({
        let seg = contents(pr);
        Some(Segment.root_id(Segment.skel(~sort=Pat, seg), seg));
      }) {
      | _ => None
      }
    );

let rec mentions = (seg: Segment.t): bool =>
  List.exists(seg, ~f=(p: Piece.t) =>
    switch (p) {
    | Tile(t) =>
      Option.is_some(folded_binder(t))
      || List.exists(t.children, ~f=mentions)
    | Projector(pr) => is_open(pr) || is_span(pr) || mentions(contents(pr))
    | Grout(_)
    | Secondary(_) => false
    }
  );

let flatten = (seg: Segment.t): flat => {
  let regions = ref([]);
  let hosts = ref(Id.Map.empty);
  let owner = ref(Id.Map.empty);
  let own = (within: option(Piece.t), p: Piece.t) =>
    Option.iter(within, ~f=o =>
      owner := Id.Map.set(owner^, ~key=Piece.id(p), ~data=o)
    );
  let rec go = (~within=None, seg: Segment.t): Segment.t => {
    let partial = not_terms(seg);
    List.concat_map(seg, ~f=piece(~within, ~partial));
  }
  and piece = (~within, ~partial, p: Piece.t): Segment.t =>
    switch (p) {
    | Projector(pr) when Id.Set.mem(partial, pr.id) =>
      regions := [pr, ...regions^];
      own(within, p);
      let within = Some(Option.value(within, ~default=p));
      List.concat_map(contents(pr), ~f=piece(~within, ~partial));
    | Projector(pr) when mentions(contents(pr)) =>
      own(within, p);
      hosts := Id.Map.set(hosts^, ~key=pr.id, ~data=pr);
      [
        Projector({
          ...pr,
          syntax:
            switch (pr.syntax) {
            | Tile(t) =>
              Tile({
                ...t,
                children: List.map(t.children, ~f=go(~within=None)),
              })
            | syntax => syntax
            },
        }),
      ];
    | Tile(t) =>
      own(within, p);
      let children =
        switch (folded_binder(t), t.children) {
        | (Some(pr), [binder, ...rest]) => [
            List.concat_map(binder, ~f=look_through(~pr)),
            ...List.map(rest, ~f=go(~within=None)),
          ]
        | (_, children) => List.map(children, ~f=go(~within=None))
        };
      [
        Tile({
          ...t,
          children,
        }),
      ];
    | Projector(_)
    | Grout(_)
    | Secondary(_) =>
      own(within, p);
      [p];
    }
  and look_through = (~pr: Base.projector, p: Piece.t): Segment.t =>
    if (Id.equal(Piece.id(p), pr.id)) {
      regions := [pr, ...regions^];
      go(~within=Some(p), contents(pr));
    } else {
      [p];
    };
  let flat = mentions(seg) ? go(seg) : seg;
  if (!List.is_empty(regions^)) {
    {
      seg: flat,
      regions: regions^,
      hosts: hosts^,
      owner: owner^,
    };
  } else {
    {
      seg,
      regions: [],
      hosts: Id.Map.empty,
      owner: Id.Map.empty,
    };
  };
};

let plain = (seg: Segment.t): Segment.t => flatten(seg).seg;

let as_shown = (flat: flat): (Segment.t => Segment.t) => {
  let seen = ref([]);
  seg =>
    switch (List.find(seen^, ~f=((s, _)) => phys_equal(s, seg))) {
    | Some((_, shown)) => shown
    | None =>
      let shown =
        List.exists(seg, ~f=p => Id.Map.mem(flat.owner, Piece.id(p)))
          ? List.map(seg, ~f=p =>
              Id.Map.find(flat.owner, Piece.id(p))
              |> Option.value(~default=p)
            )
          : seg;
      seen := [(seg, shown), ...seen^];
      shown;
    };
};
