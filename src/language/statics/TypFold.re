/* Folds over a probed type: the slicing query a probe asks, and the ctrl-click fold cycle. */

open Util;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type kind =
  | Shape
  | Gone;

[@deriving (show({ with_path: false }), sexp, yojson, eq)]
type t = {
  at: list(int),
  kind,
};

let strictly_below = (a: list(int), b: list(int)): bool =>
  !List.equal(Int.equal, a, b) && TypGap.is_prefix(a, b);

let hides = (f: t, p: list(int)): bool =>
  switch (f.kind) {
  | Gone => TypGap.is_prefix(f.at, p)
  | Shape => strictly_below(f.at, p)
  };

let hidden = (folds: list(t), p: list(int)): bool =>
  List.exists(folds, ~f=f => hides(f, p));

let query = (whole: TypSlice.t, folds: list(t)): TypSlice.t =>
  TypSlice.of_paths(
    TypSlice.typ(whole),
    List.filter(TypSlice.paths(whole), ~f=p => !hidden(folds, p)),
  );

let covering = (folds: list(t), p: list(int)): option(t) =>
  List.find(folds, ~f=f => hides(f, p));

let at = (folds: list(t), p: list(int)): option(t) =>
  List.find(folds, ~f=f => List.equal(Int.equal, f.at, p));

let drop_under = (folds: list(t), p: list(int)): list(t) =>
  List.filter(folds, ~f=f => !TypGap.is_prefix(p, f.at));

let compound = (ty: Typ.t, p: list(int)): bool =>
  switch (TypGap.at(ty, p)) {
  | Some(t) => !List.is_empty(TypGap.children(t))
  | None => false
  };

let cycle = (ty: Typ.t, folds: list(t), p: list(int)): list(t) =>
  switch (covering(folds, p), at(folds, p)) {
  | (Some(f), _) => drop_under(folds, f.at)
  | (None, Some({ kind: Shape, _ })) => [
      {
        at: p,
        kind: Gone,
      },
      ...drop_under(folds, p),
    ]
  | (None, _) => [
      {
        at: p,
        kind: compound(ty, p) ? Shape : Gone,
      },
      ...drop_under(folds, p),
    ]
  };

let of_query = (whole: TypSlice.t, q: TypSlice.t): list(t) => {
  let kept = TypSlice.paths(q);
  let missing =
    List.filter(TypSlice.paths(whole), ~f=p =>
      !List.mem(kept, p, ~equal=List.equal(Int.equal))
    );
  let tops =
    List.filter(missing, ~f=p =>
      !List.exists(missing, ~f=o => strictly_below(o, p))
    );
  List.map(tops, ~f=p =>
    {
      at: p,
      kind: Gone,
    }
  );
};
