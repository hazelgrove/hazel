/* Rul's helpers over a stage's terms */
module Make = (S: Stage.S) => {
  module TB = TermBase.Make(S);
  module MT = MapTerm.Make(S);

  include TB.Rul;
  include MT.Rul;

  [@deriving (show({with_path: false}), sexp, yojson, enumerate)]
  type cls =
    | Rule;

  // example of awkwardness induced by having forms like rules
  // that may have a different-sorted child with no delimiters
  // (eg scrut with no rules)
  let ids = (~any_ids, {term, annotation: {ids, _}}: t) =>
    switch (ids) {
    | [_, ..._] => ids
    | [] =>
      switch (term) {
      | MultiHole([tm, ..._]) => any_ids(tm)
      | Rules(scrut, []) => IdTagged.ids(scrut)
      | _ => []
      }
    };

  let rep_id = (~any_ids, tm) =>
    switch (ids(~any_ids, tm)) {
    | [] => raise(Invalid_argument("Exp.rep_id"))
    | [id, ..._] => id
    };
};

include Make(Stage.Internal);
