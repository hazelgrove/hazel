/* Every term MakeTerm built, under each of its ids: written terms, as the
   editor shows them. */
include Id.Map;
type t = Id.Map.t(Language.SyntaxTerm.Any.t);

let add_all = (ids: list(Id.t), tm: Language.SyntaxTerm.Any.t, map: t) =>
  ids |> List.fold_left(~f=(map, id) => add(id, tm, map), ~init=map);
