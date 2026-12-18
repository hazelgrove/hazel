open Util;

let of_evaluations =
    (~info_map: StaticsBase.Map.t, evaluations: Id.Map.t(int))
    : list(Blocks.t) => {
  let counted: Id.Map.t((int, Info.ancestors)) =
    Id.Map.fold(
      info_map, ~init=Id.Map.empty, ~f=(~key as id, ~data as info, acc) =>
      switch (info, Id.Map.find(evaluations, id)) {
      | (Info.InfoExp(e), Some(count)) when Id.equal(id, Info.id_of(info)) =>
        Id.Map.set(acc, ~key=id, ~data=(count, e.ancestors))
      | _ => acc
      }
    );
  let most =
    Id.Map.fold(counted, ~init=0, ~f=(~key as _, ~data as (count, _), acc) =>
      max(count, acc)
    );
  counted
  |> Id.Map.map(~f=((count, ancestors)) =>
       (Blocks.heat(~most, count), ancestors)
     )
  |> Blocks.nest;
};
