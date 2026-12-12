open Util;

/* A definition's uses, for the editor's Go to Next Use (Shift+F12, and
   the context menu's "Goto first use" / "Goto next use"): the terms whose binding
   site, as "Goto definition" finds it (Info.get_binding_site), is that
   definition, in the order they appear in the program. So "Goto
   definition" from each use leads back to the definition, and those
   uses are the definition's: a use where the name is bound again
   (shadowed) belongs to the nearer definition. */

/* Each piece's place in the program, in the order the pieces appear */
let order = (z: Zipper.t): Id.Map.t(int) =>
  Zipper.unselect_and_zip(z)
  |> Segment.ids
  |> List.fold(~init=(0, Id.Map.empty), ~f=((i, m), id) =>
       (i + 1, Id.Map.mem(id, m) ? m : Id.Map.add(id, i, m))
     )
  |> snd;

/* The uses of the definitions [is_def] picks, each with its definition,
   in program order: one scan of the info map */
let uses_of =
    (
      ~order: Id.Map.t(int),
      info_map: Language.Statics.Map.t,
      is_def: Id.t => bool,
    )
    : list((Id.t, Id.t)) =>
  Id.Map.fold(
    (id, info, acc) =>
      /* (each term once: under its own id, not its other pieces') */
      Id.equal(id, Language.Info.id_of(info))
        ? switch (
            Language.Info.get_binding_site(info),
            Id.Map.find_opt(id, order),
          ) {
          | (Some(def), Some(i)) when is_def(def) => [
              (i, (def, id)),
              ...acc,
            ]
          | (Some(_) | None, Some(_) | None) => acc
          }
        : acc,
    info_map,
    [],
  )
  |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
  |> List.map(~f=snd);

/* Around the indicated term, from one scan: [next], the use after it of
   its definition (none from the last use, or from a term with no binding
   site); [wrap], the first use of that definition. A term with no
   binding site is taken to be a definition itself (so a use of nothing
   finds no uses). */
type around = {
  next: option(Id.t),
  wrap: option(Id.t),
};

let around =
    (~order: Id.Map.t(int), info_map: Language.Statics.Map.t, ci): around => {
  let here = Language.Info.id_of(ci);
  let site = Language.Info.get_binding_site(ci);
  let def = Option.value(site, ~default=here);
  let uses_of_def =
    uses_of(~order, info_map, Id.equal(def)) |> List.map(~f=snd);
  let rec after =
    fun
    | [u, v, ..._] when Id.equal(u, here) => Some(v)
    | [_, ...rest] => after(rest)
    | [] => None;
  {
    next: Option.is_some(site) ? after(uses_of_def) : None,
    wrap: ListUtil.hd_opt(uses_of_def),
  };
};

/* Go to Next Use (Shift+F12 and the context menu): from a definition, its
   first use; from a use, the next use of the same definition, wrapping
   from the last back to the first. */
let cycle = (~order, info_map, ci): option(Id.t) => {
  let {next, wrap} = around(~order, info_map, ci);
  switch (next) {
  | Some(_) => next
  | None => wrap
  };
};
