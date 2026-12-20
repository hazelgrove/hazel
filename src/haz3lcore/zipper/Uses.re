open Util;

/* A definition's uses, for the editor's "Goto first use" (on a
   definition) and "Goto next use" (on a use): the terms whose binding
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
       (i + 1, Id.Map.mem(m, id) ? m : Id.Map.set(m, ~key=id, ~data=i))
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
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc)
    /* (each term once: under its own id, not its other pieces') */
    =>
      Id.equal(id, Language.Info.id_of(info))
        ? switch (
            Language.Info.get_binding_site(info),
            Id.Map.find(order, id),
          ) {
          | (Some(def), Some(i)) when is_def(def) => [
              (i, (def, id)),
              ...acc,
            ]
          | (Some(_) | None, Some(_) | None) => acc
          }
        : acc
    )
  |> List.sort(~compare=((i, _), (j, _)) => Int.compare(i, j))
  |> List.map(~f=snd);

/* Around the indicated term, from one scan: [first], its own first use
   (as a definition); [next], the use after it of its definition (none
   from the last use, or from a term with no binding site); [wrap], the
   first use of that definition. A term with no binding site is taken to
   be a definition itself (so a use of nothing finds no uses). */
type around = {
  first: option(Id.t),
  next: option(Id.t),
  wrap: option(Id.t),
};

let around =
    (~order: Id.Map.t(int), info_map: Language.Statics.Map.t, ci): around => {
  let here = Language.Info.id_of(ci);
  let site = Language.Info.get_binding_site(ci);
  let def = Option.value(site, ~default=here);
  let uses =
    uses_of(~order, info_map, d => Id.equal(d, here) || Id.equal(d, def));
  let uses_of_def = d =>
    List.filter_map(uses, ~f=((d', u)) =>
      Id.equal(d', d) ? Some(u) : None
    );
  let rec after =
    fun
    | [u, v, ..._] when Id.equal(u, here) => Some(v)
    | [_, ...rest] => after(rest)
    | [] => None;
  {
    first: ListUtil.hd_opt(uses_of_def(here)),
    next: Option.is_some(site) ? after(uses_of_def(def)) : None,
    wrap: ListUtil.hd_opt(uses_of_def(def)),
  };
};

/* The first use of the indicated definition */
let first = (~order, info_map, ci): option(Id.t) =>
  around(~order, info_map, ci).first;

/* The use after the indicated one, of the same definition: none from
   the last */
let next = (~order, info_map, ci): option(Id.t) =>
  around(~order, info_map, ci).next;

/* The keyboard's Go to Next Use (Shift+F12): from a definition, its first
   use; from a use, the next use of the same definition, wrapping from the
   last back to the first. */
let cycle = (~order, info_map, ci): option(Id.t) => {
  let { next, wrap, _ } = around(~order, info_map, ci);
  switch (next) {
  | Some(_) => next
  | None => wrap
  };
};
