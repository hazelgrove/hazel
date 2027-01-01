/* Info map queries shared by the core statics tests. */

open Language;
open Poly;

let rep_infos = (map: Statics.Map.t): list((Id.t, Info.t)) =>
  Id.Map.to_alist(map) |> List.filter(~f=((k, i)) => k == Info.id_of(i));

let int_literals = map =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoExp({ user_term: { term: Atom(_), _ }, _ }) => Some(k)
       | _ => None
       }
     );

let int_tiles = map =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoTyp({ user_term: { term: Atom(_), _ }, _ }) => Some(k)
       | _ => None
       }
     );

let var_uses = (x, map) =>
  rep_infos(map)
  |> List.filter_map(~f=((k, i): (Id.t, Info.t)) =>
       switch (i) {
       | InfoExp({ user_term: { term: Var(y), _ }, _ }) when x == y =>
         Some(k)
       | _ => None
       }
     );
