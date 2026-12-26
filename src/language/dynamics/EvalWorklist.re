open Util;

/* Which expression ids the UI should mark as pending incremental
 * (re)evaluation: the top-level "leaf" expressions — not inside a function,
 * and not themselves let/seq chains — plus helpers for clearing ids as
 * their results stream in from the worker. */

let is_chain = (exp: Exp.t) =>
  switch (Exp.term_of(exp)) {
  | Let(_)
  | Seq(_) => true
  | _ => false
  };

/* Statics puts the same tail of the ancestor list on a whole subtree.
   Answer once per shared tail, just for this info map. Walk the actual
   list, including inserted type functions with no visible parent tile. */
let inside_function = (info_map: StaticsBase.Map.t) => {
  let answers = ObjectTable.create();
  let rec go = (seen, ancestors) =>
    switch (ancestors) {
    | [] => (seen, false)
    | [id, ...rest] =>
      switch (ObjectTable.find(answers, ancestors)) {
      | Some(answer) => (seen, answer)
      | None =>
        let seen = [ancestors, ...seen];
        switch (Id.Map.find(info_map, id)) {
        | Some(
            Info.InfoExp({ user_term: { term: Fun(_) | TypFun(_), _ }, _ }),
          ) => (
            seen,
            true,
          )
        | _ => go(seen, rest)
        };
      }
    };
  info => {
    let (seen, answer) = go([], Info.all_ancestors_of(info));
    List.iter(seen, ~f=path => ObjectTable.set(answers, path, answer));
    answer;
  };
};

let is_leaf = (info_map: StaticsBase.Map.t, id: Id.t, info: Info.t) =>
  switch (info) {
  | Info.InfoExp({ user_term, _ }) =>
    switch (Info.parent_id_of(info)) {
    | None => !is_chain(user_term)
    | Some(parent_id) =>
      switch (Id.Map.find(info_map, parent_id)) {
      | Some(Info.InfoExp({ user_term: parent, _ })) =>
        switch (Exp.term_of(parent)) {
        | Let(_, def, body) =>
          Id.equal(id, Exp.rep_id(def))
          || Id.equal(id, Exp.rep_id(body))
          && !is_chain(user_term)
        | Seq(d1, d2) =>
          Id.equal(id, Exp.rep_id(d1))
          || Id.equal(id, Exp.rep_id(d2))
          && !is_chain(user_term)
        | _ => false
        }
      | _ => false
      }
    }
  | _ => false
  };

let pending_ids = (info_map: StaticsBase.Map.t): list(Id.t) => {
  let delayed = inside_function(info_map);
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    is_leaf(info_map, id, info) && !delayed(info) ? [id, ...acc] : acc
  );
};

let remove_streamed_ids =
    (stream: IncrEval.outbox(EvaluatorState.t), pending_ids) => {
  let completed_ids =
    IncrEval.visible_ids(stream.completed) |> Id.Set.of_list;
  List.filter(~f=id => !Id.Set.mem(completed_ids, id), pending_ids);
};
