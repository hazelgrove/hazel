open Util;

/* Which expression ids the UI should mark as pending incremental
 * (re)evaluation: the top-level "leaf" expressions — not inside a function,
 * excluding the chain of declarations — plus helpers for clearing ids as
 * their results stream in from the worker. */

/* A declaration spans everything through the end of its body. Marking
   each type alias as pending would draw the rest of the file once per
   alias, even though only the expressions in its body can make progress. */
let is_chain = (exp: Exp.t) =>
  switch (Exp.term_of(exp)) {
  | Let(_)
  | TyAlias(_)
  | Use(_)
  | ModuleExp(_)
  | Seq(_) => true
  | _ => false
  };

let is_inside_function = (info_map: StaticsBase.Map.t, info: Info.t) =>
  /* An inserted `typfun` delays its body as a written one does. */
  Info.all_ancestors_of(info)
  |> List.exists(~f=ancestor_id =>
       switch (Id.Map.find(info_map, ancestor_id)) {
       | Some(Info.InfoExp({ user_term, _ })) =>
         switch (Exp.term_of(user_term)) {
         | Fun(_)
         | TypFun(_) => true
         | _ => false
         }
       | _ => false
       }
     );

let is_top_level_leaf = (info_map: StaticsBase.Map.t, id: Id.t, info: Info.t) =>
  switch (info) {
  | Info.InfoExp({ user_term, _ }) =>
    let is_body = body =>
      Id.equal(id, Exp.rep_id(body)) && !is_chain(user_term);
    let candidate =
      switch (Info.parent_id_of(info)) {
      | None => !is_chain(user_term)
      | Some(parent_id) =>
        switch (Id.Map.find(info_map, parent_id)) {
        | Some(Info.InfoExp({ user_term: parent, _ })) =>
          switch (Exp.term_of(parent)) {
          | Let(_, def, body)
          | ModuleExp(_, def, body)
          | Seq(def, body) =>
            Id.equal(id, Exp.rep_id(def)) || is_body(body)
          | TyAlias(_, _, body)
          | Use(_, body) => is_body(body)
          | _ => false
          }
        | _ => false
        }
      };
    candidate && !is_inside_function(info_map, info);
  | _ => false
  };

let pending_ids = (info_map: StaticsBase.Map.t): list(Id.t) =>
  Id.Map.fold(info_map, ~init=[], ~f=(~key as id, ~data as info, acc) =>
    is_top_level_leaf(info_map, id, info) ? [id, ...acc] : acc
  );

let remove_streamed_ids =
    (stream: IncrEval.outbox(EvaluatorState.t), pending_ids) =>
  if (List.is_empty(pending_ids)) {
    [];
  } else {
    let completed_ids = IncrEval.visible_ids(stream.completed);
    List.filter(
      ~f=id => !List.mem(completed_ids, id, ~equal=Id.equal),
      pending_ids,
    );
  };
