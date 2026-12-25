open Util;

/* Which expression ids the UI should mark as pending incremental
 * (re)evaluation: the top-level "leaf" expressions — not inside a function,
 * and not themselves let/seq chains — plus helpers for clearing ids as
 * their results stream in from the worker. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Id.Map.t(unit);

let is_chain = (exp: Exp.t) =>
  switch (Exp.term_of(exp)) {
  | Let(_)
  | ModuleExp(_)
  | TyAlias(_)
  | Use(_)
  | Seq(_) => true
  /* any other form is a leaf */
  | _ => false
  };

/* These elaborate to their body: no result ever arrives for their own id. */
let is_erased = (exp: Exp.t) =>
  switch (Exp.term_of(exp)) {
  | TyAlias(_)
  | Use(_) => true
  /* any other form is evaluated under its own id */
  | _ => false
  };

let is_inside_function = (info_map: StaticsBase.Map.t, info: Info.t) =>
  Info.ancestors_of(info)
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
  | Info.InfoExp({ user_term, _ }) when !is_inside_function(info_map, info) =>
    switch (Info.parent_id_of(info)) {
    | None => !is_chain(user_term)
    | Some(parent_id) =>
      switch (Id.Map.find(info_map, parent_id)) {
      | Some(Info.InfoExp({ user_term: parent, _ })) =>
        switch (Exp.term_of(parent)) {
        | Let(_, def, body)
        | ModuleExp(_, def, body)
        | Seq(def, body) =>
          Id.equal(id, Exp.rep_id(def))
          && !is_erased(user_term)
          || Id.equal(id, Exp.rep_id(body))
          && !is_chain(user_term)
        | TyAlias(_, _, body)
        | Use(_, body) =>
          Id.equal(id, Exp.rep_id(body)) && !is_chain(user_term)
        /* what is in any other form waits with it */
        | _ => false
        }
      | _ => false
      }
    }
  | _ => false
  };

let pending_ids = (info_map: StaticsBase.Map.t): t =>
  Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
    is_top_level_leaf(info_map, id, info) ? Some() : None
  );

let remove_streamed_ids =
    (
      ~finished: IncrEval.outbox(EvaluatorState.t)=IncrEval.empty_outbox,
      stream: IncrEval.outbox(EvaluatorState.t),
      pending_ids: t,
    )
    : t =>
  IncrEval.newly_finished_ids(~finished=finished.completed, stream.completed)
  |> List.fold_left(~init=pending_ids, ~f=Id.Map.remove);
