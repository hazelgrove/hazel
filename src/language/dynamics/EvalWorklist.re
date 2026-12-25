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

/* Whether one of these ancestors, given from the innermost out, is a function.
 * The answer for each is kept in `known`: asked for every expression, this would
 * otherwise cost a chain of definitions the square of its length. */
let rec is_inside_function =
        (~known, info_map: StaticsBase.Map.t, ancestors: Info.ancestors): bool =>
  switch (ancestors) {
  | [] => false
  | [id, ...outer] =>
    switch (Hashtbl.find(known, id)) {
    | Some(inside) => inside
    | None =>
      let is_function =
        switch (Id.Map.find(info_map, id)) {
        | Some(Info.InfoExp({ user_term, _ })) =>
          switch (Exp.term_of(user_term)) {
          | Fun(_)
          | TypFun(_) => true
          | _ => false
          }
        | _ => false
        };
      let inside = is_function || is_inside_function(~known, info_map, outer);
      Hashtbl.set(known, ~key=id, ~data=inside);
      inside;
    }
  };

let is_top_level_leaf =
    (~known, info_map: StaticsBase.Map.t, id: Id.t, info: Info.t) =>
  switch (info) {
  | Info.InfoExp({ user_term, ancestors, _ })
      when !is_inside_function(~known, info_map, ancestors) =>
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

let pending_ids = (info_map: StaticsBase.Map.t): t => {
  let known = Hashtbl.create((module Id));
  Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
    is_top_level_leaf(~known, info_map, id, info) ? Some() : None
  );
};

let remove_streamed_ids =
    (
      ~finished: IncrEval.outbox(EvaluatorState.t)=IncrEval.empty_outbox,
      stream: IncrEval.outbox(EvaluatorState.t),
      pending_ids: t,
    )
    : t =>
  IncrEval.newly_finished_ids(~finished=finished.completed, stream.completed)
  |> List.fold_left(~init=pending_ids, ~f=Id.Map.remove);
