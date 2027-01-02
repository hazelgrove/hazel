open Util;

/* Which expression ids the UI should mark as pending incremental
 * (re)evaluation: the top-level "leaf" expressions — not inside a function,
 * and not themselves chains of definitions — plus helpers for clearing ids as
 * their results stream in from the worker. */

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = Id.Map.t(unit);

/* What of a form waits by itself */
type shape =
  /* the definition, if it has one that is evaluated, and the body */
  | Chain(option(Exp.t), Exp.t)
  /* what is in it is evaluated where it is called */
  | Function
  /* what is in it waits with it */
  | Leaf;

let shape_of = (exp: Exp.t): shape =>
  switch (Exp.term_of(exp)) {
  | Let(_, def, body)
  | ModuleExp(_, def, body)
  | Seq(def, body) => Chain(Some(def), body)
  /* Import's source is a Dot whose own id does not evaluate; only its
     receiver (under Dot) and body do. */
  | Import(_, body) => Chain(None, body)
  /* These elaborate to their body: no result ever arrives for their own id. */
  | TyAlias(_, _, body)
  | Use(_, body) => Chain(None, body)
  /* A step filter has no definition, and what a theorem states is not
     evaluated. */
  | Filter(_, body)
  | Theorem(_, _, body) => Chain(None, body)
  | Fun(_)
  | TypFun(_) => Function
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | ListLit(_)
  | Constructor(_)
  | Tuple(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | If(_)
  | Test(_)
  | HintedTest(_)
  | Closure(_)
  | Parens(_)
  | Projector(_)
  | Cons(_)
  | ListConcat(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | Match(_)
  | Asc(_)
  | TupleExtension(_)
  | Module(_) => Leaf
  };

/* Whether one of these ancestors, given from the innermost out, is a function.
 * An inserted typfun delays its body just as a written one does.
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
        switch (StaticsBase.Map.lookup_exp(id, info_map)) {
        | None => false
        | Some({ user_term, _ }) =>
          switch (shape_of(user_term)) {
          | Function => true
          | Chain(_)
          | Leaf => false
          }
        };
      let inside = is_function || is_inside_function(~known, info_map, outer);
      Hashtbl.set(known, ~key=id, ~data=inside);
      inside;
    }
  };

/* Whether the body of a chain, or a whole program, waits by itself */
let body_waits = (body: Exp.t): bool =>
  switch (shape_of(body)) {
  | Chain(_) => false
  | Function
  | Leaf => true
  };

let def_waits = (def: Exp.t): bool =>
  switch (shape_of(def)) {
  | Chain(None, _) => false
  | Chain(Some(_), _)
  | Function
  | Leaf => true
  };

let is_top_level_leaf =
    (~known, info_map: StaticsBase.Map.t, id: Id.t, info: Info.t) =>
  switch (info) {
  | InfoExp({ user_term, ancestors, _ }) =>
    !is_inside_function(~known, info_map, ancestors)
    && (
      switch (ancestors) {
      /* A root such as `case` has the same Info for several tiles. Only
         its representative names the expression in the program. */
      | [] => Id.equal(id, Exp.rep_id(user_term)) && body_waits(user_term)
      | [parent_id, ..._] =>
        switch (StaticsBase.Map.lookup_exp(parent_id, info_map)) {
        | None => false
        | Some({ user_term: parent, _ }) =>
          switch (shape_of(parent)) {
          | Chain(def, body) =>
            Option.exists(def, ~f=def => Id.equal(id, Exp.rep_id(def)))
            && def_waits(user_term)
            || Id.equal(id, Exp.rep_id(body))
            && body_waits(user_term)
          | Function
          | Leaf => false
          }
        }
      }
    )
  | InfoDrv(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoMod(_)
  | InfoSig(_)
  | InfoHyp(_)
  | InfoMPat(_)
  | InfoLabel(_)
  | Secondary(_) => false
  };

let pending_ids = (info_map: StaticsBase.Map.t): t => {
  let known = Hashtbl.create((module Id));
  Id.Map.filter_mapi(info_map, ~f=(~key as id, ~data as info) =>
    is_top_level_leaf(~known, info_map, id, info) ? Some() : None
  );
};

let remove_streamed_ids =
    (
      ~finished: IncrEval.outbox(EvaluatorState.t),
      stream: IncrEval.outbox(EvaluatorState.t),
      pending_ids: t,
    )
    : t =>
  IncrEval.visible_ids(~finished=finished.completed, stream.completed)
  |> List.fold_left(~init=pending_ids, ~f=Id.Map.remove);
