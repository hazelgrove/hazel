/* Statics is the scope authority. A prepared transform is accepted only
 * if every reference that survives it (by id, or as a copy of one)
 * resolves to the same binder as before, and it introduces no static
 * error. Transforms move terms; whether names still mean the same thing
 * is statics' call, not a rule re-derived here. Run once per invocation
 * (one statics pass); gating and drag previews stay on the cheap tier. */
open Language;
open RefactorBase;
open Poly;

/* how the check holds a reference: an expression variable to its exact
   binder; a type variable bound by typfun/poly (Abstract) to staying
   bound by one — analysis against an annotation may legitimately hand
   it the annotation's own poly binder, but it must never come unbound;
   constructor and alias references not at all (their entries are ids
   inside a type definition that inline/feed/rename may move) — the
   new-error rule covers those */
type held =
  | Exact
  | AbstractTVar
  | Free;

let resolutions = (info_map: Statics.Map.t): Id.Map.t((option(Id.t), held)) =>
  Id.Map.fold(info_map, ~init=Id.Map.empty, ~f=(~key as id, ~data as info: Info.t, acc) =>
      if (id != Info.id_of(info)) {
        acc;
      } else {
        let held =
          switch (info) {
          | InfoExp({user_term: {term: Var(_), _}, _}) => Exact
          | InfoTyp({user_term: {term: Var(t), _}, ctx, _})
              when Ctx.lookup_tvar(ctx, t) == Some(Abstract) =>
            AbstractTVar
          | _ => Free
          };
        switch (resolution_of(info)) {
        | Some(b) => Id.Map.set(acc, ~key=id, ~data=(b, held))
        | None => acc
        };
      }
  );

let rec origin = (id: Id.t): Id.t =>
  switch (Id.Map.find(id_origin^, id)) {
  | Some(o) when o != id => origin(o)
  | _ => id
  };

/* off only for measurement */
let enabled = ref(true);

let preserves =
    (
      ~settings: CoreSettings.t,
      ~info_map: Statics.Map.t,
      ~before: Exp.t,
      after: Exp.t,
    )
    : bool =>
  switch (Id.Map.find(info_map, Exp.rep_id(before))) {
  | Some(root) when settings.statics && enabled^ =>
    let (info', _) = Statics.mk(settings, Info.ctx_of(root), after);
    let old = resolutions(info_map);
    let bound_same =
      Id.Map.for_alli(resolutions(info'), ~f=(~key as ref', ~data as (binder', held')) =>
          switch (Id.Map.find(old, origin(ref'))) {
          | Some((Some(b), Exact)) =>
            let expected =
              Id.Map.find(binder_redirect^, b)
              |> Option.value(~default=b);
            Option.map(~f=origin, binder') == Some(expected);
          | Some((Some(_), AbstractTVar)) =>
            binder' != None && held' == AbstractTVar
          /* was unbound, isn't held, or is new */
          | _ => true
          }
      );
    /* a number literal's meaning can depend on scope too (`use Nat in`
       makes 2 a Nat, no binder involved): a surviving number literal
       keeps its numeric kind. Only the kind — other type differences
       (an inferred type that moved) aren't the literal's meaning. */
    let numeric_kinds = (m: Statics.Map.t) =>
      Id.Map.fold(m, ~init=Id.Map.empty, ~f=(~key as id, ~data as info: Info.t, acc) =>
          switch (info) {
          | InfoExp({user_term: {term: Atom(_), _}, ctx, _} as e)
              when id == Info.id_of(info) =>
            switch (IdTagged.term_of(Typ.normalize(ctx, Statics.refined_by_ana(e)))) {
            | Atom((Int | SInt | Nat | Float) as k) => Id.Map.set(acc, ~key=id, ~data=k)
            | _ => acc
            }
          | _ => acc
          }
      );
    let old_kinds = numeric_kinds(info_map);
    let literals_same =
      Id.Map.for_alli(numeric_kinds(info'), ~f=(~key as id, ~data as k') =>
          switch (Id.Map.find(old_kinds, origin(id))) {
          | Some(k) => k == k'
          | None => true
          }
      );
    let old_errors =
      Statics.Map.error_ids(info_map)
      |> List.fold(~init=Id.Map.empty, ~f=(s, id) => Id.Map.set(s, ~key=id, ~data=()));
    let no_new_errors =
      Statics.Map.error_ids(info')
      |> List.for_all(~f=id => Id.Map.mem(old_errors, origin(id)));
    bound_same && literals_same && no_new_errors;
  /* no statics to consult (disabled, or no root info): cheap tier only */
  | _ => true
  };
