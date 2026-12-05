open Util;
open Language;

/* Presentation state is keyed by the original syntax ID. Applying a candidate
   preserves this anchor and the unspecialized hole, independently of the AST. */
type entry = {
  hole: Typ.t,
  candidates: list(Typ.t),
  applied: option(Typ.t),
  selected: option(int),
};
type t = {
  entries: Id.Map.t(entry),
  source_map: Statics.Map.t,
  preserve_candidates: bool,
};
let empty = {
  entries: Id.Map.empty,
  source_map: Statics.Map.empty,
  preserve_candidates: false,
};
let label = (entry: entry) =>
  switch (entry.candidates) {
  | [ty] => Typ.pretty_print(ty)
  | _ => "?"
  };
let explicit = (entry: entry) =>
  switch (entry.hole.term) {
  | Projector({kind: TypeHole, _}, _) => true
  | _ => false
  };
let visible = (entry: entry) =>
  !List.is_empty(entry.candidates)
  && (!explicit(entry) || Option.is_some(entry.applied));
let extra_width = (entry: entry) =>
  switch (entry.applied) {
  | _ when !visible(entry) => 0
  | Some(_) => 2
  | None when explicit(entry) => 0
  | None =>
    Token.bounding_box(label(entry)).col
    - 1
    + (List.length(entry.candidates) > 1 ? 2 : 0)
  };
let widths = (t: t) => Id.Map.map(extra_width, t.entries);

/* Statics can be debounced while the user types. Hide a stale decoration as
   soon as the syntax at its anchor changes, without waiting for statics. */
let for_terms = (terms: TermMap.t, state: t) => {
  let matches = (id, entry: entry) =>
    switch (Id.Map.find_opt(id, terms)) {
    | Some(Typ(ty)) =>
      Typ.equal(ty, Option.value(entry.applied, ~default=entry.hole))
    | _ => false
    };
  Id.Map.for_all(matches, state.entries)
    ? state
    : {
      ...state,
      entries: Id.Map.filter(matches, state.entries),
    };
};

let refresh = (~settings: CoreSettings.t, statics: CachedStatics.t, old: t): t =>
  if (!settings.statics) {
    empty;
  } else if (phys_equal(statics.info_map, old.source_map)) {
    old;
  } else {
    let retained =
      Id.Map.filter_map(
        (id, entry: entry) =>
          switch (
            Statics.Map.lookup_typ(id, statics.info_map),
            entry.applied,
          ) {
          | (Some({user_term, _}), Some(applied))
              when Typ.equal(user_term, applied) =>
            Some(entry)
          | _ => None
          },
        old.entries,
      );
    /* Recheck the original holes after surrounding edits. Selected candidates
       must never become evidence for their own alternatives. A selection itself
       reuses the cached alternatives and only checks the resulting program. */
    let baseline =
      if (Id.Map.is_empty(retained) || old.preserve_candidates) {
        statics.info_map;
      } else {
        let term =
          Exp.map_term(
            ~f_typ=
              (continue, ty) =>
                switch (Id.Map.find_opt(Typ.rep_id(ty), retained)) {
                | Some(entry) => entry.hole
                | None => continue(ty)
                },
            statics.term,
          );
        let root =
          Statics.Map.lookup_exp(Exp.rep_id(statics.term), statics.info_map);
        let ctx =
          Option.map(root, ~f=(i: Info.exp) => i.ctx)
          |> Option.value(~default=Builtins.ctx_init(Some(Int)));
        let ana = Option.map(root, ~f=(i: Info.exp) => i.ana);
        Statics.mk(~ana?, settings, ctx, term) |> fst;
      };
    let entries =
      Id.Map.fold(
        (id, info, entries) =>
          switch (info) {
          | Info.InfoTyp({
              user_term:
                {term: Unknown({term: Hole(EmptyHole), _}), _} as hole,
              ancestors,
              _,
            })
          | Info.InfoTyp({
              user_term:
                {term: Projector({kind: TypeHole, _}, _), _} as hole,
              ancestors,
              _,
            })
              when Id.equal(id, Typ.rep_id(hole)) =>
            let inside_projector =
              List.exists(ancestors, ~f=ancestor =>
                switch (Statics.Map.lookup_typ(ancestor, baseline)) {
                | Some({
                    user_term: {term: Projector({kind: TypeHole, _}, _), _},
                    _,
                  }) =>
                  true
                | _ => false
                }
              );
            if (inside_projector) {
              entries;
            } else {
              let tys =
                ProjectorInfo.inference_for_type(hole, baseline)
                |> ProjectorBase.inference_candidates;
              switch (tys) {
              | [] => entries
              | _ =>
                Id.Map.add(
                  id,
                  {
                    hole,
                    candidates: tys,
                    applied: None,
                    selected: None,
                  },
                  entries,
                )
              };
            };
          | _ => entries
          },
        baseline,
        Id.Map.empty,
      );
    let entries =
      if (old.preserve_candidates) {
        Id.Map.union((_, _, retained) => Some(retained), entries, retained);
      } else {
        let retained =
          Id.Map.mapi(
            (id, retained: entry) => {
              let candidates =
                Option.map(Id.Map.find_opt(id, entries), ~f=(e: entry) =>
                  e.candidates
                )
                |> Option.value(~default=[]);
              {
                ...retained,
                candidates,
                selected:
                  Option.bind(retained.applied, ~f=applied =>
                    List.findi(candidates, ~f=(_, ty) =>
                      Typ.fast_equal(ty, applied)
                    )
                    |> Option.map(~f=fst)
                  ),
              };
            },
            retained,
          );
        Id.Map.union((_, _, retained) => Some(retained), entries, retained);
      };
    {
      entries,
      source_map: statics.info_map,
      preserve_candidates: false,
    };
  };

let apply = (id, index, ~term_data, z: Zipper.t, state: t) => {
  open OptUtil.Syntax;
  let* entry = Id.Map.find_opt(id, state.entries);
  let* candidate = List.nth(entry.candidates, index);
  let candidate =
    Grammar.map_typ_annotation(_ => IdTagged.IdTag.fresh(), candidate);
  /* Constructor annotations carry syntax IDs outside Grammar annotations.
     A suggested sum can also occur elsewhere in the program. */
  let candidate =
    Typ.map_term(
      ~f_typ=
        (continue, ty) => {
          let ty = continue(ty);
          switch (ty.term) {
          | Sum(variants) => {
              ...ty,
              term:
                Sum(
                  List.map(
                    variants,
                    ~f=
                      fun
                      | ConstructorMap.Variant(name, ann, payload) =>
                        ConstructorMap.Variant(
                          name,
                          {
                            ...ann,
                            ids: List.map(ann.ids, ~f=_ => Id.mk()),
                          },
                          payload,
                        )
                      | ConstructorMap.BadEntry(ty) =>
                        ConstructorMap.BadEntry(ty),
                  ),
                ),
            }
          | _ => ty
          };
        },
      candidate,
    );
  let candidate =
    switch (candidate.term) {
    | Arrow(_)
    | Sum(_)
    | Prod(_)
    | TupLabel(_)
    | ProofOf(_)
    | Poly(_)
    | Rec(_)
    | ProdExtension(_)
    | ProdProjection(_) => Typ.fresh(Parens(candidate))
    | _ => candidate
    };
  let candidate: Typ.t = {
    ...candidate,
    annotation: {
      ...candidate.annotation,
      ids: [id, ...List.drop(candidate.annotation.ids, 1)],
    },
  };
  let segment =
    ExpToSegment.any_to_segment(
      ~settings=ExpToSegment.Settings.editable(~inline=true),
      Typ(candidate),
    );
  /* Keep the parser's canonical representation of the inserted type. For
     example, printing a sum can normalize its constructor structure. */
  let* applied =
    MakeTerm.for_projection(segment)
    |> Option.bind(~f=(any: Any.t) =>
         switch (any) {
         | Typ(ty) => Some(ty)
         | _ => None
         }
       );
  let* z =
    Select.term(
      term_data,
      ~defs_exclude_bodies=false,
      ~case_rules=false,
      id,
      z,
    );
  let z =
    Zipper.replace_selection(Right, segment, z)
    |> Zipper.directional_unselect(Right);
  let entry = {
    ...entry,
    applied: Some(applied),
    selected: Some(index),
  };
  Some((
    z,
    {
      ...state,
      entries: Id.Map.add(id, entry, state.entries),
      preserve_candidates: true,
    },
  ));
};
