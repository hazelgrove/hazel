open Language;

type answer('a) =
  | Current(int, 'a)
  | Pending(int);

type problems = {
  errors: list(Id.t),
  warnings: list(Id.t),
};
/* Keep neither a zipper nor the debounce's catch_up closure in a view cache.
   In particular a pending source cannot retain the previous editor. */
type data = {
  relations: option(CachedStatics.relations),
  info_map: Statics.Map.t,
  elaborated: Exp.t,
  problems,
};
type t = answer(data);
let checked = (s: CachedStatics.t, f) =>
  CachedStatics.outdated(s)
    ? Pending(s.requested) : Current(s.revision, f(s));
let completion = s => checked(s, s => s.completion);
let of_cache = s =>
  checked(s, s =>
    {
      relations: s.relations,
      info_map: s.info_map,
      elaborated: s.elaborated,
      problems: {
        errors: s.error_ids,
        warnings: s.warning_ids,
      },
    }
  );
let pending = (s: t) =>
  switch (s) {
  | Pending(_) => true
  | Current(_) => false
  };
let empty = of_cache(CachedStatics.empty);
let local = (~elaborated=CachedStatics.empty.elaborated, info_map) =>
  Current(
    0,
    {
      relations: None,
      info_map,
      elaborated,
      problems: {
        errors: [],
        warnings: [],
      },
    },
  );

let ask = (source: t, f) =>
  switch (source) {
  | Pending(r) => Pending(r)
  | Current(r, data) => Current(r, f(data))
  };

let optional =
  fun
  | Current(_, v) => v
  | Pending(_) => None;
let items =
  fun
  | Current(_, xs) => xs
  | Pending(_) => [];
let enabled =
  fun
  | Current(_, b) => b
  | Pending(_) => false;

type term = {
  cls: Cls.t,
  sort: Sort.t,
  ty: option(Typ.t),
  error: bool,
  warning: bool,
};
let debug_info_map = s => ask(s, s => Statics.Map.show(s.info_map));
let here = (s, id) =>
  ask(s, s =>
    Option.map(Statics.Map.lookup(id, s.info_map), ~f=info =>
      {
        cls: Info.cls_of(info),
        sort: Info.sort_of(info),
        ty: Statics.Map.ty_of(id, s.info_map),
        error: Info.is_error(info),
        warning: Info.is_warning(info),
      }
    )
  );
let lookup = (id, s) =>
  optional(ask(s, s => Statics.Map.lookup(id, s.info_map)));
let parent = (s, id) => Option.bind(lookup(id, s), ~f=Info.parent_id_of);
let parent_term_of = (s, id) =>
  optional(ask(s, s => Statics.Map.parent_term_of(s.info_map, id)));
let entry_value = (s, id) =>
  Option.bind(parent_term_of(s, id), ~f=Any.value_at_label(id));
let lookup_exp = (id, s) =>
  optional(ask(s, s => Statics.Map.lookup_exp(id, s.info_map)));
let ty_of = (id, s) =>
  optional(ask(s, s => Statics.Map.ty_of(id, s.info_map)));
let ctx_of = (id, s) => Option.map(lookup(id, s), ~f=Info.ctx_of);
let refine_sort = (~info_map as s: t, ~id, mold_out) =>
  switch (s) {
  | Pending(_) => mold_out
  | Current(_, s) =>
    Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out)
  };
let related = (s, local, remote) =>
  switch (s.relations) {
  | None => local()
  | Some(r) => remote(r)
  };
/* Run queries over the local walk in the worker. On the page the
   corresponding relation contains only the requested sites. */
let resolve = (s: t, ~local, ~remote) =>
  switch (s) {
  | Current(_, data) => related(data, local, remote)
  | Pending(_) => local()
  };
let definition_body = (s, id) =>
  optional(
    ask(s, s =>
      related(
        s,
        () =>
          switch (Statics.Map.lookup_exp(id, s.info_map)) {
          | Some({
              user_term: { term: Let(_, _, body) | TyAlias(_, _, body), _ },
              _,
            }) =>
            Some(Exp.rep_id(body))
          | _ => None
          },
        r => Id.Map.find(r.definition_bodies, id),
      )
    ),
  );
let binding = (s, id) =>
  ask(s, s =>
    related(
      s,
      () =>
        Option.bind(
          Statics.Map.lookup(id, s.info_map),
          ~f=Statics.Map.binding_site_of(s.info_map),
        ),
      r => Id.Map.find(r.bindings, id),
    )
  );
let binding_site_of = (s, id) => optional(binding(s, id));
let enclosing_let_of_binding = (~statics, ~binding_id) =>
  optional(
    ask(statics, s =>
      related(
        s,
        () =>
          Statics.Map.enclosing_let_of_binding(
            ~statics=s.info_map,
            ~binding_id,
          ),
        r => Id.Map.find(r.definitions_of, binding_id),
      )
    ),
  );
let sites = (s, id) =>
  ask(s, s =>
    related(
      s,
      () =>
        Option.value_map(
          Statics.Map.lookup(id, s.info_map),
          ~default=[],
          ~f=ci => {
            /* A projected type is indicated at the dot but its reference is the label. */
            let current_id =
              switch ((ci: Info.t)) {
              | InfoTyp({
                  user_term: { term: ProdProjection(_, label), _ },
                  _,
                }) =>
                Label.rep_id(label)
              | _ => Info.id_of(ci)
              };
            Statics.Map.var_highlight_ids(s.info_map, ci)
            |> List.filter(~f=id => !Id.equal(id, current_id));
          },
        ),
      r => Id.Map.find(r.sites, id) |> Option.value(~default=[]),
    )
  );
let sort = (s, id) =>
  optional(
    ask(s, s =>
      related(
        s,
        () =>
          Option.map(Statics.Map.lookup(id, s.info_map), ~f=Info.sort_of),
        r => Id.Map.find(r.sorts, id),
      )
    ),
  );
let problems = s => ask(s, s => s.problems);
let marks = s =>
  switch (problems(s)) {
  | Current(_, p) => p
  | Pending(_) => {
      errors: [],
      warnings: [],
    }
  };
let projection = (s, id) =>
  ask(s, s =>
    related(
      s,
      () => Exp.find_by_id(id, s.elaborated),
      r => Id.Map.find(r.projections, id),
    )
  );
let same = (s: t, t: t) =>
  switch (s, t) {
  | (Current(_, s), Current(_, t)) =>
    phys_equal(s.info_map, t.info_map)
    && phys_equal(s.elaborated, t.elaborated)
  | (Pending(_), Pending(_)) => true
  | _ => false
  };
let is_empty = (s: t) =>
  !enabled(ask(s, s => !Id.Map.is_empty(s.info_map)));
let count = (s: t) =>
  switch (s) {
  | Pending(_) => 0
  | Current(_, s) => Id.Map.length(s.info_map)
  };
