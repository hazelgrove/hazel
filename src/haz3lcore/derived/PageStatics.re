open Language;

type answer('a) =
  | NotAsked
  | Pending(int)
  | Current(int, 'a);

/* A waiting reader holds neither the previous map nor its catch-up closure. */
type t = answer(CachedStatics.t);
let empty = NotAsked;
let of_cache = (s: CachedStatics.t): t =>
  if (CachedStatics.outdated(s)) {
    Pending(s.requested);
  } else if (s.requested == 0) {
    NotAsked;
  } else {
    Current(s.revision, s);
  };

let local = (~elaborated=CachedStatics.empty.elaborated, info_map): t =>
  Current(0, {...CachedStatics.empty, info_map, elaborated});

let pending = fun
  | Pending(_) => true
  | NotAsked | Current(_) => false;

let ask = (s: t, f) =>
  switch (s) {
  | NotAsked => NotAsked
  | Pending(revision) => Pending(revision)
  | Current(revision, checked) => Current(revision, f(checked))
  };

let completion = s => ask(s, s => s.completion);

let optional =
  fun
  | Current(_, v) => v
  | NotAsked | Pending(_) => None;
let debug_info_map = s => ask(s, s => Statics.Map.show(s.info_map));
let lookup = (id, s) => ask(s, s => Statics.Map.lookup(id, s.info_map));
let parent = (s, id) =>
  ask(s, s =>
    Option.bind(Statics.Map.lookup(id, s.info_map), ~f=Info.parent_id_of)
  );
let parent_term_of = (s, id) =>
  ask(s, s => Statics.Map.parent_term_of(s.info_map, id));
let entry_value = (s, id) =>
  ask(s, s =>
    Option.bind(
      Statics.Map.parent_term_of(s.info_map, id),
      ~f=Any.value_at_label(id),
    )
  );
let lookup_exp = (id, s) =>
  ask(s, s => Statics.Map.lookup_exp(id, s.info_map));
let ty_of = (id, s) => ask(s, s => Statics.Map.ty_of(id, s.info_map));
let refine_sort = (~info_map, ~id, mold_out) =>
  switch (info_map: t) {
  | Current(_, s) => Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out)
  | NotAsked | Pending(_) => mold_out
  };
let binding = (s, id) =>
  ask(s, s =>
    Option.bind(
      Statics.Map.lookup(id, s.info_map),
      ~f=Statics.Map.binding_site_of(s.info_map),
    )
  );
let enclosing_let_of_binding = (~statics, ~binding_id) =>
  ask(statics, s =>
    Statics.Map.enclosing_let_of_binding(~statics=s.info_map, ~binding_id)
  );
let sites = (s, id) => ask(s, s =>
  Option.value_map(
    Statics.Map.lookup(id, s.info_map),
    ~default=[],
    ~f=Statics.Map.var_highlight_ids(s.info_map),
  )
);

type problems = {
  errors: list(Id.t),
  warnings: list(Id.t),
};
let problems = s => ask(s, s => { errors: s.error_ids, warnings: s.warning_ids });
let marks = s =>
  switch (problems(s)) {
  | Current(_, p) => p
  | NotAsked | Pending(_) => {
      errors: [],
      warnings: [],
    }
  };
let projection = (s, id) => ask(s, s => Exp.find_by_id(id, s.elaborated));
let same = (s: t, t: t) =>
  switch (s, t) {
  | (Current(_, a), Current(_, b)) =>
    phys_equal(a.info_map, b.info_map) && phys_equal(a.elaborated, b.elaborated)
  | (Pending(a), Pending(b)) => Int.equal(a, b)
  | (NotAsked, NotAsked) => true
  | _ => false
  };
let count = (s: t) =>
  switch (s) {
  | Current(_, s) => Id.Map.length(s.info_map)
  | Pending(_) | NotAsked => 0
  };
