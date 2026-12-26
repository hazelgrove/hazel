open Language;

type answer('a) =
  | Current(int, 'a)
  | Pending(int);

type problems = {
  errors: list(Id.t),
  warnings: list(Id.t),
};
/* A defer retains only the last checked data, never the catch-up closure. */
type t = {
  revision: int,
  requested: int,
  info_map: Statics.Map.t,
  elaborated: Exp.t,
  problems,
  completion: option(MakeTerm.completion_snapshot),
  touched: option(Id.Map.t(unit)),
};
let of_cache = (s: CachedStatics.t): t => {
  revision: s.revision,
  requested: s.requested,
  info_map: s.info_map,
  elaborated: s.elaborated,
  completion: s.completion,
  problems: {
    errors: s.error_ids,
    warnings: s.warning_ids,
  },
  touched: s.touched,
};
let pending = s => !Int.equal(s.revision, s.requested);
let empty = of_cache(CachedStatics.empty);
let local = (~elaborated=empty.elaborated, info_map) => {
  ...empty,
  info_map,
  elaborated,
};
let ask = (s, f) =>
  pending(s) ? Pending(s.requested) : Current(s.revision, f(s));
let completion = s => ask(s, s => s.completion);

/* Only old ids can have marks. Compare the checked slices with the
   current ones by anchor. Descend into changed module bodies and chains
   so a sibling member keeps its own marks. Remember earlier edits even
   when a later key restores the old text. */
let touched = (~root, z, s: CachedStatics.t) => {
  let add = (ids, seg) =>
    List.fold(Segment.IDs.all(seg), ~init=ids, ~f=(ids, id) =>
      Id.Map.set(ids, ~key=id, ~data=())
    );
  let child = (lv: ItemSpans.level, i) =>
    i >= Array.length(lv.spans)
      ? None
      : (
        switch (ItemSpans.members(lv, i)) {
        | Some(_) as m => m
        | None => ItemSpans.chain(lv, i)
        }
      );
  let rec compare_items = (ids, before, after) => {
    let by_anchor =
      ItemSpans.keyed(after)
      |> List.mapi(~f=(i, (id, seg)) => (id, (i, seg)))
      |> Id.Map.of_list;
    List.foldi(ItemSpans.keyed(before), ~init=ids, ~f=(i, ids, (id, seg)) =>
      switch (Id.Map.find(by_anchor, id)) {
      | None => add(ids, seg)
      | Some((_, now)) when Segment.same_pieces(seg, now) => ids
      | Some((j, _)) =>
        switch (child(before, i), child(after, j)) {
        | (Some(old), Some(now)) =>
          compare_items(Id.Map.set(ids, ~key=id, ~data=()), old, now)
        | _ => add(ids, seg)
        }
      }
    );
  };
  Option.bind(s.completion, ~f=checked =>
    Sort.equal(root, checked.root)
      ? Some(
          compare_items(
            Option.value(s.touched, ~default=Id.Map.empty),
            ItemSpans.top(~root, checked.source),
            ItemSpans.top(~root, MakeTerm.semantic_source(z)),
          ),
        )
      : None
  );
};

/* The sole permission to show a previous answer. No command query
   passes through here. */
type use =
  | Decoration
  | Layout
  | Suggestion;
let display = (use, s, id) =>
  !pending(s)
  || (
    switch (use) {
    | Layout
    | Suggestion => true
    | Decoration => Option.exists(s.touched, ~f=ids => !Id.Map.mem(ids, id))
    }
  );
let display_info = (use, id, s) =>
  display(use, s, id) ? Statics.Map.lookup(id, s.info_map) : None;
let display_projection = (s, id) =>
  display(Layout, s, id) ? Exp.find_by_id(id, s.elaborated) : None;
let display_marks = s =>
  pending(s)
    ? {
      errors: List.filter(s.problems.errors, ~f=display(Decoration, s)),
      warnings: List.filter(s.problems.warnings, ~f=display(Decoration, s)),
    }
    : s.problems;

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
let refine_sort = (~info_map as s: t, ~id, mold_out) =>
  display(Decoration, s, id)
    ? Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out)
    : mold_out;
let binding = (s, id) =>
  ask(s, s =>
    Option.bind(
      Statics.Map.lookup(id, s.info_map),
      ~f=Statics.Map.binding_site_of(s.info_map),
    )
  );
let binding_site_of = (s, id) => optional(binding(s, id));
let enclosing_let_of_binding = (~statics, ~binding_id) =>
  optional(
    ask(statics, s =>
      Statics.Map.enclosing_let_of_binding(~statics=s.info_map, ~binding_id)
    ),
  );
let other_sites = (s, id) =>
  Option.value_map(
    Statics.Map.lookup(id, s.info_map),
    ~default=[],
    ~f=ci => {
      /* A projected type is indicated at the dot but its reference is the label. */
      let current_id =
        switch ((ci: Info.t)) {
        | InfoTyp({ user_term: { term: ProdProjection(_, label), _ }, _ }) =>
          Label.rep_id(label)
        | InfoTyp(_)
        | InfoExp(_)
        | InfoPat(_)
        | InfoTPat(_)
        | InfoDrv(_)
        | InfoMod(_)
        | InfoSig(_)
        | InfoMPat(_)
        | InfoLabel(_)
        | Secondary(_) => Info.id_of(ci)
        };
      Statics.Map.var_highlight_ids(s.info_map, ci)
      |> List.filter(~f=id => !Id.equal(id, current_id));
    },
  );

let sites = (s, id) => ask(s, s => other_sites(s, id));
let display_sites = (s, id) =>
  display(Decoration, s, id)
    ? List.filter(other_sites(s, id), ~f=display(Decoration, s)) : [];
let problems = s => ask(s, s => s.problems);
let marks = s =>
  switch (problems(s)) {
  | Current(_, p) => p
  | Pending(_) => {
      errors: [],
      warnings: [],
    }
  };
let projection = (s, id) => ask(s, s => Exp.find_by_id(id, s.elaborated));
let same = (s, t) =>
  phys_equal(s.info_map, t.info_map)
  && phys_equal(s.elaborated, t.elaborated)
  && phys_equal(s.touched, t.touched)
  && Bool.equal(pending(s), pending(t));
let count = s => pending(s) ? 0 : Id.Map.length(s.info_map);
let is_empty = s => count(s) == 0;
