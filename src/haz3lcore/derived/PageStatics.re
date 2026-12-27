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
  touched: option(Id.Map.t(Segment.t)),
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
/* The current syntax, even when the previous check has the same id. */
let checking = (~terms=Id.Map.empty, ~id=?, s) =>
  if (!pending(s)) {
    None;
  } else {
    let cls = (term: Any.t) =>
      switch (term) {
      | Exp(e) => Some(Cls.Exp(Exp.cls_of_term(e.term)))
      | Pat(p) => Some(Cls.Pat(Pat.cls_of_term(p.term)))
      | Typ(t) => Some(Cls.Typ(Typ.cls_of_term(t.term)))
      | TPat(p) => Some(Cls.TPat(TPat.cls_of_term(p.term)))
      | Mod(m) => Some(Cls.Mod(Mod.cls_of_term(m.term)))
      | MPat(p) => Some(Cls.MPat(MPat.cls_of_term(p.term)))
      | Sig(s) => Some(Cls.Sig(Sig.cls_of_term(s.term)))
      | Label(l) => Some(Cls.Label(Label.cls_of_term(l.term)))
      | Rul(_) => Some(Cls.Rul(Rule))
      | Drv(d) => Some(Cls.Drv(Drv.Any.cls_of(d)))
      | Any () => None
      };
    let term = Option.bind(id, ~f=Id.Map.find(terms));
    Some(
      Option.value_map(
        Option.bind(term, ~f=cls), ~default="Checking…", ~f=cls =>
        Cls.show(cls) ++ " · Checking…"
      ),
    );
  };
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
  /* Several keys before the next check usually invalidate the same
     definition. A marked first id alone is not enough: a module header
     and the entire module can start at the very same piece. */
  let add = (ids, seg) =>
    switch (seg) {
    | [] => ids
    | [first, ..._] =>
      let key = Piece.id(first);
      switch (Id.Map.find(ids, key)) {
      | Some(old) when Segment.ptr_eq(old, seg) => ids
      | _ =>
        let ids =
          List.fold(Segment.IDs.all(seg), ~init=ids, ~f=(ids, id) =>
            Id.Map.set(ids, ~key=id, ~data=[])
          );
        Id.Map.set(ids, ~key, ~data=seg);
      };
    };
  let child = (lv: ItemSpans.level, i) =>
    i >= Array.length(lv.spans) ? None : ItemSpans.children(lv, i);
  let rec compare_items = (ids, before, after) => {
    /* Typing usually leaves the anchors in order. Index them only if
       an item was inserted, removed or moved. */
    let items = Array.of_list(ItemSpans.keyed(after));
    let by_anchor =
      lazy(
        Array.mapi(items, ~f=(i, (id, seg)) => (id, (i, seg)))
        |> Array.to_list
        |> Id.Map.of_list
      );
    List.foldi(
      ItemSpans.keyed(before),
      ~init=ids,
      ~f=(i, ids, (id, seg)) => {
        let found =
          i < Array.length(items) && Id.equal(fst(items[i]), id)
            ? Some((i, snd(items[i])))
            : Id.Map.find(Lazy.force(by_anchor), id);
        switch (found) {
        | None => add(ids, seg)
        | Some((_, now)) when Segment.same_pieces(seg, now) => ids
        | Some((j, _)) =>
          switch (child(before, i), child(after, j)) {
          | (
              Some({ owner: Members(_), _ } as old),
              Some({ owner: Members(_), _ } as now),
            ) =>
            compare_items(
              add(ids, ItemSpans.without_members(before, i)),
              old,
              now,
            )
          | (
              Some({ owner: Chain(_), _ } as old),
              Some({ owner: Chain(_), _ } as now),
            ) =>
            compare_items(Id.Map.set(ids, ~key=id, ~data=[]), old, now)
          | _ => add(ids, seg)
          }
        };
      },
    );
  };
  Option.bind(s.completion, ~f=checked =>
    if (Sort.equal(root, checked.root)) {
      /* Leave the new level in ItemSpans' memo for syntax. */
      let before = ItemSpans.top(~root, checked.source);
      let after = ItemSpans.top(~root, MakeTerm.semantic_source(z));
      Some(
        compare_items(
          Option.value(s.touched, ~default=Id.Map.empty),
          before,
          after,
        ),
      );
    } else {
      None;
    }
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
let refine_sort = (~info_map as s: t, ~id, mold_out) => {
  /* Most tokens keep their syntactic sort. Only a refinement needs
     permission to show the checker's colour. */
  let refined =
    Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out);
  phys_equal(refined, mold_out) || display(Decoration, s, id)
    ? refined : mold_out;
};
let binding = (s, id) =>
  ask(s, s =>
    Option.bind(
      Statics.Map.lookup(id, s.info_map),
      ~f=Statics.Map.binding_site_of(s.info_map),
    )
  );
let symbol = (s, info) =>
  ask(s, s => Statics.Map.symbol_id(s.info_map, info));
let occurrences = (s, site) =>
  ask(s, s => Statics.Map.ids_referencing_binding(s.info_map, site));
let enclosing_let_of_binding = (~statics, ~binding_id) =>
  ask(statics, s =>
    Statics.Map.enclosing_let_of_binding(~statics=s.info_map, ~binding_id)
  );
let other_sites = (s, id) =>
  Option.value_map(
    Statics.Map.lookup(id, s.info_map),
    ~default=[],
    ~f=Statics.Map.var_highlight_ids(s.info_map),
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
