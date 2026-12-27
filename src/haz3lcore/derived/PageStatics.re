open Language;

type answer('a) =
  | Current(int, 'a)
  | Pending(int)
  | Not_asked;

type problems = {
  errors: list(Id.t),
  warnings: list(Id.t),
};
/* A defer retains only the last checked data, never the catch-up closure. */
type t = {
  relations: option(CachedStatics.relations),
  pending: bool,
  requested: int,
  info_map: Statics.Map.t,
  elaborated: Exp.t,
  problems,
  completion: option(MakeTerm.completion_snapshot),
  touched: option(Id.Map.t(unit)),
  mark_grace: bool,
  check_failed: bool,
};
let of_cache = (s: CachedStatics.t): t => {
  relations: s.relations,
  pending: CachedStatics.outdated(s),
  requested: s.requested,
  info_map: s.info_map,
  elaborated: s.elaborated,
  completion: s.completion,
  problems: {
    errors: s.error_ids,
    warnings: s.warning_ids,
  },
  touched: s.touched,
  mark_grace: s.mark_grace,
  check_failed: s.check_failed,
};
let pending = s => s.pending;
let status = s => s.check_failed ? `Failed : pending(s) ? `Waiting : `Checked;

/* Keep the complete list, including locations, independent of mark expiry.
   With no previous answer the initial Checking… message is still appropriate. */
let problem_display = (s, ~previous, ~current) =>
  switch (status(s)) {
  | `Waiting => Option.value_or_thunk(previous, ~default=current)
  | `Failed
  | `Checked => current()
  };

/* The current syntax, even when the previous check has the same id. */
let checking = (~terms=Id.Map.empty, ~id=?, s) =>
  switch (status(s)) {
  | `Failed => Some("This program could not be checked.")
  | `Checked => None
  | `Waiting =>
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
/* All command reads pass this gate. A selected answer covers either a
   positive entry or an explicit negative for this particular relation. */
let ask = (~covers=_ => true, s, f) =>
  pending(s)
    ? Pending(s.requested)
    : Option.exists(s.relations, ~f=r => !covers(r))
        ? Not_asked : Current(s.requested, f(s));
let covered = (kind, id, map, r: CachedStatics.relations) =>
  Id.Map.mem(map, id) || List.mem(r.absent, (kind, id), ~equal=Poly.equal);
let detail = (s, id) => covered(CachedStatics.Detail, id, s.info_map);
let with_parent = (s, id, r) =>
  detail(s, id, r)
  && Option.value_map(
       Option.bind(Statics.Map.lookup(id, s.info_map), ~f=Info.parent_id_of),
       ~default=true,
       ~f=p =>
       detail(s, p, r)
     );
let completion = s => ask(~covers=_ => false, s, s => s.completion);

/* Only old ids can have marks. Compare the checked slices with the
   current ones by anchor. Descend into changed module bodies and chains
   so a sibling member keeps its own marks. Remember earlier edits even
   when a later key restores the old text. */
let touched_between = (~root, ~before, ~after, touched) => {
  let add = (ids, seg) =>
    List.fold(Segment.IDs.all(seg), ~init=ids, ~f=(ids, id) =>
      Id.Map.set(ids, ~key=id, ~data=())
    );
  /* Within a changed item a different spelling of one name doesn't
     change its siblings. Inspect only changed slices, including nested
     tiles. A projector and the syntax it folds share their id. */
  let changed = (ids, old, now) => {
    let visit = (pieces, f) =>
      ignore(
        Segment.map_deep(
          seg => {
            List.iter(seg, ~f);
            seg;
          },
          pieces,
        ),
      );
    let present = Hashtbl.create((module Id.Key));
    visit(now, p => Hashtbl.set(present, ~key=Piece.id(p), ~data=p));
    let result = ref(ids);
    visit(
      old,
      p => {
        let id = Piece.id(p);
        if (!Option.exists(Hashtbl.find(present, id), ~f=Piece.identical(p))) {
          result := Id.Map.set(result^, ~key=id, ~data=());
        };
      },
    );
    result^;
  };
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
        | Some((j, pieces)) =>
          switch (child(before, i), child(after, j)) {
          | (
              Some({ owner: Members(_), _ } as old),
              Some({ owner: Members(_), _ } as now),
            ) =>
            compare_items(
              changed(
                ids,
                ItemSpans.without_members(before, i),
                ItemSpans.without_members(after, j),
              ),
              old,
              now,
            )
          | (
              Some({ owner: Chain(_), _ } as old),
              Some({ owner: Chain(_), _ } as now),
            ) =>
            compare_items(Id.Map.set(ids, ~key=id, ~data=()), old, now)
          | (None, _)
          | (_, None)
          | (
              Some({ owner: Top | Members(_) | Chain(_), _ }),
              Some({ owner: Top | Members(_) | Chain(_), _ }),
            ) =>
            changed(ids, seg, pieces)
          }
        };
      },
    );
  };
  let before = ItemSpans.top(~root, before);
  let after = ItemSpans.top(~root, after);
  compare_items(Option.value(touched, ~default=Id.Map.empty), before, after);
};
let touched = (~root, z, s: CachedStatics.t) =>
  Option.bind(s.completion, ~f=checked =>
    Sort.equal(root, checked.root)
      ? Some(
          touched_between(
            ~root,
            ~before=checked.source,
            ~after=MakeTerm.semantic_source(z),
            s.touched,
          ),
        )
      : None
  );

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
    | Decoration =>
      Option.exists(s.touched, ~f=ids =>
        !Id.Map.mem(ids, id)
        || s.mark_grace
        && (
          List.mem(s.problems.errors, id, ~equal=Id.equal)
          || List.mem(s.problems.warnings, id, ~equal=Id.equal)
        )
      )
    }
  );
let display_info = (use, id, s) =>
  if (!display(use, s, id)) {
    None;
  } else {
    Statics.Map.lookup(id, s.info_map);
  };
let related = (s, local, remote) =>
  switch (s.relations) {
  | None => local()
  | Some(r) => remote(r)
  };

let resolve = (s: t, ~local, ~remote) =>
  pending(s) ? local() : related(s, local, remote);
let projected = (s, id) =>
  related(
    s,
    () => Exp.find_by_id(id, s.elaborated),
    r => Id.Map.find(r.projections, id),
  );
let display_projection = (s, id) =>
  display(Layout, s, id) ? projected(s, id) : None;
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
  | Pending(_)
  | Not_asked => None;
let debug_info_map = s =>
  ask(~covers=_ => false, s, s => Statics.Map.show(s.info_map));
let lookup = (id, s) =>
  ask(~covers=detail(s, id), s, s => Statics.Map.lookup(id, s.info_map));
let parent = (s, id) =>
  ask(~covers=detail(s, id), s, s =>
    Option.bind(Statics.Map.lookup(id, s.info_map), ~f=Info.parent_id_of)
  );
let parent_term_of = (s, id) =>
  ask(
    ~covers=r => with_parent(s, id, r),
    s,
    s => Statics.Map.parent_term_of(s.info_map, id),
  );
let entry_value = (s, id) =>
  ask(
    ~covers=r => with_parent(s, id, r),
    s,
    s =>
      Option.bind(
        Statics.Map.parent_term_of(s.info_map, id),
        ~f=Any.value_at_label(id),
      ),
  );
let lookup_exp = (id, s) =>
  ask(~covers=detail(s, id), s, s => Statics.Map.lookup_exp(id, s.info_map));
let ty_of = (id, s) =>
  ask(~covers=detail(s, id), s, s => Statics.Map.ty_of(id, s.info_map));
let refine_sort = (~info_map as s: t, ~id, mold_out) => {
  /* Most tokens keep their syntactic sort. Only a refinement needs
     permission to show the checker's colour. */
  let refined =
    related(
      s,
      () => Info.refine_sort_from_mold(~info_map=s.info_map, ~id, mold_out),
      r =>
        switch (mold_out) {
        | Drv(_) =>
          switch (Id.Map.find(r.sorts, id)) {
          | Some(Drv(_) as sort) => sort
          | Some(
              Any | Pat | Typ | TPat | Rul | Exp | Mod | Sig | MPat | Label,
            )
          | None => mold_out
          }
        | Any
        | Pat
        | Typ
        | TPat
        | Rul
        | Exp
        | Mod
        | Sig
        | MPat
        | Label => mold_out
        },
    );
  phys_equal(refined, mold_out) || display(Decoration, s, id)
    ? refined : mold_out;
};
let definition_body = (s, id) =>
  ask(
    ~covers=r => covered(CachedStatics.Body, id, r.definition_bodies, r),
    s,
    s =>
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
      ),
  );
let binding = (s, id) =>
  ask(
    ~covers=r => covered(CachedStatics.Binding, id, r.bindings, r),
    s,
    s =>
      related(
        s,
        () =>
          Option.bind(
            Statics.Map.lookup(id, s.info_map),
            ~f=Statics.Map.binding_site_of(s.info_map),
          ),
        r => Id.Map.find(r.bindings, id),
      ),
  );

let enclosing_let_of_binding = (~statics, ~binding_id) =>
  ask(
    ~covers=
      r => covered(CachedStatics.Definition, binding_id, r.definitions_of, r),
    statics,
    s =>
      related(
        s,
        () =>
          Statics.Map.enclosing_let_of_binding(
            ~statics=s.info_map,
            ~binding_id,
          ),
        r => Id.Map.find(r.definitions_of, binding_id),
      ),
  );
let local_sites = (s, id) =>
  Option.value_map(
    Statics.Map.lookup(id, s.info_map),
    ~default=[],
    ~f=Statics.Map.var_highlight_ids(s.info_map),
  );

let other_sites = (s, id) =>
  related(
    s,
    () => local_sites(s, id),
    r => Id.Map.find(r.sites, id) |> Option.value(~default=[]),
  );
let sort_of = (s, id) =>
  related(
    s,
    () => Option.map(Statics.Map.lookup(id, s.info_map), ~f=Info.sort_of),
    r => Id.Map.find(r.sorts, id),
  );
let sort = (s, id) =>
  ask(
    ~covers=r => covered(CachedStatics.Sort, id, r.sorts, r),
    s,
    s => sort_of(s, id),
  );
let display_sort = (s, id) =>
  display(Decoration, s, id) ? sort_of(s, id) : None;
let sites = (s, id) =>
  ask(~covers=r => Id.Map.mem(r.sites, id), s, s => other_sites(s, id));
let display_sites = (s, id) =>
  display(Decoration, s, id)
    ? List.filter(other_sites(s, id), ~f=display(Decoration, s)) : [];
let problems = s => ask(s, s => s.problems);
let marks = s =>
  switch (problems(s)) {
  | Current(_, p) => p
  | Pending(_)
  | Not_asked => {
      errors: [],
      warnings: [],
    }
  };
let projection = (s, id) =>
  ask(
    ~covers=r => covered(CachedStatics.Projection, id, r.projections, r),
    s,
    s => projected(s, id),
  );
let same = (s, t) =>
  phys_equal(s.info_map, t.info_map)
  && phys_equal(s.elaborated, t.elaborated)
  && phys_equal(s.relations, t.relations)
  && phys_equal(s.touched, t.touched)
  && Bool.equal(s.check_failed, t.check_failed)
  && Bool.equal(s.mark_grace, t.mark_grace)
  && Bool.equal(pending(s), pending(t));
let count = s => pending(s) ? 0 : Id.Map.length(s.info_map);

let pending_eval_ids = s =>
  pending(s)
    ? []
    : related(
        s,
        () => EvalWorklist.pending_ids(s.info_map),
        r => r.pending_eval,
      );
