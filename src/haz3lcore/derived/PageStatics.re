open Language;

/* Track pieces edited since the last completed check so stale decorations
   are hidden on touched tokens while untouched definitions (including
   untouched members inside modules) keep their marks and highlights.
   Compares segments directly, without ItemSpans. */
module Touched = {
  module IdTbl = Stdlib.Hashtbl.Make(Id);

  type lookup =
    | Scan(list(Id.t), int, int)
    | Indexed(IdTbl.t(unit));

  type index = {
    slices: Id.Map.t(list(Segment.t)),
    hidden: Lazy.t(ref(lookup)),
  };

  let mem_index = (t, id) => {
    let lookup = Lazy.force(t.hidden);
    switch (lookup^) {
    | Indexed(ids) => IdTbl.mem(ids, id)
    | Scan(all, size, left) =>
      let rec search = (xs, remaining) =>
        switch (xs) {
        | [] =>
          lookup := Scan(all, size, remaining);
          false;
        | _ when Int.equal(remaining, 0) =>
          let ids = IdTbl.create(size);
          List.iter(all, ~f=id => IdTbl.replace(ids, id, ()));
          lookup := Indexed(ids);
          IdTbl.mem(ids, id);
        | [x, ..._] when Id.equal(x, id) =>
          lookup := Scan(all, size, remaining - 1);
          true;
        | [_, ...xs] => search(xs, remaining - 1)
        };
      search(all, left);
    };
  };

  let of_slices = slices => {
    slices,
    hidden:
      lazy({
        let all =
          Id.Map.fold(slices, ~init=[], ~f=(~key, ~data, acc) =>
            switch (data) {
            | [] => [key, ...acc]
            | _ =>
              List.fold(data, ~init=acc, ~f=(acc, seg) =>
                List.append(Segment.IDs.all(seg), acc)
              )
            }
          );
        let size = List.length(all);
        ref(Scan(all, size, 2 * size));
      }),
  };

  let add = (t, id, seg) => {
    let old = Id.Map.find(t.slices, id);
    let slices = Option.value(old, ~default=[]);
    switch (seg) {
    | [] when Option.is_some(old) => t
    | [] => of_slices(Id.Map.set(t.slices, ~key=id, ~data=[]))
    | _ when List.exists(slices, ~f=Segment.ptr_eq(seg)) => t
    | _ => of_slices(Id.Map.set(t.slices, ~key=id, ~data=[seg, ...slices]))
    };
  };

  let same_piece = (a: Piece.t, b: Piece.t) =>
    phys_equal(a, b) || Poly.equal(a, b);

  let same_pieces = (a: Segment.t, b: Segment.t) =>
    Segment.ptr_eq(a, b) || List.equal(same_piece, a, b);

  let replaced = (ids, old, now) => {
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
    visit(now, p => Hashtbl.add_multi(present, ~key=Piece.id(p), ~data=p));
    let result = ref(ids);
    visit(
      old,
      p => {
        let id = Piece.id(p);
        if (!List.exists(Hashtbl.find_multi(present, id), ~f=same_piece(p))) {
          result := add(result^, id, []);
        };
      },
    );
    result^;
  };

  let rec changed = (ids, old, now) =>
    if (phys_equal(old, now)) {
      ids;
    } else {
      switch (old, now) {
      | ([], _) => ids
      | (_, []) => add(ids, Piece.id(List.hd_exn(old)), old)
      | ([a, ...xs], [b, ...ys]) when same_piece(a, b) =>
        changed(ids, xs, ys)
      | ([p, ...xs], [q, ...ys]) when same_pieces(xs, ys) =>
        let ids = add(ids, Piece.id(p), []);
        switch (p, q) {
        | (Tile(a), Tile(b))
            when
              Id.equal(a.id, b.id)
              && Poly.equal(a.form, b.form)
              && Sort.equal(a.sort, b.sort)
              && List.equal(Int.equal, a.shards, b.shards)
              && List.length(a.children) == List.length(b.children) =>
          List.fold2_exn(a.children, b.children, ~init=ids, ~f=changed)
        | (Tile({ children: [_, ..._], _ }), _) =>
          replaced(ids, [p], [q])
        | (Tile(_) | Secondary(_) | Grout(_) | Projector(_), _) => ids
        };
      | _ => replaced(ids, old, now)
      };
    };

  type t = {
    candidates: index,
    mutable exact: index,
    mutable pending: list((Segment.t, Segment.t)),
  };

  let empty = {
    candidates: of_slices(Id.Map.empty),
    exact: of_slices(Id.Map.empty),
    pending: [],
  };

  let mem = (t, id) =>
    if (mem_index(t.candidates, id)) {
      if (!List.is_empty(t.pending)) {
        t.exact =
          List.fold(t.pending, ~init=t.exact, ~f=(ids, (old, now)) =>
            changed(ids, old, now)
          );
        t.pending = [];
      };
      mem_index(t.exact, id);
    } else {
      false;
    };

  let change = (t, old, now) =>
    switch (old) {
    | [] => t
    | [first, ..._] => {
        candidates: add(t.candidates, Piece.id(first), old),
        exact: t.exact,
        pending: [(old, now), ...t.pending],
      }
    };
};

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
  touched: option(Touched.t),
};

let of_cache = (s: CachedStatics.t): t => {
  let pending = Option.is_some(s.catch_up);
  {
    revision: 0,
    requested: pending ? 1 : 0,
    info_map: s.info_map,
    elaborated: s.elaborated,
    completion: s.completion,
    problems: {
      errors: s.error_ids,
      warnings: s.warning_ids,
    },
    touched: None,
  };
};

let defer = (~touched=?, s: t): t => {
  ...s,
  requested: s.requested + 1,
  touched: Option.first_some(touched, s.touched),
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
  problems: {
    errors: Statics.Map.error_ids(info_map),
    warnings: Statics.Map.warning_ids(info_map),
  },
};

let ask = (s, f) =>
  pending(s) ? Pending(s.requested) : Current(s.revision, f(s));

let completion = s => ask(s, s => s.completion);

let touched = (~previous=Touched.empty, z: Zipper.t, s: CachedStatics.t) =>
  Option.map(s.completion, ~f=checked =>
    Touched.change(previous, checked.source, MakeTerm.semantic_source(z))
  );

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
    | Decoration => Option.exists(s.touched, ~f=ids => !Touched.mem(ids, id))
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
  Option.value_map(Statics.Map.lookup(id, s.info_map), ~default=[], ~f=info =>
    Option.value_map(
      Statics.Map.indicated_name(s.info_map, info), ~default=[], ~f=indicated =>
      Statics.Map.var_highlight_ids(s.info_map, indicated)
      |> List.filter(~f=id' => !Id.equal(id', Info.id_of(indicated)))
    )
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
