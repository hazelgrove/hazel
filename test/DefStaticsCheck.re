open Haz3lcore;
open Language;
open Poly;

/* how two infos for one id differ, if they do: type and expected type
   ([types]), elaboration, class, runtime free variables, probe targets,
   and for every sort the kinds of its marks, its warnings and the names
   its co_ctx (and a module item's scope_co_ctx) holds. not compared:
   [ctx], which divergences compares on a refreshed calc (a reused item
   keeps entries for names it doesn't use until read: DefStatics.refresh),
   and the marks' contents (types, ids) beyond their kinds, which shown_differs
   compares as they are shown */
let sorted = xs => List.dedup_and_sort(~compare=Poly.compare, xs);
let runtime = co =>
  sorted(List.filter(~f=IncrEval.is_runtime_dependency, CoCtx.names(co)));
/* an info's marks by kind, in Mark's priority order */
let mark_kinds = (i: Info.t): list(string) =>
  Info.marks_of(i)
  |> List.sort(~compare=Mark.compare)
  |> List.map(~f=Mark.Variants.to_name);
let differ_parts = (~types, a: Info.t, b: Info.t): option(string) =>
  switch (a, b) {
  | (InfoExp(a), InfoExp(b)) =>
    if (types && !Typ.fast_equal(a.syn_ty, b.syn_ty)) {
      Some(
        "type "
        ++ Typ.pretty_print(a.syn_ty)
        ++ " / "
        ++ Typ.pretty_print(b.syn_ty),
      );
    } else if (types && !Typ.fast_equal(a.elab_syn_ty, b.elab_syn_ty)) {
      Some(
        "elaborated type "
        ++ Typ.pretty_print(a.elab_syn_ty)
        ++ " / "
        ++ Typ.pretty_print(b.elab_syn_ty),
      );
    } else if (types && !Typ.fast_equal(a.ana, b.ana)) {
      Some(
        "expected type "
        ++ Typ.pretty_print(a.ana)
        ++ " / "
        ++ Typ.pretty_print(b.ana),
      );
    } else if (!Exp.fast_equal_with_annotations(a.elab_term, b.elab_term)) {
      Some("elaboration");
    } else if (a.cls != b.cls) {
      /* the inspector and ExplainThis read it */
      Some(
        "class " ++ Cls.show(a.cls) ++ " / " ++ Cls.show(b.cls),
      );
    } else if (runtime(a.co_ctx) != runtime(b.co_ctx)) {
      let names = co => String.concat(~sep=" ", runtime(co));
      Some(
        "free variables {"
        ++ names(a.co_ctx)
        ++ "} / {"
        ++ names(b.co_ctx)
        ++ "}",
      );
    } else if (!SubexpProbeTargets.equal(a.probe_targets, b.probe_targets)) {
      Some("probe targets");
    } else {
      None;
    }
  | (InfoPat(a), InfoPat(b)) =>
    if (types && !Typ.fast_equal(a.ty, b.ty)) {
      Some(
        "pattern type "
        ++ Typ.pretty_print(a.ty)
        ++ " / "
        ++ Typ.pretty_print(b.ty),
      );
    } else if (types && !Typ.fast_equal(a.ana, b.ana)) {
      Some(
        "pattern expected type "
        ++ Typ.pretty_print(a.ana)
        ++ " / "
        ++ Typ.pretty_print(b.ana),
      );
    } else {
      None;
    }
  | _ => Info.sort_of(a) == Info.sort_of(b) ? None : Some("sort")
  };

/* the names in an info's ctx, innermost first */
let ctx_names = (i: Info.t): list(string) =>
  List.map(~f=DefStatics.entry_name, Ctx.entries(Info.ctx_of(i)));

/* every name an info's co_ctx holds, "$hole" (a hole's use) included */
let co_names = (i: Info.t): option(list(string)) =>
  switch (i) {
  | InfoExp({ co_ctx, _ })
  | InfoPat({ co_ctx, _ })
  | InfoMod({ co_ctx, _ }) => Some(sorted(CoCtx.names(co_ctx)))
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => None
  };

/* a module item's scope: the members after it */
let scope_co_names = (i: Info.t): option(list(string)) =>
  switch (i) {
  | InfoMod({ scope_co_ctx, _ }) => Some(sorted(CoCtx.names(scope_co_ctx)))
  | InfoExp(_)
  | InfoPat(_)
  | InfoTyp(_)
  | InfoTPat(_)
  | InfoSig(_)
  | InfoMPat(_)
  | InfoDrv(_)
  | Secondary(_) => None
  };

let differ = (~types, a: Info.t, b: Info.t): option(string) =>
  switch (differ_parts(~types, a, b)) {
  | Some(d) => Some(d)
  | None =>
    let (ka, kb) = (mark_kinds(a), mark_kinds(b));
    let show = (what, xs, ys) =>
      Some(
        what
        ++ " ["
        ++ String.concat(~sep=" ", xs)
        ++ "] / ["
        ++ String.concat(~sep=" ", ys)
        ++ "]",
      );
    let warnings = i =>
      List.map(~f=Warning.show_list_item, Info.warnings_of(i));
    if (ka != kb) {
      show("marks", ka, kb);
    } else if (warnings(a) != warnings(b)) {
      show("warnings", warnings(a), warnings(b));
    } else {
      let names = (what, f) =>
        switch (f(a), f(b)) {
        | (Some(xs), Some(ys)) when xs != ys => show(what, xs, ys)
        | (Some(_), Some(_))
        | (None, _)
        | (_, None) => None
        };
      switch (names("co_ctx", co_names)) {
      | Some(d) => Some(d)
      | None => names("scope_co_ctx", scope_co_names)
      };
    };
  };

/* the types an info tells of, as they are called where it is. An unknown type
   shows as `?`, whatever it is made of */
let shown = (i: Info.t): list(Typ.t) =>
  List.map(Info.types_of(i), ~f=ty =>
    Naming.called_here(Info.ctx_of(i), ty)
    |> Typ.map_term(~f_typ=(continue, ty) =>
         switch (Typ.term_of(ty)) {
         | Unknown(_) => Typ.temp(Unknown(Internal))
         | _ => continue(ty)
         }
       )
  );

/* how what [got] shows differs from what [reference] does, if it does: with
   [exactly], in any name; else in a name that [reference]'s ctx has for
   something else, or for nothing */
let shown_differs =
    (~exactly, reference: Info.t, got: Info.t): option(string) => {
  let ctx = Info.ctx_of(reference);
  let here = Info.ctx_of(got);
  let reads = (ctx, x) =>
    Option.exists(Typ.read_in(ctx, x), ~f=TyVar.equal(x));
  let misread = ty =>
    List.find(Typ.free_vars(ty), ~f=x => reads(here, x) && !reads(ctx, x));
  let types = shown(got);
  switch (
    List.find_map(types, ~f=ty => Option.map(misread(ty), ~f=x => (x, ty)))
  ) {
  | Some((x, ty)) =>
    Some(
      "shows "
      ++ Typ.pretty_print(ty)
      ++ ", where "
      ++ TyVar.written(x)
      ++ " is another there",
    )
  | None when exactly =>
    let texts = List.map(~f=Typ.pretty_print);
    let (a, b) = (texts(shown(reference)), texts(types));
    let show = String.concat(~sep=", ");
    a == b ? None : Some("shows " ++ show(a) ++ " / " ++ show(b));
  | None => None
  };
};

let rec dedup_adjacent = (ids: list(Id.t)): list(Id.t) =>
  switch (ids) {
  | [x, y, ...rest] when Id.equal(x, y) => dedup_adjacent([y, ...rest])
  | [x, ...rest] => [x, ...dedup_adjacent(rest)]
  | [] => []
  };

/* a binding form's parts, which say what its body is */
let parts = (e: Exp.t): list(Id.t) =>
  switch (e.term) {
  | Let(p, d, b) => [Pat.rep_id(p), Exp.rep_id(d), Exp.rep_id(b)]
  | TyAlias(tp, ty, b) => [TPat.rep_id(tp), Typ.rep_id(ty), Exp.rep_id(b)]
  | ModuleExp(mp, d, b) => [MPat.rep_id(mp), Exp.rep_id(d), Exp.rep_id(b)]
  | Seq(e, b) => [Exp.rep_id(e), Exp.rep_id(b)]
  | Filter(_, b) => [Exp.rep_id(b)]
  | _ => []
  };

/* how [a]'s and [b]'s places in their programs differ, if they do: all
   their ancestors (Info.ancestors) and a binding form's parts, both
   among [own]'s ids when given. a monolithic analysis lists the id of a
   `module` binding twice above its body: adjacent repeats count once */
let place_differs =
    (~own=?, ~a_map, a: Info.t, ~b_map, b: Info.t): option(string) => {
  let mine = ids =>
    switch (own) {
    | Some(own) => List.filter(~f=id => Stdlib.Hashtbl.mem(own, id), ids)
    | None => ids
    };
  let ancestors = (map, i) =>
    dedup_adjacent(mine(Info.ancestors(~info_map=map, i)));
  let parts_of = (i: Info.t) =>
    switch (i) {
    | InfoExp({ user_term, _ }) => mine(parts(user_term))
    | _ => []
    };
  let show = ids =>
    "[" ++ String.concat(~sep=" ", List.map(~f=Id.str8, ids)) ++ "]";
  let (aa, ba) = (ancestors(a_map, a), ancestors(b_map, b));
  let (ap, bp) = (parts_of(a), parts_of(b));
  if (aa != ba) {
    Some("ancestors " ++ show(aa) ++ " / " ++ show(ba));
  } else if (ap != bp) {
    Some("parts " ++ show(ap) ++ " / " ++ show(bp));
  } else {
    None;
  };
};

/* how [t] differs from a cold calc and from monolithic statics: error and
   warning ids, and per id the info (differ) and place in the program;
   from the cold calc, also its items and their exports */
let divergences = (~settings, ~cold=true, t: DefStatics.t): list(string) => {
  let analyzed = DefStatics.last_analyzed^;
  let cold =
    cold
      ? Some(DefStatics.calc(~settings, ~probe_ids=t.probe_ids, t.term))
      : None;
  /* every item reused in a stale ctx analyzed afresh, as reading it does
     (DefStatics.refresh): its infos' ctx are compared from this */
  let rec has_stale = (it: DefStatics.item) =>
    DefStatics.ctx_stale(it) || List.exists(~f=has_stale, it.d_members);
  let fresh =
    List.exists(~f=has_stale, t.items)
      ? DefStatics.calc(
          ~settings,
          ~prev=t,
          ~probe_ids=t.probe_ids,
          ~refresh=has_stale,
          t.term,
        )
      : t;
  DefStatics.last_analyzed := analyzed;
  let (mono, _) =
    Statics.mk_unmemoized(
      ~probe_ids=t.probe_ids,
      settings,
      DefStatics.ctx0,
      t.term,
    );
  /* monolithic lowering mints ids of its own each run, and a Mod
     root's wrapper id has no tile */
  let own = Stdlib.Hashtbl.create(1024);
  let grab = (cont, x) => {
    List.iter(
      ~f=id => Stdlib.Hashtbl.replace(own, id, ()),
      IdTagged.ids(x),
    );
    cont(x);
  };
  ignore(
    Exp.map_term(
      ~f_exp=grab,
      ~f_pat=grab,
      ~f_typ=grab,
      ~f_tpat=grab,
      ~f_rul=grab,
      ~f_mod=grab,
      ~f_sig=grab,
      ~f_mpat=grab,
      t.term,
    ),
  );
  switch (t.term.term) {
  | Module(_) => Stdlib.Hashtbl.remove(own, Exp.rep_id(t.term))
  | _ => ()
  };
  let out = ref([]);
  let note = s => out := [s, ...out^];
  let ids = (what, reference, got) => {
    /* statics mints ids for terms it builds (labels filled into a tuple
       against a labeled type), new each run: those count, not match */
    let mine = List.filter(~f=id => Stdlib.Hashtbl.mem(own, id));
    let minted = xs =>
      List.length(sorted(xs)) - List.length(sorted(mine(xs)));
    if (minted(reference) != minted(got)) {
      note(
        what
        ++ ": "
        ++ string_of_int(minted(reference))
        ++ " on minted ids, "
        ++ string_of_int(minted(got))
        ++ " here",
      );
    };
    let (r, g) = (sorted(mine(reference)), sorted(mine(got)));
    let only = (xs, ys) =>
      List.filter(~f=x => !List.mem(ys, x, ~equal=Poly.equal), xs)
      |> List.map(~f=id =>
           switch (Id.Map.find(mono, id)) {
           | Some(i) => Cls.show(Info.cls_of(i))
           | None => Id.show(id)
           }
         )
      |> String.concat(~sep=", ");
    if (r != g) {
      note(
        what
        ++ ": missing ["
        ++ only(r, g)
        ++ "] extra ["
        ++ only(g, r)
        ++ "]",
      );
    };
  };
  /* items and members by id, each with its exports' names, in order */
  let rec shape = items =>
    List.concat_map(
      ~f=
        (it: DefStatics.item) =>
          [
            Id.show(it.d_id)
            ++ " exports "
            ++ String.concat(
                 ~sep=" ",
                 List.map(~f=DefStatics.entry_name, it.d_exports),
               ),
            ...shape(it.d_members),
          ],
      items,
    );
  Option.iter(
    cold,
    ~f=(cold: DefStatics.t) => {
      let rec first_diff = (xs, ys) =>
        switch (xs, ys) {
        | ([], []) => ()
        | ([x, ...xs], [y, ...ys]) when x == y => first_diff(xs, ys)
        | ([x, ..._], _) => note("item " ++ x ++ " differs from cold")
        | ([], [y, ..._]) => note("item " ++ y ++ " missing")
        };
      first_diff(shape(t.items), shape(cold.items));
      ids(
        "error ids vs cold",
        DefStatics.all_error_ids(cold),
        DefStatics.all_error_ids(t),
      );
      ids(
        "warning ids vs cold",
        DefStatics.all_warning_ids(cold),
        DefStatics.all_warning_ids(t),
      );
    },
  );
  if (List.exists(~f=has_stale, fresh.items)) {
    note("a stale ctx after refreshing");
  };
  ids(
    "error ids vs monolithic",
    Statics.Map.error_ids(mono),
    DefStatics.all_error_ids(t),
  );
  ids(
    "warning ids vs monolithic",
    Statics.Map.warning_ids(mono),
    DefStatics.all_warning_ids(t),
  );
  Id.Map.iteri(mono, ~f=(~key as id, ~data as m) =>
    if (Stdlib.Hashtbl.mem(own, id)) {
      let at = what =>
        note(
          what ++ " at " ++ Cls.show(Info.cls_of(m)) ++ " " ++ Id.show(id),
        );
      switch (
        Id.Map.find(t.merged, id),
        Option.map(cold, ~f=(c: DefStatics.t) => Id.Map.find(c.merged, id)),
      ) {
      | (None, _) => at("no info")
      | (Some(got), c) =>
        Option.iter(differ(~types=true, m, got), ~f=d =>
          at(d ++ " vs monolithic")
        );
        Option.iter(shown_differs(~exactly=false, m, got), ~f=d =>
          at(d ++ " vs monolithic")
        );
        Option.iter(Id.Map.find(fresh.merged, id), ~f=f =>
          Option.iter(shown_differs(~exactly=true, m, f), ~f=d =>
            at(d ++ " vs monolithic, refreshed")
          )
        );
        Option.iter(
          place_differs(~own, ~a_map=mono, m, ~b_map=t.merged, got), ~f=d =>
          at(d ++ " vs monolithic")
        );
        switch (Id.Map.find(fresh.merged, id)) {
        | Some(f) when ctx_names(f) != ctx_names(m) =>
          at(
            "ctx ["
            ++ String.concat(~sep=" ", ctx_names(m))
            ++ "] / ["
            ++ String.concat(~sep=" ", ctx_names(f))
            ++ "] vs monolithic",
          )
        | Some(_)
        | None => ()
        };
        switch (c) {
        | None => ()
        | Some(None) => at("no cold info")
        | Some(Some(c)) =>
          Option.iter(differ(~types=true, c, got), ~f=d =>
            at(d ++ " vs cold")
          );
          Option.iter(
            place_differs(
              ~a_map=Option.value_exn(cold).merged,
              c,
              ~b_map=t.merged,
              got,
            ),
            ~f=d =>
            at(d ++ " vs cold")
          );
        };
      };
    }
  );
  List.rev(out^);
};

/* the ids of everything written in a term */
let ids_in = (term: Exp.t): Stdlib.Hashtbl.t(Id.t, unit) => {
  let own = Stdlib.Hashtbl.create(256);
  let grab = (cont, x) => {
    List.iter(
      ~f=id => Stdlib.Hashtbl.replace(own, id, ()),
      IdTagged.ids(x),
    );
    cont(x);
  };
  ignore(
    Exp.map_term(
      ~f_exp=grab,
      ~f_pat=grab,
      ~f_typ=grab,
      ~f_tpat=grab,
      ~f_rul=grab,
      ~f_mod=grab,
      ~f_sig=grab,
      ~f_mpat=grab,
      term,
    ),
  );
  own;
};

/* how [t] differs from a cold calc of its term: the merged map by key,
   every item's map (members included) by its keys and, where the item
   is new since [prev], its infos; and the items' aggregates */
let delta_diffs = (~settings, ~prev=?, t: DefStatics.t): list(string) => {
  let analyzed = DefStatics.last_analyzed^;
  let cold = DefStatics.calc(~settings, ~probe_ids=t.probe_ids, t.term);
  DefStatics.last_analyzed := analyzed;
  let out = ref([]);
  let note = s => out := [s, ...out^];
  let cls = i => Cls.show(Info.cls_of(i));
  let written = ids_in(t.term);
  let by_name = List.sort(~compare=String.compare);
  let same = (what, show, a, b) =>
    if (a != b) {
      note(what ++ ": " ++ show(b) ++ " / " ++ show(a));
    };
  let names = String.concat(~sep=" ");
  /* [places]: the merged map, whose roots read as in the whole program
     (an item's own map holds its hollow analysis) */
  let maps =
      (
        ~infos=true,
        ~places=false,
        what,
        got: Statics.Map.t,
        want: Statics.Map.t,
      ) => {
    let n = ref(0);
    let at = (id, s) => {
      incr(n);
      if (n^ <= 3) {
        note(what ++ ": " ++ s ++ " " ++ Id.str8(id));
      };
    };
    /* the labels a check gives a tuple are new terms in each check: those
       in one map only are compared by what they are */
    let (got_made, want_made) = (ref([]), ref([]));
    let made = (id, into, i) => {
      let made = !Stdlib.Hashtbl.mem(written, id);
      if (made) {
        into := [cls(i), ...into^];
      };
      made;
    };
    ignore(
      Id.Map.merge(
        got,
        want,
        ~f=(~key as id, change) => {
          switch (change) {
          | `Both(g, w) when infos =>
            Option.iter(differ(~types=true, w, g), ~f=d =>
              at(id, d ++ " at " ++ cls(w))
            );
            if (places) {
              Option.iter(place_differs(~a_map=want, w, ~b_map=got, g), ~f=d =>
                at(id, d ++ " at " ++ cls(w))
              );
            };
          | `Both(_) => ()
          | `Left(g) when made(id, got_made, g) => ()
          | `Right(w) when made(id, want_made, w) => ()
          | `Left(g) => at(id, "stale " ++ cls(g))
          | `Right(w) => at(id, "missing " ++ cls(w))
          };
          None;
        },
      ),
    );
    same(
      what ++ ": terms made",
      names,
      by_name(got_made^),
      by_name(want_made^),
    );
    if (n^ > 3) {
      note(what ++ ": " ++ string_of_int(n^) ++ " keys in all");
    };
  };
  /* of a term made by the check, that there is one */
  let ids = xs =>
    List.sort(
      ~compare=Poly.compare,
      List.map(xs, ~f=id =>
        Stdlib.Hashtbl.mem(written, id) ? Id.str8(id) : "made"
      ),
    );
  maps(~places=true, "merged", t.merged, cold.merged);
  same(
    "errors",
    names,
    ids(DefStatics.all_error_ids(t)),
    ids(DefStatics.all_error_ids(cold)),
  );
  same(
    "warnings",
    names,
    ids(DefStatics.all_warning_ids(t)),
    ids(DefStatics.all_warning_ids(cold)),
  );
  /* maps the last step had, already compared then */
  let seen = Stdlib.Hashtbl.create(64);
  let rec remember = (items: list(DefStatics.item)) =>
    List.iter(
      ~f=
        (it: DefStatics.item) => {
          Stdlib.Hashtbl.replace(seen, Id.to_string(it.d_id), it.d_map);
          remember(it.d_members);
        },
      items,
    );
  Option.iter(prev, ~f=(p: DefStatics.t) => remember(p.items));
  let fresh = (it: DefStatics.item) =>
    switch (Stdlib.Hashtbl.find_opt(seen, Id.to_string(it.d_id))) {
    | Some(m) => !phys_equal(m, it.d_map)
    | None => true
    };
  let rec items = (path, got: list(DefStatics.item), want) =>
    if (List.length(got) != List.length(want)) {
      note(path ++ ": item count");
    } else {
      List.iter2_exn(
        got,
        want,
        ~f=(g: DefStatics.item, w: DefStatics.item) => {
          let at = path ++ "/" ++ Id.str8(w.d_id);
          if (g.d_id != w.d_id) {
            note(at ++ ": id " ++ Id.str8(g.d_id));
          } else {
            maps(~infos=fresh(g), at, g.d_map, w.d_map);
            same(
              at ++ " errors",
              names,
              ids(g.d_error_ids),
              ids(w.d_error_ids),
            );
            same(
              at ++ " warnings",
              names,
              ids(g.d_warning_ids),
              ids(w.d_warning_ids),
            );
            same(at ++ " free", names, g.d_free, w.d_free);
            let asked = (it: DefStatics.item) =>
              sorted(
                List.map(~f=Ctx.show_question, Ctx.questions(it.d_reads)),
              );
            same(at ++ " reads", names, asked(g), asked(w));
            same(
              at ++ " exports",
              names,
              List.map(~f=DefStatics.entry_name, g.d_exports),
              List.map(~f=DefStatics.entry_name, w.d_exports),
            );
            items(at, g.d_members, w.d_members);
          };
        },
      );
    };
  items("", t.items, cold.items);
  List.rev(out^);
};

/* installed by the test runner: calc_auto results of up to [cap] infos
   are checked against monolithic statics, raising on divergence */
let cap = 3000;

exception Divergence(list(string));

let install = () =>
  DefStatics.after_calc :=
    Some(
      (settings, t: DefStatics.t) =>
        if (Id.Map.length(t.merged) <= cap) {
          switch (divergences(~settings, ~cold=false, t)) {
          | [] => ()
          | ds => raise(Divergence(ds))
          };
        },
    );

/* [f] with the check installed, whether or not the runner installed it
   (a quick run doesn't): for tests whose assertion the check is */
let armed = (f: unit => unit, ()): unit => {
  let saved = DefStatics.after_calc^;
  install();
  Fun.protect(~finally=() => DefStatics.after_calc := saved, f);
};
