open Alcotest;
open Haz3lcore;
open Language;

/* Ctx's lookups by name answer from an index kept beside the entries. They must
   answer exactly as a scan of the entries does: the same entry, not merely an
   equal one. */

/* The entries of a ctx in their order, those of each kind with the names they
   are scanned for: a name is written out once, not at each question. */
type entries = {
  tvars: list(Ctx.tvar_entry),
  written_tvars: list((string, Ctx.tvar_entry)),
  vars: list((string, Ctx.var_entry)),
  ctrs: list((string, Ctx.var_entry)),
  livelits: list((string, LivelitCtx.raw_livelit)),
  values: list((string, Ctx.value)),
};
let entries_of = (ctx: Ctx.t): entries => {
  let of_kind = f => List.filter_map(ctx.entries, ~f);
  let tvars =
    of_kind(
      fun
      | TVarEntry(v) => Some(v)
      /* Only this entry is of a type variable. */
      | _ => None,
    );
  {
    tvars,
    written_tvars: List.map(tvars, ~f=v => (TyVar.written(v.name), v)),
    vars:
      of_kind(
        fun
        | VarEntry(v) => Some((TyVar.written(v.name), v))
        /* Only this entry is of a variable. */
        | _ => None,
      ),
    ctrs:
      of_kind(
        fun
        | ConstructorEntry(v) => Some((TyVar.written(v.name), v))
        /* Only a constructor entry declares a constructor. */
        | _ => None,
      ),
    livelits:
      of_kind(
        fun
        | LivelitEntry(v) => Some((v.name, v))
        /* Only this entry is of a livelit. */
        | _ => None,
      ),
    values:
      of_kind(
        fun
        | VarEntry(v) => Some((TyVar.written(v.name), Ctx.Variable(v)))
        | ConstructorEntry(c) =>
          Some((TyVar.written(c.name), Constructor(c)))
        /* Any other entry is not of a term. */
        | _ => None,
      ),
  };
};

let scan = (named, name) =>
  List.find_map(named, ~f=((x, v)) =>
    String.equal(x, name) ? Some(v) : None
  );
let scan_all = (named, name) =>
  List.filter_map(named, ~f=((x, v)) =>
    String.equal(x, name) ? Some(v) : None
  );

let same = (a, b) =>
  switch (a, b) {
  | (None, None) => true
  | (Some(x), Some(y)) => phys_equal(x, y)
  | _ => false
  };

let entry_name: Ctx.entry => string =
  fun
  | VarEntry({ name, _ })
  | ConstructorEntry({ name, _ })
  | TVarEntry({ name, _ }) => TyVar.written(name)
  | TheoremEntry({ name, _ })
  | LivelitEntry({ name, _ }) => name;

/* Every ctx statics records for a program. */
let ctxs_of = (name, text): list(Ctx.t) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z) =>
    let MakeTerm.{ term, _ } = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let (info_map, _) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    Id.Map.data(info_map) |> List.map(~f=Info.ctx_of);
  };

let resolve = path =>
  List.find(
    [path, Filename.concat("../../..", path)],
    ~f=Stdlib.Sys.file_exists,
  )
  |> Option.value(~default=path);

let read_file = path => {
  let ic = Stdlib.open_in_bin(resolve(path));
  let s = Stdlib.really_input_string(ic, Stdlib.in_channel_length(ic));
  Stdlib.close_in(ic);
  s;
};

let same_value = (a: option(Ctx.value), b: option(Ctx.value)) =>
  switch (a, b) {
  | (Some(Variable(x)), Some(Variable(y)))
  | (Some(Constructor(x)), Some(Constructor(y))) => phys_equal(x, y)
  | (None, None) => true
  | (Some(Variable(_) | Constructor(_)) | None, _) => false
  };

let agree_on_tvar = (ctx: Ctx.t, entries, x: TyVar.t): bool => {
  let named = List.find(entries.tvars, ~f=v => TyVar.equal(v.name, x));
  let called = List.find(entries.tvars, ~f=v => TyVar.equal(v.in_term, x));
  same(Ctx.lookup_tvar(ctx, x), Option.map(named, ~f=v => v.kind))
  && Option.equal(
       Id.equal,
       Ctx.lookup_tvar_id(ctx, x),
       Option.map(named, ~f=v => v.id),
     )
  && Option.equal(
       Poly.equal,
       Ctx.lookup_tvar_typ_kind(ctx, x),
       Option.map(named, ~f=v => v.typ_kind),
     )
  && Option.equal(
       TyVar.equal,
       Ctx.lookup_in_term(ctx, x),
       Option.map(called, ~f=v => v.name),
     );
};

/* The two lookups are independent, even at identical spellings. */
let agree_on_root = (ctx: Ctx.t, entries, written: string): bool =>
  Option.equal(
    TyVar.equal,
    Ctx.lookup_tvar_as_written(ctx, written),
    scan(entries.written_tvars, written)
    |> Option.map(~f=(v: Ctx.tvar_entry) => v.name),
  )
  && Option.equal(
       TyVar.equal,
       Ctx.lookup_module_root(ctx, written)
       |> Option.map(~f=(v: Ctx.var_entry) => v.name),
       scan(entries.vars, written)
       |> Option.map(~f=(v: Ctx.var_entry) => v.name),
     );

let agree_on_name = (ctx: Ctx.t, entries, name: string): bool =>
  List.equal(
    phys_equal,
    Ctx.lookup_ctrs(ctx, name),
    scan_all(entries.ctrs, name),
  )
  && same(Ctx.lookup_var(ctx, name), scan(entries.vars, name))
  && same(Ctx.lookup_ctr(ctx, name), scan(entries.ctrs, name))
  && same(Ctx.lookup_livelit(ctx, name), scan(entries.livelits, name))
  && same_value(Ctx.lookup_value(ctx, name), scan(entries.values, name));

/* The names, and type variables, for which a lookup in ctx is not the scan:
   every one in the ctx is asked about, and some in no ctx. */
let disagreements = (ctx: Ctx.t): list(string) => {
  let entries = entries_of(ctx);
  let names =
    ["NoSuchName", "no_such_name", "T", "Html", "HTML", "Int"]
    @ List.map(ctx.entries, ~f=entry_name)
    |> List.dedup_and_sort(~compare=String.compare);
  let tvars =
    List.map(names, ~f=TyVar.of_written)
    @ List.concat_map(ctx.entries, ~f=e =>
        switch (e) {
        | TVarEntry({ name, in_term, _ }) => [name, in_term]
        | VarEntry({ name, _ }) => [name]
        | ConstructorEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => []
        }
      )
    |> List.dedup_and_sort(~compare=TyVar.compare);
  let rec type_scope = (entries: list(Ctx.entry)) =>
    switch (entries) {
    | []
    | [TVarEntry(_) | VarEntry(_), ..._] => entries
    | [ConstructorEntry(_) | TheoremEntry(_) | LivelitEntry(_), ...rest] =>
      type_scope(rest)
    };
  (
    phys_equal(Ctx.type_scope(ctx), type_scope(ctx.entries))
      ? [] : ["(type_scope)"]
  )
  @ List.filter(names, ~f=name => !agree_on_name(ctx, entries, name))
  @ (
    List.filter(tvars, ~f=x => !agree_on_tvar(ctx, entries, x))
    |> List.map(~f=TyVar.show)
  )
  /* Once for each spelling, which many type variables can share. */
  @ (
    List.map(tvars, ~f=TyVar.written)
    |> List.dedup_and_sort(~compare=String.compare)
    |> List.filter(~f=written => !agree_on_root(ctx, entries, written))
  );
};

let check_ctxs = (what, ctxs) => {
  check(bool, what ++ ": some ctxs", false, List.is_empty(ctxs));
  List.iteri(ctxs, ~f=(i, ctx) =>
    check(
      list(string),
      Printf.sprintf("%s: names looked up otherwise in ctx %d", what, i),
      [],
      disagreements(ctx),
    )
  );
};

/* --- Random contexts --- */

/* Few names, so that they shadow each other, within a kind and across. */
let gen_name = QCheck.Gen.oneof_list(["A", "B", "C", "x", "$y"]);
let gen_tyvar =
  QCheck.Gen.oneof_list(
    List.concat_map(["A", "B"], ~f=x =>
      [TyVar.of_written(x), TyVar_Util.renamed(x, 1)]
    ),
  );

let gen_entry: QCheck.Gen.t(Ctx.entry) =
  QCheck.Gen.(
    let atom = oneof_list([(Int: Atom.cls), Bool]) >|= Typ.fresh_atom;
    /* Values that may be modules and values that are not. */
    let typ = oneof([atom, return(Typ.fresh(Unknown(Internal)))]);
    let var = (name, typ): Ctx.var_entry => {
      name: TyVar.of_written(name),
      id: Id.mk(),
      typ,
      custom_statics: None,
      known: Known.nothing,
    };
    oneof_weighted([
      (3, map2((x, ty) => Ctx.VarEntry(var(x, ty)), gen_name, typ)),
      (
        2,
        map2(
          (name, truth) =>
            Ctx.TheoremEntry({
              name,
              id: Id.mk(),
              prop: IdTagged.FreshGrammar.Exp.bool(truth),
            }),
          gen_name,
          bool,
        ),
      ),
      (
        3,
        map2((c, ty) => Ctx.ConstructorEntry(var(c, ty)), gen_name, typ),
      ),
      (
        4,
        map3(
          (name, in_term, ty) =>
            Ctx.TVarEntry({
              name,
              in_term,
              id: Id.mk(),
              written_at: None,
              kind:
                switch (ty) {
                | Some(ty) => Singleton(ty)
                | None => TyVar.equal(name, in_term) ? Abstract : Called("A")
                },
              typ_kind: Type,
            }),
          gen_tyvar,
          gen_tyvar,
          option(typ),
        ),
      ),
      (
        1,
        map2(
          (livelit: LivelitCtx.raw_livelit, name) =>
            Ctx.LivelitEntry({
              ...livelit,
              name,
            }),
          oneof_list(Livelit.livelits),
          gen_name,
        ),
      ),
    ])
  );

let extend_all = (ctx: Ctx.t, entries: list(Ctx.entry)): Ctx.t =>
  List.fold(entries, ~init=ctx, ~f=Ctx.extend);

/* Each function of Ctx that makes a ctx from another, with what the entries of
   its result should be. */
let gen_step: QCheck.Gen.t((string, Ctx.t => (Ctx.t, list(Ctx.entry)))) =
  QCheck.Gen.(
    let some = list_size(0 -- 8, gen_entry);
    let same_entries = (what, f) => (
      what,
      (ctx: Ctx.t) => (f(ctx), ctx.entries),
    );
    oneof_weighted([
      (
        6,
        some
        >|= (
          es => (
            "extend",
            (ctx: Ctx.t) => (
              extend_all(ctx, es),
              List.rev(es) @ ctx.entries,
            ),
          )
        ),
      ),
      (
        1,
        return(
          same_entries("set_use_mode", Ctx.set_use_mode(_, Some(Float))),
        ),
      ),
      (
        1,
        return(
          same_entries("of_entries", ctx => Ctx.of_entries(ctx.entries)),
        ),
      ),
      (
        1,
        some
        >|= (
          es => (
            "added_bindings",
            ctx => (
              Ctx.added_bindings(extend_all(ctx, es), ctx),
              List.rev(es),
            ),
          )
        ),
      ),
      (
        2,
        map2(
          (es, onto) =>
            (
              "retail",
              (ctx: Ctx.t) => {
                let onto = extend_all(Ctx.empty, onto);
                (
                  Ctx.retail(~from=ctx, ~onto, extend_all(ctx, es))
                  |> Option.value_exn,
                  List.rev(es) @ onto.entries,
                );
              },
            ),
          some,
          some,
        ),
      ),
      /* These choose the entries they keep; that is not the index's. */
      (
        1,
        oneof_list([
          ("filter_shadowed", Ctx.filter_shadowed),
          ("filter $", Ctx.filter_stepper_filter_variables),
        ])
        >|= (
          ((what, f)) => (
            what,
            ctx => {
              let ctx = f(ctx);
              (ctx, ctx.entries);
            },
          )
        ),
      ),
    ])
  );

/* A scope can contain both a real $hole and an unfinished expression. */
let gen_co_ctx = bindings =>
  QCheck.Gen.(
    map2(
      (uses, has_hole) =>
        CoCtx.{
          uses,
          has_hole,
        },
      bindings,
      bool,
    )
  );

/* Compare the temporary index in CoCtx.union with reading off all uses
   of each name, including repeated names within a single input. */
let union_keeps_uses = {
  let cases =
    QCheck.Gen.(
      let use =
        map(
          cls =>
            CoCtx.{
              id: Id.mk(),
              expected_ty: Typ.fresh_atom(cls),
            },
          oneof_list([(Int: Atom.cls), Bool]),
        );
      let binding =
        pair(oneof([gen_name, pure("$hole")]), list_size(0 -- 3, use));
      list_size(0 -- 6, gen_co_ctx(list_size(0 -- 5, binding)))
    );
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "a co-context union keeps names and all their uses in order",
    QCheck.make(~print=QCheck.Print.list(CoCtx.show), cases),
    ctxs => {
      let bindings = List.concat_map(ctxs, ~f=(c: CoCtx.t) => c.uses);
      let names =
        List.map(bindings, ~f=fst)
        |> List.stable_dedup(~compare=String.compare)
        |> List.rev;
      let uses = name =>
        List.concat_map(bindings, ~f=((n, entries)) =>
          String.equal(name, n) ? entries : []
        );
      let merged = CoCtx.union(ctxs);
      Bool.equal(merged.has_hole, List.exists(ctxs, ~f=c => c.has_hole))
      && List.equal(String.equal, names, List.map(merged.uses, ~f=fst))
      && List.for_all(merged.uses, ~f=((n, entries)) =>
           List.equal(phys_equal, uses(n), entries)
         );
    },
  );
};

/* Every name of [extra] and [local] appears once, with an empty use list. */
let has_exact_program_names =
    (extra: CoCtx.t, local: CoCtx.t, result: CoCtx.t) => {
  let keys = List.map(result.uses, ~f=fst);
  let expected =
    List.map(extra.uses @ local.uses, ~f=fst) |> String.Set.of_list;
  Bool.equal(result.has_hole, extra.has_hole || local.has_hole)
  && List.length(keys) == Set.length(expected)
  && String.Set.equal(String.Set.of_list(keys), expected)
  && List.for_all(result.uses, ~f=((_, uses)) => List.is_empty(uses));
};

/* [prev] is physically a tail of [next]. */
let rec shares_tail = (prev, next): bool =>
  phys_equal(prev, next)
  || (
    switch (next) {
    | [] => false
    | [_, ...rest] => shares_tail(prev, rest)
    }
  );

let program_names_law = {
  let gen_names =
    gen_co_ctx(
      QCheck.Gen.(list_size(0 -- 5, map(name => (name, []), gen_name))),
    );
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "program_names keeps distinct keys and shares the tail while growing",
    QCheck.make(
      ~print=
        ((extra, steps)) =>
          String.concat(
            ~sep=" | ",
            List.map([extra, ...steps], ~f=CoCtx.show),
          ),
      QCheck.Gen.(pair(gen_names, list_size(1 -- 6, gen_names))),
    ),
    ((extra, steps)) => {
      let collect = CoCtx.program_names(extra);
      let rec check = (prev: option(CoCtx.t), steps) =>
        switch (steps) {
        | [] => true
        | [local, ...rest] =>
          let result = collect(local);
          let key_set = String.Set.of_list(List.map(result.uses, ~f=fst));
          let grew =
            Option.for_all(prev, ~f=p =>
              List.for_all(p.uses, ~f=((k, _)) => Set.mem(key_set, k))
            );
          has_exact_program_names(extra, local, result)
          && (
            !grew
            || Option.for_all(prev, ~f=p => shares_tail(p.uses, result.uses))
          )
          && check(Some(result), rest);
        };
      check(None, steps);
    },
  );
};

let random_ctxs =
  QuickAndSlow.law(
    ~quick=100,
    ~count=1000,
    "lookups in a ctx made in any way are scans of its entries",
    QCheck.make(
      ~print=
        ((_, steps)) => String.concat(~sep="; ", List.map(steps, ~f=fst)),
      QCheck.Gen.(
        pair(
          oneof_list_weighted([
            (9, Ctx.empty),
            (1, Builtins.ctx_init(Some(Int))),
          ]),
          list_size(1 -- 8, gen_step),
        )
      ),
    ),
    ((ctx, steps)) => {
      let _: Ctx.t =
        List.fold(
          steps,
          ~init=ctx,
          ~f=(ctx, (what, step)) => {
            let (ctx, entries) = step(ctx);
            if (!List.equal(phys_equal, ctx.entries, entries)) {
              QCheck.Test.fail_reportf("%s: other entries", what);
            };
            switch (disagreements(ctx)) {
            | [] => ()
            | names =>
              QCheck.Test.fail_reportf(
                "%s: looked up otherwise: %s",
                what,
                String.concat(~sep=", ", names),
              )
            };
            ctx;
          },
        );
      true;
    },
  );

/* --- Ctx.added_bindings: what was put in front of a ctx --- */

let var_entry = (name): Ctx.var_entry => {
  name: TyVar.of_written(name),
  id: Id.mk(),
  typ: Typ.fresh_atom(Int),
  custom_statics: None,
  known: Known.nothing,
};
let var = name => Ctx.VarEntry(var_entry(name));

let check_added = (what, expected, ~after, ~before) =>
  check(
    list(string),
    what,
    expected,
    List.map(Ctx.added_bindings(after, before).entries, ~f=entry_name),
  );

let added_bindings_tests = [
  test_case(
    "added_bindings: an extended ctx",
    `Quick,
    () => {
      let before = Builtins.ctx_init(Some(Int));
      let (x, y) = (var("x"), var("y"));
      let after = extend_all(before, [x, y]);
      check(
        bool,
        "the very entries, newest first",
        true,
        List.equal(
          phys_equal,
          Ctx.added_bindings(after, before).entries,
          [y, x],
        ),
      );
      check_added("nothing added", [], ~after=before, ~before);
    },
  ),
  /* Rebuilt, a ctx shares no list with the one it extended. */
  test_case(
    "added_bindings: a rebuilt ctx",
    `Quick,
    () => {
      let before = Builtins.ctx_init(Some(Int));
      let after = extend_all(before, [var("x"), var("y")]);
      let check_rebuilt = (what, rebuilt: Ctx.t) => {
        check(
          bool,
          what ++ ": shares no list",
          false,
          phys_equal(List.drop(rebuilt.entries, 2), before.entries),
        );
        check_added(what, ["y", "x"], ~after=rebuilt, ~before);
      };
      check_rebuilt(
        "of_entries",
        Ctx.of_entries(List.map(after.entries, ~f=Fn.id)),
      );
    },
  ),
  test_case(
    "added_bindings: the arguments swapped",
    `Quick,
    () => {
      let before = Builtins.ctx_init(Some(Int));
      let after = extend_all(before, [var("x"), var("y")]);
      check_added("nothing", [], ~after=before, ~before=after);
    },
  ),
  test_case("added_bindings: from the empty ctx", `Quick, () =>
    check_added(
      "both",
      ["y", "x"],
      ~after=extend_all(Ctx.empty, [var("x"), var("y")]),
      ~before=Ctx.empty,
    )
  ),
];

/* ~40 ctxs per program, spread across it: every name in each is looked
   up three ways, so all of a slide's thousands would be slow. */
let sample = ctxs => {
  let n = List.length(ctxs);
  let step = max(1, n / 40);
  List.filteri(ctxs, ~f=(i, _) => i mod step == 0);
};

let livelit_pair = () => {
  let livelit = List.hd_exn(Livelit.livelits);
  let copy = {
    ...livelit,
    expand: e => livelit.expand(e),
  };
  (livelit, copy);
};

/* Adding a livelit below any common bindings changes the context. */
let extra_livelit_differs = entries => {
  let (livelit, copy) = livelit_pair();
  let base = Ctx.extend(Ctx.empty, LivelitEntry(livelit));
  let more = Ctx.extend(base, LivelitEntry(copy));
  !Ctx.same_entries(extend_all(base, entries), extend_all(more, entries));
};

/* Changing a livelit still matters after extending both contexts alike. */
let different_livelits = entries => {
  let (livelit, copy) = livelit_pair();
  let extend = l =>
    extend_all(Ctx.extend(Ctx.empty, LivelitEntry(l)), entries);
  !Ctx.same_entries(extend(livelit), extend(copy));
};

let common_bindings =
  QCheck.make(
    ~print=es => String.concat(~sep=", ", List.map(es, ~f=entry_name)),
    QCheck.Gen.(list_size(0 -- 8, gen_entry)),
  );

let binding_law = QuickAndSlow.law(~quick=10, ~count=100);

let tests = (
  "Ctx.Index",
  random_ctxs
  @ binding_law(
      "an extra livelit below common bindings changes the context",
      common_bindings,
      extra_livelit_differs,
    )
  @ binding_law(
      "different livelits below common bindings change the context",
      common_bindings,
      different_livelits,
    )
  @ union_keeps_uses
  @ program_names_law
  @ [
    test_case(
      "A hole adds no name to the shared list used for incremental evaluation",
      `Quick,
      () => {
        let single = CoCtx.singleton("$hole", Id.mk(), Typ.fresh_atom(Int));
        let merged = CoCtx.union([single, CoCtx.hole]);
        check(bool, "same uses", true, phys_equal(single.uses, merged.uses));
        check(bool, "contains a hole", true, merged.has_hole);
      },
    ),
    test_case(
      "same_entries: equal extensions of a ctx, and no others",
      `Quick,
      () => {
        let ctx = Builtins.ctx_init(Some(Int));
        let x = var_entry("x");
        let y = var("$y");
        let same = (es, es') =>
          Ctx.same_entries(extend_all(ctx, es), extend_all(ctx, es'));
        let copy = {
          ...x,
          typ: Typ.with_term(x.typ, Typ.written_term(x.typ)),
        };
        check(bool, "nothing bound", true, same([], []));
        let (l, other) = livelit_pair();
        let with_livelit = l => [Ctx.LivelitEntry(l)];
        check(
          bool,
          "below a matching livelit",
          false,
          same([VarEntry(x), LivelitEntry(l)], [y, LivelitEntry(l)]),
        );
        check(
          bool,
          "same livelit",
          true,
          same(with_livelit(l), with_livelit(l)),
        );
        check(
          bool,
          "separate livelits",
          false,
          same(with_livelit(l), with_livelit(other)),
        );
        check(
          bool,
          "a copy of an entry",
          true,
          same([VarEntry(x), y], [VarEntry(copy), y]),
        );
        check(
          bool,
          "another order",
          false,
          same([VarEntry(x), y], [y, VarEntry(x)]),
        );
        check(
          bool,
          "one more",
          false,
          same([VarEntry(x)], [VarEntry(x), y]),
        );
        check(
          bool,
          "another binding of the name",
          false,
          same([VarEntry(x)], [var("x")]),
        );
      },
    ),
    test_case(
      "local and builtin types keep distinct sites through shadowing",
      `Quick,
      () => {
        let written = TyVar.of_written("Option");
        let bind = ctx => {
          let id = Id.mk();
          let name = TyVar.named_at(written, id);
          (
            name,
            Ctx.extend_tvar(
              ctx,
              {
                name,
                in_term: written,
                id,
                written_at: None,
                kind: Abstract,
                typ_kind: Type,
              },
            ),
          );
        };
        let (outer, ctx) = bind(Builtins.ctx_init(None));
        let (inner, ctx) = bind(ctx);
        let ctx =
          Ctx.extend(
            ctx,
            VarEntry({
              name: TyVar.of_written("x"),
              id: Id.mk(),
              typ: Typ.fresh_atom(Int),
              custom_statics: None,
              known: Known.nothing,
            }),
          );
        List.iter([written, outer, inner, TyVar.at("Option", Builtin)], ~f=x =>
          check(
            bool,
            "matches a scan of the context",
            true,
            agree_on_tvar(ctx, entries_of(ctx), x),
          )
        );
      },
    ),
    test_case("Probes slide: index is the scan", `Quick, () =>
      check_ctxs(
        "probes",
        sample(
          ctxs_of(
            "probes",
            read_file("hazel-programs/docs/reference/probes.hz"),
          ),
        ),
      )
    ),
    test_case("Tables left join slide: index is the scan", `Quick, () =>
      check_ctxs(
        "leftjoin",
        sample(
          ctxs_of(
            "leftjoin",
            read_file(
              "hazel-programs/docs/b2t2/table-api-constructors-leftjoin.hz",
            ),
          ),
        ),
      )
    ),
    /* User bindings that shadow builtin names, of each kind. */
    test_case("shadowed builtin names", `Quick, () =>
      check_ctxs(
        "shadowing",
        ctxs_of(
          "shadowing",
          "type HTML = Int in let Html = 1 in type Option = +Some(Int) +None in module Attr = { type T = Int } in let concat = 2 in Some(concat)",
        ),
      )
    ),
  ]
  @ added_bindings_tests,
);
