open Alcotest;
open Haz3lcore;
open Language;

/* Ctx's lookups by name answer from an index kept beside the entries. They must
   answer exactly as a scan of the entries does: the same entry, not merely an
   equal one. */

let scan_tvar = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.TVarEntry(v) when TyVar.equal(v.name, name) => Some(v.kind)
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_var = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.VarEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_ctr = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_ctrs = (ctx: Ctx.t, name) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      /* Only a constructor entry declares a constructor. */
      | _ => None,
    Ctx.entries(ctx),
  );

/* The first type variable for which [f] holds. */
let scan_tvar_entry = (ctx: Ctx.t, f): option(Ctx.tvar_entry) =>
  List.find_map(
    ~f=
      fun
      | Ctx.TVarEntry(v) when f(v) => Some(v)
      /* Only this entry is of a type variable. */
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_livelit = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.LivelitEntry(v) when String.equal(v.name, name) => Some(v)
      /* Only this entry is of a livelit. */
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_var_or_ctr = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.VarEntry(v) when String.equal(v.name, name) => Some(`Var(v))
      | ConstructorEntry(c) when String.equal(c.name, name) => Some(`Ctr(c))
      /* Any other entry has another name, or is not of a term. */
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_type_written = (ctx: Ctx.t, written) =>
  scan_tvar_entry(ctx, v => String.equal(TyVar.written(v.name), written))
  |> Option.map(~f=(v: Ctx.tvar_entry) => v.name);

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
  | LivelitEntry({ name, _ }) => name
  | TVarEntry({ name, _ }) => TyVar.written(name);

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

let same_var_or_ctr = (a, b) =>
  switch (a, b) {
  | (Some(`Var(x)), Some(`Var(y)))
  | (Some(`Ctr(x)), Some(`Ctr(y))) => phys_equal(x, y)
  | (None, None) => true
  | (Some(`Var(_) | `Ctr(_)) | None, _) => false
  };

let agree_on_tvar = (ctx: Ctx.t, x: TyVar.t): bool => {
  let named = scan_tvar_entry(ctx, v => TyVar.equal(v.name, x));
  let called = scan_tvar_entry(ctx, v => TyVar.equal(v.in_term, x));
  same(Ctx.lookup_tvar(ctx, x), scan_tvar(ctx, x))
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

let agree_on_name = (ctx: Ctx.t, name: string): bool =>
  List.equal(phys_equal, Ctx.lookup_ctrs(ctx, name), scan_ctrs(ctx, name))
  && same(Ctx.lookup_var(ctx, name), scan_var(ctx, name))
  && same(Ctx.lookup_ctr(ctx, name), scan_ctr(ctx, name))
  && same(Ctx.lookup_livelit(ctx, name), scan_livelit(ctx, name))
  && Option.equal(
       TyVar.equal,
       Ctx.newest_type_written(ctx, name),
       scan_type_written(ctx, name),
     )
  && same_var_or_ctr(
       Ctx.newest_var_or_ctr(ctx, name),
       scan_var_or_ctr(ctx, name),
     );

/* The names, and type variables, for which a lookup in ctx is not the scan:
   every one in the ctx is asked about, and some in no ctx. */
let disagreements = (ctx: Ctx.t): list(string) => {
  let names =
    ["NoSuchName", "no_such_name", "T", "Html", "HTML", "Int"]
    @ List.map(Ctx.entries(ctx), ~f=entry_name)
    |> List.dedup_and_sort(~compare=String.compare);
  let tvars =
    List.map(names, ~f=TyVar.of_written)
    @ List.concat_map(Ctx.entries(ctx), ~f=e =>
        switch (e) {
        | TVarEntry({ name, in_term, _ }) => [name, in_term]
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => []
        }
      )
    |> List.dedup_and_sort(~compare=TyVar.compare);
  List.filter(names, ~f=name => !agree_on_name(ctx, name))
  @ (
    List.filter(tvars, ~f=x => !agree_on_tvar(ctx, x))
    |> List.map(~f=TyVar.show)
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
    let typ = oneof_list([(Int: Atom.cls), Bool]) >|= Typ.fresh_atom;
    let var = (name, typ): Ctx.var_entry => {
      name,
      id: Id.mk(),
      typ,
      custom_statics: None,
    };
    oneof_weighted([
      (3, map2((x, ty) => Ctx.VarEntry(var(x, ty)), gen_name, typ)),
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
              kind:
                switch (ty) {
                | Some(ty) => Singleton(ty)
                | None => Abstract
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
  QCheck.Gen.
    /* Past Ctx's sixteen recent entries in one step, or in several. */
    (
      let some = list_size(0 -- 20, gen_entry);
      let same_entries = (what, f) => (
        what,
        (ctx: Ctx.t) => (f(ctx), Ctx.entries(ctx)),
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
                List.rev(es) @ Ctx.entries(ctx),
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
            same_entries("of_entries", ctx =>
              Ctx.of_entries(Ctx.entries(ctx))
            ),
          ),
        ),
        (
          1,
          some
          >|= (
            es => (
              "subtract_prefix",
              ctx => (
                Ctx.subtract_prefix(extend_all(ctx, es), ctx)
                |> Option.value_exn,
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
                    List.rev(es) @ Ctx.entries(onto),
                  );
                },
              ),
            some,
            some,
          ),
        ),
        /* Every other entry, or those from the third on, given a new type. */
        (
          2,
          oneof_list([i => i mod 2 == 0, i => i >= 2])
          >|= (
            chosen => (
              "retype",
              (ctx: Ctx.t) => {
                let asked = ref([]);
                let ty = Typ.fresh_atom(Float);
                let retyped =
                  Ctx.retype(
                    ctx,
                    ~init=0,
                    ~f=(i, e) => {
                      asked := [e, ...asked^];
                      (i + 1, chosen(i) ? Some(ty) : None);
                    },
                  );
                if (!
                      List.equal(
                        phys_equal,
                        List.rev(asked^),
                        Ctx.entries(ctx),
                      )) {
                  QCheck.Test.fail_report("retype: not asked in order");
                };
                List.iteri(
                  Ctx.entries(retyped),
                  ~f=(i, e) => {
                    let given = List.nth_exn(Ctx.entries(ctx), i);
                    let right =
                      switch (given) {
                      | VarEntry(v) when chosen(i) =>
                        Poly.equal(
                          e,
                          Ctx.VarEntry({
                            ...v,
                            typ: ty,
                          }),
                        )
                      | ConstructorEntry(c) when chosen(i) =>
                        Poly.equal(
                          e,
                          Ctx.ConstructorEntry({
                            ...c,
                            typ: ty,
                          }),
                        )
                      | TVarEntry({ kind: Singleton(_), _ } as v)
                          when chosen(i) =>
                        Poly.equal(
                          e,
                          Ctx.TVarEntry({
                            ...v,
                            kind: Singleton(ty),
                          }),
                        )
                      | VarEntry(_)
                      | ConstructorEntry(_)
                      | TVarEntry(_)
                      | LivelitEntry(_) => phys_equal(e, given)
                      };
                    if (!right) {
                      QCheck.Test.fail_reportf("retype: wrong entry %d", i);
                    };
                  },
                );
                (retyped, Ctx.entries(retyped));
              },
            )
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
                (ctx, Ctx.entries(ctx));
              },
            )
          ),
        ),
      ])
    );

let random_ctxs =
  QCheck.Test.make(
    ~name="lookups in a ctx made in any way are scans of its entries",
    ~count=1000,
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
            if (!List.equal(phys_equal, Ctx.entries(ctx), entries)) {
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

/* --- What was bound between a ctx and one that extends it --- */

let written_names = ["A", "B", "C", "x", "$y", "NoSuchName"];
let tvar_names =
  List.concat_map(written_names, ~f=x =>
    [TyVar.of_written(x), TyVar_Util.renamed(x, 1)]
  );

/* The names said to be bound since [before]: variables, then types. */
let bound_since = (~before, after): (list(string), list(string)) => (
  List.filter(written_names, ~f=Ctx.var_bound_since(~before, after)),
  List.filter(tvar_names, ~f=Ctx.type_bound_since(~before, after))
  |> List.map(~f=TyVar.show),
);

/* The names that some entries bind. */
let bound_by = (es: list(Ctx.entry)): (list(string), list(string)) => {
  let ctx = Ctx.of_entries(es);
  (
    List.filter(written_names, ~f=x => Option.is_some(scan_var(ctx, x))),
    List.filter(tvar_names, ~f=x => Option.is_some(scan_tvar(ctx, x)))
    |> List.map(~f=TyVar.show),
  );
};

let names = pair(list(string), list(string));

/* A name that [before] binds is bound since only if a later entry binds it. */
let random_bound_since =
  QCheck.Test.make(
    ~name="what is bound since a ctx is what its extension's entries bind",
    ~count=500,
    QCheck.make(
      QCheck.Gen.(
        pair(list_size(0 -- 40, gen_entry), list_size(0 -- 20, gen_entry))
      ),
    ),
    ((old, es)) => {
      let before = extend_all(Ctx.empty, old);
      let after = extend_all(before, es);
      Poly.equal(bound_since(~before, after), bound_by(es));
    },
  );

let random_exists_alias =
  QCheck.Test.make(
    ~name=
      "exists_alias asks of every alias's definition, and of no other type",
    ~count=500,
    QCheck.make(QCheck.Gen.(list_size(0 -- 6, gen_entry))),
    es => {
      let is_int = (ty: Typ.t) => Poly.equal(ty.term, Atom(Int));
      Bool.equal(
        Ctx.exists_alias(Ctx.of_entries(es), ~f=is_int),
        List.exists(es, ~f=e =>
          switch (e) {
          | Ctx.TVarEntry({ kind: Singleton(ty), _ }) => is_int(ty)
          | TVarEntry({ kind: Abstract, _ })
          | VarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => false
          }
        ),
      );
    },
  );

let var_entry = (name): Ctx.var_entry => {
  name,
  id: Id.mk(),
  typ: Typ.fresh_atom(Int),
  custom_statics: None,
};
let var = (name): Ctx.entry => VarEntry(var_entry(name));

let check_bound = (what, vars, ~after, ~before) =>
  check(names, what, (vars, []), bound_since(~before, after));

let between_tests = [
  QCheck_alcotest.to_alcotest(random_bound_since),
  QCheck_alcotest.to_alcotest(random_exists_alias),
  /* Rebuilt, a ctx shares no list with the one it extended. */
  test_case(
    "bound since: a rebuilt ctx",
    `Quick,
    () => {
      let before = Builtins.ctx_init(Some(Int));
      let after = extend_all(before, [var("x"), var("$y")]);
      let check_rebuilt = (what, rebuilt: Ctx.t) => {
        check(
          bool,
          what ++ ": shares no list",
          false,
          phys_equal(
            List.drop(Ctx.entries(rebuilt), 2),
            Ctx.entries(before),
          ),
        );
        check_bound(what, ["x", "$y"], ~after=rebuilt, ~before);
      };
      check_rebuilt(
        "of_entries",
        Ctx.of_entries(List.map(Ctx.entries(after), ~f=Fn.id)),
      );
      let ty = Typ.fresh_atom(Float);
      check_rebuilt(
        "retype",
        Ctx.retype(after, ~init=(), ~f=((), _) => ((), Some(ty))),
      );
    },
  ),
  test_case(
    "bound since: the ctxs swapped",
    `Quick,
    () => {
      let before = Builtins.ctx_init(Some(Int));
      let after = extend_all(before, [var("x"), var("$y")]);
      check_bound("nothing", [], ~after=before, ~before=after);
    },
  ),
  test_case(
    "same_entries: equal extensions of a ctx, and no others",
    `Quick,
    () => {
      /* Its livelits have functions in them, which cannot be compared: the
         entries that the two ctxs share are not gone through. */
      let ctx = Builtins.ctx_init(Some(Int));
      let x = var_entry("x");
      let y = var("$y");
      let same = (es, es') =>
        Ctx.same_entries(extend_all(ctx, es), extend_all(ctx, es'));
      let copy = {
        ...x,
        typ: {
          ...x.typ,
          term: x.typ.term,
        },
      };
      check(bool, "nothing bound", true, same([], []));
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
      /* Different extension lengths with a matching newest entry must not
         step into the shared tail (which may contain livelits with
         functions). */
      let livelit = List.hd_exn(Livelit.livelits);
      let livelit_copy = {
        ...livelit,
        expand: e => livelit.expand(e),
      };
      let with_livelit = Ctx.extend(ctx, Ctx.LivelitEntry(livelit));
      check(
        bool,
        "different lengths with matching newest entry and shared livelit",
        false,
        Ctx.same_entries(
          extend_all(with_livelit, [VarEntry(x)]),
          extend_all(
            with_livelit,
            [Ctx.LivelitEntry(livelit_copy), VarEntry(x)],
          ),
        ),
      );
      check(
        bool,
        "base vs one more livelit",
        false,
        Ctx.same_entries(
          with_livelit,
          Ctx.extend(with_livelit, Ctx.LivelitEntry(livelit_copy)),
        ),
      );
    },
  ),
];

/* ~40 ctxs per program, spread across it: every name in each is looked
   up three ways, so all of a slide's thousands would be slow. */
let sample = ctxs => {
  let n = List.length(ctxs);
  let step = max(1, n / 40);
  List.filteri(ctxs, ~f=(i, _) => i mod step == 0);
};

let tests = (
  "Ctx.Index",
  [
    QCheck_alcotest.to_alcotest(random_ctxs),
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
  @ between_tests,
);
