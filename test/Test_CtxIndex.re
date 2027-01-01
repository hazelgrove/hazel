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
    ctx.entries,
  );

let scan_var = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.VarEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    ctx.entries,
  );

let scan_ctr = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      | _ => None,
    ctx.entries,
  );

let scan_ctrs = (ctx: Ctx.t, name) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v) when String.equal(v.name, name) => Some(v)
      /* Only a constructor entry declares a constructor. */
      | _ => None,
    ctx.entries,
  );

/* The first type variable for which [f] holds. */
let scan_tvar_entry = (ctx: Ctx.t, f): option(Ctx.tvar_entry) =>
  List.find_map(
    ~f=
      fun
      | Ctx.TVarEntry(v) when f(v) => Some(v)
      /* Only this entry is of a type variable. */
      | _ => None,
    ctx.entries,
  );

let scan_livelit = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.LivelitEntry(v) when String.equal(v.name, name) => Some(v)
      /* Only this entry is of a livelit. */
      | _ => None,
    ctx.entries,
  );

let scan_value = (ctx: Ctx.t, name): option(Ctx.value) =>
  List.find_map(
    ~f=
      fun
      | Ctx.VarEntry(v) when String.equal(v.name, name) =>
        Some(Ctx.Variable(v))
      | ConstructorEntry(c) when String.equal(c.name, name) =>
        Some(Constructor(c))
      /* Any other entry has another name, or is not of a term. */
      | _ => None,
    ctx.entries,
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
  | LivelitEntry({ name, _ })
  | TheoremEntry({ name, _ }) => name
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

let same_value = (a: option(Ctx.value), b: option(Ctx.value)) =>
  switch (a, b) {
  | (Some(Variable(x)), Some(Variable(y)))
  | (Some(Constructor(x)), Some(Constructor(y))) => phys_equal(x, y)
  | (None, None) => true
  | (Some(Variable(_) | Constructor(_)) | None, _) => false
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
  && same_value(Ctx.lookup_value(ctx, name), scan_value(ctx, name));

/* The names, and type variables, for which a lookup in ctx is not the scan:
   every one in the ctx is asked about, and some in no ctx. */
let disagreements = (ctx: Ctx.t): list(string) => {
  let names =
    ["NoSuchName", "no_such_name", "T", "Html", "HTML", "Int"]
    @ List.map(ctx.entries, ~f=entry_name)
    |> List.dedup_and_sort(~compare=String.compare);
  let tvars =
    List.map(names, ~f=TyVar.of_written)
    @ List.concat_map(ctx.entries, ~f=e =>
        switch (e) {
        | TVarEntry({ name, in_term, _ }) => [name, in_term]
        | VarEntry(_)
        | ConstructorEntry(_)
        | TheoremEntry(_)
        | LivelitEntry(_) => []
        }
      )
    |> List.dedup_and_sort(~compare=TyVar.compare);
  let rec type_scope = (entries: list(Ctx.entry)) =>
    switch (entries) {
    | []
    | [TVarEntry(_) | ConstructorEntry(_), ..._] => entries
    | [VarEntry({ name, _ }), ..._] when Token.is_ctr(name) => entries
    | [VarEntry(_) | TheoremEntry(_) | LivelitEntry(_), ...rest] =>
      type_scope(rest)
    };
  (
    phys_equal(Ctx.type_scope(ctx), type_scope(ctx.entries))
      ? [] : ["(type_scope)"]
  )
  @ List.filter(names, ~f=name => !agree_on_name(ctx, name))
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
              if (!List.equal(phys_equal, List.rev(asked^), ctx.entries)) {
                QCheck.Test.fail_report("retype: not asked in order");
              };
              List.iteri(
                retyped.entries,
                ~f=(i, e) => {
                  let given = List.nth_exn(ctx.entries, i);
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
                    | TheoremEntry(_)
                    | LivelitEntry(_) => phys_equal(e, given)
                    };
                  if (!right) {
                    QCheck.Test.fail_reportf("retype: wrong entry %d", i);
                  };
                },
              );
              (retyped, retyped.entries);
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
              (ctx, ctx.entries);
            },
          )
        ),
      ),
    ])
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
      let binding = pair(gen_name, list_size(0 -- 3, use));
      list_size(0 -- 6, list_size(0 -- 5, binding))
    );
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "a co-context union keeps names and all their uses in order",
    QCheck.make(~print=QCheck.Print.list(CoCtx.show), cases),
    ctxs => {
      let bindings = List.concat(ctxs);
      let names =
        List.map(bindings, ~f=fst)
        |> List.stable_dedup(~compare=String.compare)
        |> List.rev;
      let uses = name =>
        List.concat_map(bindings, ~f=((n, entries)) =>
          String.equal(name, n) ? entries : []
        );
      let merged = CoCtx.union(ctxs);
      List.equal(String.equal, names, List.map(merged, ~f=fst))
      && List.for_all(merged, ~f=((n, entries)) =>
           List.equal(phys_equal, uses(n), entries)
         );
    },
  );
};

/* Every name of [extra] and [local] appears once, with an empty use list. */
let has_exact_program_names =
    (extra: CoCtx.t, local: CoCtx.t, result: CoCtx.t) => {
  let keys = List.map(result, ~f=fst);
  let expected = List.map(extra @ local, ~f=fst) |> String.Set.of_list;
  List.length(keys) == Set.length(expected)
  && String.Set.equal(String.Set.of_list(keys), expected)
  && List.for_all(result, ~f=((_, uses)) => List.is_empty(uses));
};

/* [prev] is physically a tail of [next]. */
let rec shares_tail = (prev: CoCtx.t, next: CoCtx.t): bool =>
  phys_equal(prev, next)
  || (
    switch (next) {
    | [] => false
    | [_, ...rest] => shares_tail(prev, rest)
    }
  );

let program_names_law = {
  let gen_names =
    QCheck.Gen.(list_size(0 -- 5, map(name => (name, []), gen_name)));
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
          let key_set = String.Set.of_list(List.map(result, ~f=fst));
          let grew =
            Option.for_all(prev, ~f=p =>
              List.for_all(p, ~f=((k, _)) => Set.mem(key_set, k))
            );
          has_exact_program_names(extra, local, result)
          && (!grew || Option.for_all(prev, ~f=p => shares_tail(p, result)))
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

let var = (name): Ctx.entry =>
  VarEntry({
    name,
    id: Id.mk(),
    typ: Typ.fresh_atom(Int),
    custom_statics: None,
  });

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
      let ty = Typ.fresh_atom(Float);
      check_rebuilt(
        "retype",
        Ctx.retype(after, ~init=(), ~f=((), _) => ((), Some(ty))),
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

let tests = (
  "Ctx.Index",
  random_ctxs
  @ union_keeps_uses
  @ program_names_law
  @ [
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
              name: "x",
              id: Id.mk(),
              typ: Typ.fresh_atom(Int),
              custom_statics: None,
            }),
          );
        List.iter([written, outer, inner, TyVar.at("Option", Builtin)], ~f=x =>
          check(
            bool,
            "matches a scan of the context",
            true,
            agree_on_tvar(ctx, x),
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
