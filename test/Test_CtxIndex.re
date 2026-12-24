open Alcotest;
open Haz3lcore;
open Language;

/* Ctx's lookups by name answer from an index once a scan reaches the builtin
   tail. They must answer exactly as the plain
   scan does: the same entry, not merely an equal one. */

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
      | Ctx.VarEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    ctx.entries,
  );

let scan_ctr = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v)
          when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    ctx.entries,
  );

let scan_ctrs = (ctx: Ctx.t, name) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v)
          when String.equal(TyVar.written(v.name), name) =>
        Some(v)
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
  | LivelitEntry({ name, _ }) => name;

/* A type variable is looked up by the name it is bound as (a builtin's
   names the builtin site), and as written, which names none of them. */
let tvar_names = (ctx: Ctx.t, written: list(string)): list(TyVar.t) =>
  List.map(written, ~f=TyVar.of_written)
  @ List.filter_map(
      ctx.entries,
      ~f=
        fun
        | TVarEntry({ name, _ }) => Some(name)
        | VarEntry(_)
        | ConstructorEntry(_)
        | LivelitEntry(_) => None,
    );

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

/* Names asked about: every name in the ctx, and some in no ctx. INDEXED
   says whether the ctxs reach the indexed builtin tail, so that the index
   answers (true), or not, so that the scan runs to the end (false). */
let check_ctxs = (~indexed=true, what, ctxs) => {
  let checked = ref(0);
  List.iteri(
    ~f=
      (i, ctx: Ctx.t) => {
        let names =
          ["NoSuchName", "no_such_name", "T", "Html", "HTML", "Int"]
          @ List.map(ctx.entries, ~f=entry_name)
          |> List.dedup_and_sort(~compare=String.compare);
        List.iter(
          ~f=
            name => {
              incr(checked);
              let x = TyVar.of_written(name);
              /* A term calls a binder by what it is written as, whatever its
                 site. A renaming is never written. */
              let called =
                scan_tvar_entry(ctx, v =>
                  String.equal(TyVar.written(v.in_term), name)
                  && (
                    Option.is_some(TyVar.as_written(v.in_term))
                    || Option.is_some(TyVar.site(v.in_term))
                  )
                );
              let ok =
                Option.equal(
                  TyVar.equal,
                  Ctx.lookup_in_term(ctx, x),
                  Option.map(called, ~f=v => v.name),
                )
                && List.equal(
                     phys_equal,
                     Ctx.lookup_ctrs(ctx, name),
                     scan_ctrs(ctx, name),
                   )
                && same(Ctx.lookup_var(ctx, name), scan_var(ctx, name))
                && same(Ctx.lookup_ctr(ctx, name), scan_ctr(ctx, name));
              if (!ok) {
                fail(Printf.sprintf("%s: ctx %d, name %s", what, i, name));
              };
            },
          names,
        );
        List.iter(
          ~f=
            name => {
              incr(checked);
              let named =
                scan_tvar_entry(ctx, v => TyVar.equal(v.name, name));
              let ok =
                same(Ctx.lookup_tvar(ctx, name), scan_tvar(ctx, name))
                && Option.equal(
                     Id.equal,
                     Ctx.lookup_tvar_id(ctx, name),
                     Option.map(named, ~f=v => v.id),
                   )
                && Option.equal(
                     Poly.equal,
                     Ctx.lookup_tvar_typ_kind(ctx, name),
                     Option.map(named, ~f=v => v.typ_kind),
                   );
              if (!ok) {
                fail(
                  Printf.sprintf(
                    "%s: ctx %d, type variable %s",
                    what,
                    i,
                    TyVar.show(name),
                  ),
                );
              };
            },
          tvar_names(ctx, names),
        );
      },
    ctxs,
  );
  check(bool, what ++ ": some lookups", true, checked^ > 0);
  /* The control: every ctx takes the path under test, so the comparison
     covers the index (or the full scan) and not only the other. */
  check(
    bool,
    what ++ (indexed ? ": index used" : ": index not used"),
    true,
    List.for_all(ctxs, ~f=ctx =>
      Bool.equal(Ctx.ends_in_indexed_tail(ctx), indexed)
    ),
  );
};

/* ~40 ctxs per program, spread across it: every name in each is looked
   up three ways, so all of a slide's thousands would be slow. */
let sample = ctxs => {
  let n = List.length(ctxs);
  let step = max(1, n / 40);
  List.filteri(ctxs, ~f=(i, _) => i mod step == 0);
};

let tests = (
  "Ctx.TailIndex",
  [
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
    /* User bindings that shadow builtin names, of each kind: the prefix
       must win over the index. */
    test_case("shadowed builtin names", `Quick, () =>
      check_ctxs(
        "shadowing",
        ctxs_of(
          "shadowing",
          "type HTML = Int in let Html = 1 in type Option = +Some(Int) +None in let concat = 2 in Some(concat)",
        ),
      )
    ),
    /* A module named like a builtin alias that other builtins mention
       (Attr, which HTML's constructors take) rewrites those entries so
       they keep meaning the builtin (Typ.extend_tvar). The ctxs after it
       no longer end in the builtin tail, and are scanned. */
    test_case("a module shadowing a builtin alias", `Quick, () =>
      check_ctxs(
        ~indexed=false,
        "module shadowing",
        ctxs_of("module shadowing", "module Attr = { type T = Int } in 1")
        |> List.filter(~f=ctx => !Ctx.ends_in_indexed_tail(ctx)),
      )
    ),
    /* Ctx.filter_shadowed, which TyDi calls before suggesting, rebuilds
       the whole list, so the result does not end in the builtin tail and
       a lookup must scan to the end instead of consulting the index. */
    test_case("a ctx not ending in the builtin tail", `Quick, () =>
      check_ctxs(
        ~indexed=false,
        "filtered",
        ctxs_of(
          "filtered",
          "type HTML = Int in let length = 1 in type Option = +Some(Int) +None in let x = 2 in Some(length + x)",
        )
        |> sample
        |> List.map(~f=Ctx.filter_shadowed),
      )
    ),
  ],
);
