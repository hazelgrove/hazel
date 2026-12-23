open Alcotest;
open Haz3lcore;
open Language;

/* Ctx's look-ups answer from an index of its entries. They must answer exactly
   as a scan of these does: the same entry, not merely an equal one. */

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
      | Ctx.VarEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    Ctx.entries(ctx),
  );

let scan_ctrs = (ctx: Ctx.t, name) =>
  List.filter_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v)
          when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    Ctx.entries(ctx),
  );

/* The newest value or constructor written so, by its site. */
let scan_var_or_ctr = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.ConstructorEntry(v)
      | VarEntry(v) when String.equal(TyVar.written(v.name), name) =>
        Some(v)
      | _ => None,
    Ctx.entries(ctx),
  );

/* The newest type, and the newest type or value, of that name in the
   program, by the name each is bound as. A program's binder has the name it
   is written with. */
let scan_in_term = (~values, ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.TVarEntry(v) when String.equal(TyVar.written(v.in_term), name) =>
        Some(v.name)
      | VarEntry(v) when values && String.equal(TyVar.written(v.name), name) =>
        Some(v.name)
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
      Ctx.entries(ctx),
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

/* gone on with from one ctx to the next */
let folded_definitions =
  Ctx.fold_definitions(~init=[], ~f=(_, newer, entry) => [entry, ...newer]);

/* Whether [entry] can say what a type is: an alias, or a module as a value's
   type shows it. */
let scan_definitions = (ctx: Ctx.t): list(Ctx.entry) =>
  List.filter(
    Ctx.entries(ctx),
    ~f=
      fun
      | Ctx.TVarEntry({ kind: Singleton(_), _ }) => true
      | VarEntry({ typ, _ }) => Ctx.may_be_module(typ)
      | TVarEntry({ kind: Abstract, _ })
      | ConstructorEntry(_)
      | LivelitEntry(_) => false,
  );

/* Names asked about: every name in the ctx, and some in no ctx. */
let check_ctxs = (what, ctxs) => {
  let checked = ref(0);
  List.iteri(
    ~f=
      (i, ctx: Ctx.t) => {
        let names =
          ["NoSuchName", "no_such_name", "T", "Html", "HTML", "Int"]
          @ List.map(Ctx.entries(ctx), ~f=entry_name)
          |> List.dedup_and_sort(~compare=String.compare);
        List.iter(
          ~f=
            name => {
              incr(checked);
              let ctrs = scan_ctrs(ctx, name);
              let x = TyVar.of_written(name);
              let in_term = scan_in_term(~values=false, ctx, name);
              let root = scan_in_term(~values=true, ctx, name);
              let ok =
                same(Ctx.lookup_var(ctx, name), scan_var(ctx, name))
                && same(Ctx.lookup_ctr(ctx, name), List.hd(ctrs))
                && List.equal(phys_equal, Ctx.lookup_ctrs(ctx, name), ctrs)
                && same(
                     Ctx.newest_var_or_ctr(ctx, name)
                     |> Option.map(
                          ~f=
                            fun
                            | `Var(v)
                            | `Ctr(v) => v,
                        ),
                     scan_var_or_ctr(ctx, name),
                   )
                && same(Ctx.lookup_in_term(ctx, x), in_term)
                && same(Ctx.newest_type_written(ctx, name), in_term)
                && same(Ctx.lookup_root_in_term(ctx, x), root)
                && same(Ctx.newest_type_or_value_written(ctx, name), root);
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
  List.iteri(
    ctxs,
    ~f=(i, ctx) => {
      let same = (how, definitions) =>
        check(
          bool,
          Printf.sprintf("%s: ctx %d, definitions %s", what, i, how),
          true,
          List.equal(phys_equal, definitions, scan_definitions(ctx)),
        );
      same("asked for", Ctx.definitions(ctx));
      same("folded", folded_definitions(ctx));
    },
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
  "Ctx.Index",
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
    /* Ctx.filter_shadowed, which TyDi calls before suggesting, rebuilds the
       whole ctx. */
    test_case("a ctx made of another's entries", `Quick, () =>
      check_ctxs(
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
