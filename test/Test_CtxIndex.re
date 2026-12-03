open Alcotest;
open Haz3lcore;
open Language;

/* Ctx.lookup_tvar, lookup_var and lookup_ctr answer from an index once a
   scan reaches the builtin tail. They must answer exactly as the plain
   scan does: the same entry, not merely an equal one. */

let scan_tvar = (ctx: Ctx.t, name) =>
  List.find_map(
    ~f=
      fun
      | Ctx.TVarEntry(v) when String.equal(v.name, name) => Some(v.kind)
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

let same = (a, b) =>
  switch (a, b) {
  | (None, None) => true
  | (Some(x), Some(y)) => phys_equal(x, y)
  | _ => false
  };

let entry_name: Ctx.entry => string =
  fun
  | VarEntry({name, _})
  | ConstructorEntry({name, _})
  | TVarEntry({name, _})
  | LivelitEntry({name, _}) => name;

/* Every ctx statics records for a program. */
let ctxs_of = (name, text): list(Ctx.t) =>
  switch (PersistentZipper.parse_text(~source=name, ~root=Exp, text)) {
  | None => fail(name ++ ": failed to parse")
  | Some(z) =>
    let MakeTerm.{term, _} = MakeTerm.from_zip_for_sem(z, ~root=Exp);
    let (info_map, _) =
      Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), term);
    Id.Map.bindings(info_map)
    |> List.map(~f=((_, info)) => Info.ctx_of(info));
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

/* Names asked about: every name in the ctx, and some in no ctx. */
let check_ctxs = (what, ctxs) => {
  let hits = Ctx.tail_index_hits^;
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
              let ok =
                same(Ctx.lookup_tvar(ctx, name), scan_tvar(ctx, name))
                && same(Ctx.lookup_var(ctx, name), scan_var(ctx, name))
                && same(Ctx.lookup_ctr(ctx, name), scan_ctr(ctx, name));
              if (!ok) {
                fail(Printf.sprintf("%s: ctx %d, name %s", what, i, name));
              };
            },
          names,
        );
      },
    ctxs,
  );
  check(bool, what ++ ": some lookups", true, checked^ > 0);
  /* The control: the index answered some of them, so the comparison
     covers it and not only the scan. */
  check(bool, what ++ ": index used", true, Ctx.tail_index_hits^ > hits);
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
          "type HTML = Int in let Html = 1 in type Option = +Some(Int) +None in module Attr = { type T = Int } in let concat = 2 in Some(concat)",
        ),
      )
    ),
  ],
);
