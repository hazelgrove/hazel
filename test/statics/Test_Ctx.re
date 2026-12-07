open Alcotest;
open Language;

/* ctx with the alias [name] bound to [atom], as statics binds a written
   alias: renamed apart from a name ctx already binds. */
let alias = (name: string, atom: Atom.cls, ctx: Ctx.t): Ctx.t => {
  let name = TyVar.of_written(name);
  let (ctx, _, _) =
    Typ.bind_tvar(
      ctx,
      ~name,
      TPat.fresh(Var(name)),
      Singleton(Typ.fresh_atom(atom)),
    );
  ctx;
};

let type_entries_kept = (ctx: Ctx.t): list(string) =>
  List.filter_map(
    Ctx.filter_shadowed(ctx).entries,
    ~f=
      fun
      | Ctx.TVarEntry({name, _}) => Some(TyVar.show(name))
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_)
      | ImplicitEntry(_) => None,
  );

let tests = (
  "Ctx",
  [
    test_case(
      "filter_shadowed drops a type alias shadowed by a renamed one",
      `Quick,
      () =>
      check(
        list(string),
        "type entries kept",
        ["T/1"],
        Ctx.empty |> alias("T", Int) |> alias("T", Bool) |> type_entries_kept,
      )
    ),
  ],
);
