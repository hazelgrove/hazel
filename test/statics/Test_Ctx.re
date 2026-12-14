open Alcotest;
open Language;

/* ctx with the alias [name] bound to [atom], as statics binds a written
   alias: named by its site. */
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
      | Ctx.TVarEntry({name, kind: Singleton(def), _}) =>
        Some(TyVar.written(name) ++ " = " ++ Typ.pretty_print(def))
      | TVarEntry({name, kind: Abstract, _}) => Some(TyVar.written(name))
      | VarEntry(_)
      | ConstructorEntry(_)
      | LivelitEntry(_)
      | ImplicitEntry(_) => None,
  );

let tests = (
  "Ctx",
  [
    test_case(
      "filter_shadowed drops a type alias shadowed by a later one of its name",
      `Quick,
      () =>
      check(
        list(string),
        "type entries kept",
        ["T = Bool"],
        Ctx.empty |> alias("T", Int) |> alias("T", Bool) |> type_entries_kept,
      )
    ),
  ],
);
