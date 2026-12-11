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
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
  );

let var = (name: string, ctx: Ctx.t): Ctx.t =>
  Ctx.extend(
    ctx,
    VarEntry({
      name,
      id: Id.mk(),
      typ: Typ.fresh_atom(Int),
      custom_statics: None,
    }),
  );

let theorem = (name: string, ctx: Ctx.t): Ctx.t =>
  Ctx.extend_theorem(
    ctx,
    {
      name,
      id: Id.mk(),
      prop: Some(Exp.fresh(Atom(Bool(true)))),
    },
  );

let entries_kept = (ctx: Ctx.t): list(string) =>
  List.map(
    Ctx.filter_shadowed(ctx).entries,
    ~f=
      fun
      | VarEntry({name, _}) => "var " ++ name
      | TheoremEntry({name, _}) => "theorem " ++ name
      | ConstructorEntry({name, _}) => "constructor " ++ name
      | TVarEntry({name, _}) => "type " ++ TyVar.show(name)
      | LivelitEntry({name, _}) => "livelit " ++ name,
  );

let tests = (
  "Ctx",
  [
    test_case("filter_shadowed: a theorem hides only theorems", `Quick, () =>
      check(
        list(string),
        "entries kept",
        ["theorem t", "var t"],
        Ctx.empty
        |> var("t")
        |> theorem("t")
        |> theorem("t")
        |> entries_kept,
      )
    ),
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
