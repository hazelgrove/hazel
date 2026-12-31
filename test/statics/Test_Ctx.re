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
      | Ctx.TVarEntry({ name, kind: Singleton(def), _ }) =>
        Some(TyVar.written(name) ++ " = " ++ Typ.pretty_print(def))
      | TVarEntry({ name, kind: Abstract | Called(_), _ }) =>
        Some(TyVar.written(name))
      | VarEntry(_)
      | ConstructorEntry(_)
      | TheoremEntry(_)
      | LivelitEntry(_) => None,
  );

let var = (name: string, ctx: Ctx.t): Ctx.t =>
  Typ.bind_var(ctx, ~name, ~typ=Typ.fresh_atom(Int), ~id=Id.mk(), ()) |> fst;

let theorem = (name: string, ctx: Ctx.t): Ctx.t =>
  Ctx.extend_theorem(
    ctx,
    {
      name,
      id: Id.mk(),
      prop: Exp.fresh(Atom(Bool(true))),
    },
  );

let entries_kept = (ctx: Ctx.t): list(string) =>
  List.map(
    Ctx.filter_shadowed(ctx).entries,
    ~f=
      fun
      | VarEntry({ name, _ }) => "var " ++ TyVar.written(name)
      | TheoremEntry({ name, _ }) => "theorem " ++ name
      | ConstructorEntry({ name, _ }) =>
        "constructor " ++ TyVar.written(name)
      | TVarEntry({ name, _ }) => "type " ++ TyVar.show(name)
      | LivelitEntry({ name, _ }) => "livelit " ++ name,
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
      "a path follows the current value binding even if it stops being a module",
      `Quick,
      () => {
        let bind = (ctx, typ) =>
          Typ.bind_var(ctx, ~name="m", ~typ, ~id=Id.mk(), ());
        let signature =
          switch (Test_Statics_Prelude.parse_exp("? : { type T = Int }").term) {
          | Asc(_, ty) => TypeDecl.close(Ctx.empty, ty)
          | _ => fail("expected a signature")
          };
        let (first, m) = bind(Ctx.empty, signature);
        let (second, shadow) = bind(first, Typ.fresh_atom(Int));
        let path = () => Test_Statics_Prelude.parse_typ("m.T");
        let root = (ctx, ty) =>
          switch (Grammar.written(Typ.resolve_vars(ctx, ty)).term) {
          | Path(Select(root, TypeStep, _)) =>
            Option.value_exn(Typ.var_of(root))
          | _ => fail("expected a module path")
          };
        let same = path();
        check(
          bool,
          "first binding",
          true,
          TyVar.equal(m, root(first, same)),
        );
        check(
          bool,
          "shadowing binding",
          true,
          TyVar.equal(shadow, root(second, same)),
        );
        check(
          bool,
          "fresh or reused",
          true,
          TyVar.equal(root(second, path()), root(second, same)),
        );
        check(
          bool,
          "back to the first",
          true,
          TyVar.equal(m, root(first, same)),
        );
      },
    ),
    test_case(
      "a path-only name does not shadow a variable in the visible context",
      `Quick,
      () => {
        let id = Id.mk();
        let (ctx, _) =
          Typ.bind_var(
            Ctx.empty,
            ~name="m",
            ~id,
            ~typ=Typ.fresh_atom(Int),
            (),
          );
        let source = Id.mk();
        let (ctx, root) =
          Typ.bind_local(
            ctx,
            ~name="m",
            ~path_only=true,
            ~binder=IdTagged.mk_internal([Id.mk_implicit(), source], ()),
            ~typ=Typ.fresh(Sig(Closed(ClosedSig.of_items([])))),
          );
        let written = TyVar.at("m", Binder(id));
        check(
          bool,
          "the outer path is still its own",
          true,
          Option.exists(
            Ctx.lookup_root_in_term(ctx, written),
            ~f=TyVar.equal(written),
          ),
        );
        check(
          bool,
          "an earlier path follows its member",
          true,
          Option.exists(
            Ctx.lookup_root_in_term(ctx, TyVar.at("m", Binder(source))),
            ~f=TyVar.equal(root),
          ),
        );
        let renamed =
          TyVar.fresh(
            ~taken=x => Option.is_some(TyVar.as_written(x)),
            TyVar.of_written("m"),
          );
        check(
          bool,
          "a renaming is not written m",
          true,
          Option.is_none(Ctx.lookup_root_in_term(ctx, renamed)),
        );
        let visible = Ctx.lookup_var(Ctx.filter_shadowed(ctx), "m");
        check(
          bool,
          "m",
          true,
          Option.exists(visible, ~f=v => Id.equal(v.id, id)),
        );
      },
    ),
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
