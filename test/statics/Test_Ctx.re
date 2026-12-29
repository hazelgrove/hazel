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
      | LivelitEntry(_) => None,
  );

let tests = (
  "Ctx",
  [
    test_case(
      "a proof's path follows the current value binding even if it stops being a module",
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
        let proof = () =>
          Typ.fresh(ProofOf(Test_Statics_Prelude.parse_exp("1 : m.T")));
        let root = (ctx, ty) =>
          switch (Typ.resolve_vars(ctx, ty).term) {
          | ProofOf({
              term:
                Asc(
                  _,
                  {
                    term: Path(Select({ term: Var(x), _ }, TypeStep, _)),
                    _,
                  },
                ),
              _,
            }) => x
          | _ => fail("expected a path inside a proof")
          };
        let same = proof();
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
          TyVar.equal(root(second, proof()), root(second, same)),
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
        let (ctx, _) =
          Typ.bind_path_root(
            ctx,
            ~name="m",
            ~id=Id.mk(),
            ~typ=Typ.fresh(Sig(Closed(ClosedSig.of_items([])))),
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
