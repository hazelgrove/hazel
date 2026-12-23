/* The names a type was written by, kept beside it once it is written out, and
   what a type is called where it is shown (Naming). */
open Language;

let parse_exp = (src: string): Exp.t =>
  switch (Haz3lcore.FastParse.of_text(~root=Exp, src)) {
  | Some(seg) => Haz3lcore.MakeTerm.go(seg).term
  | None => Alcotest.fail("the program does not parse: " ++ src)
  };

/* The type of the use of `it` in [source], and the ctx there */
let last = (source: string): (Ctx.t, Typ.t) => {
  let (infos, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(source),
    );
  Id.Map.to_alist(infos)
  |> List.find_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: Var("it"), _ }, elab_syn_ty, ctx, _ }) =>
         Some((ctx, elab_syn_ty))
       /* Any other expression, or no expression. */
       | _ => None
       }
     )
  |> Option.value_exn(~message="no `it` in " ++ source);
};

/* The names of each part of [ty] that has any, in the order it is written. */
let names_in = (ty: Typ.t): list(string) => {
  let found = ref([]);
  let _: Typ.t =
    Typ.map_term(
      ~f_typ=
        (continue, ty) => {
          switch (IdTagged.called(ty)) {
          | [] => ()
          | names =>
            let shown =
              List.map(names, ~f=({ name, args }) =>
                Typ.pretty_print(name)
                ++ String.concat(
                     List.map(args, ~f=arg =>
                       "(" ++ Typ.pretty_print(arg) ++ ")"
                     ),
                   )
              );
            found := [String.concat(~sep=" = ", shown), ...found^];
          };
          continue(ty);
        },
      ty,
    );
  List.rev(found^);
};

let written_out = source => {
  let (ctx, ty) = last(source);
  Typ.normalize(ctx, ty);
};

let test = (name, run) => Alcotest.test_case(name, `Quick, run);

let kept = (name, source, expected) =>
  test(name, () =>
    Alcotest.(check(list(string)))(
      source,
      expected,
      names_in(written_out(source)),
    )
  );

let kept_tests = [
  kept(
    "Two names of one type",
    "type Age = Int in type Size = Int in let it : (Age, Size, Age) = ? in it",
    ["Age", "Size", "Age"],
  ),
  kept(
    "A name of a name",
    "type T = Int in type U = T in let it : U = ? in it",
    ["U = T"],
  ),
  kept(
    "A name at arguments, themselves by name",
    "type T = Int in type Tag(a) = Bool in type R(a, b) = (a, b) in let it : (Tag(T), R(T, Bool)) = ? in it",
    ["Tag(Int)", "R(Int, Bool)", "T"],
  ),
  kept(
    "A recursive family at an argument",
    "type Tree(a) = + L + N(a, Tree(a)) in let it : Tree(Int) = ? in it",
    ["Tree(Int)", "Tree"],
  ),
  kept(
    "A path",
    "module M = { module N = { type T = Int } } in let it : M.N.T = ? in it",
    ["M.N.T"],
  ),
  kept(
    "A type written out where it is written",
    "let it : (Int, Bool -> [Int]) = ? in it",
    [],
  ),
  test("An argument is substituted for in a name", () => {
    let ty =
      written_out(
        "type Tag(a) = Int in let it : poly c -> (Tag(c), Tag([c])) = ? in it",
      );
    switch (ty.term) {
    | Poly(tp, body) =>
      Alcotest.(check(list(string)))(
        "the body at Bool",
        ["Tag(Bool)", "Tag([Bool])"],
        names_in(Typ.subst(Atom(Bool) |> Typ.temp, tp, body)),
      )
    | _ => Alcotest.fail("not a poly type")
    };
  }),
  test("A binder does not capture a variable in a name", () => {
    let c = TPat.fresh(Var(TyVar.of_written("c")));
    let d = TyVar.of_written("d");
    let tagged = (x: TyVar.t): Typ.t =>
      IdTagged.with_called(
        [
          {
            name: Var(TyVar.of_written("Tag")) |> Typ.temp,
            args: [Var(x) |> Typ.temp],
          },
        ],
        Atom(Int) |> Typ.temp,
      );
    let under: Typ.t =
      Poly(Var(d) |> TPat.fresh, tagged(TyVar.of_written("c"))) |> Typ.temp;
    switch (Typ.subst(Var(d) |> Typ.temp, c, under).term) {
    | Poly({ term: Var(binder), _ }, body) =>
      Alcotest.(check(bool))(
        "the binder is renamed",
        false,
        TyVar.equal(binder, d),
      );
      Alcotest.(check(list(string)))(
        "the argument is the outer variable",
        ["Tag(d)"],
        names_in(body),
      );
    | _ => Alcotest.fail("not a poly type")
    };
  }),
];

let unseen_tests = [
  test("Names are no part of a type", () => {
    let ty = written_out("type Age = Int in let it : [Age] = ? in it");
    let plain: Typ.t = List(Atom(Int) |> Typ.temp) |> Typ.temp;
    Alcotest.(check(list(string)))(
      "it has a name",
      ["Age"],
      names_in(ty),
    );
    Alcotest.(check(bool))("equal", true, Typ.equal(ty, plain));
    Alcotest.(check(bool))("fast_equal", true, Typ.fast_equal(ty, plain));
    Alcotest.(check(bool))(
      "of one hash",
      true,
      Poly.equal(TypHash.hash(ty), TypHash.hash(plain)),
    );
    Alcotest.(check(list(string)))(
      "taken away",
      [],
      names_in(Typ.nameless(ty)),
    );
  }),
  /* The answers of the two are remembered by the hashes of the types. */
  test("A constructor ascribed equal types has the names of each", () => {
    let ascribed = name => {
      let ty =
        written_out(
          sprintf(
            "type %s = + N + S(Int) in let it : %s = ? in it",
            name,
            name,
          ),
        );
      let own: Typ.t =
        switch (ty.term) {
        | Sum([n, Variant(s, ann, _)]) =>
          Sum([n, Variant(s, ann, Some(Unknown(Internal) |> Typ.temp))])
          |> Typ.temp
        | _ => Alcotest.fail("not a sum")
        };
      let none: DHExp.t = Constructor("N", Some(Some(own))) |> DHExp.fresh;
      switch (Ascriptions.transition(Asc(none, ty) |> DHExp.fresh)) {
      | Some({ term: Constructor(_, Some(Some(ty))), _ }) => names_in(ty)
      | _ => Alcotest.fail("not a constructor")
      };
    };
    Alcotest.(check(list(string)))(
      "the first",
      ["First"],
      ascribed("First"),
    );
    Alcotest.(check(list(string)))(
      "the second",
      ["Second"],
      ascribed("Second"),
    );
  }),
];

let tests = ("Statics.Naming", kept_tests @ unseen_tests);
