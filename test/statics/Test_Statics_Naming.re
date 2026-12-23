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
              List.map(names, ~f=({ name, args, _ }) =>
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
            of_: Known,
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
  test("A meet that is remembered has no names of an equal one", () => {
    /* Enough parts for a meet to remember its answers, by the hashes of the
       types; then one question twice, of types with other names. */
    let parts = last_two =>
      List.init(400, ~f=_ => "[Int]") @ last_two |> String.concat(~sep=", ");
    let ty = last_two =>
      written_out(
        sprintf(
          "type Age = (Int, Int) in type Size = (Int, Int) in let it : (%s) = ? in it",
          parts(last_two),
        ),
      );
    let met =
      Typ.meet(
        Builtins.ctx_init(Some(Int)),
        ty(["(?, Age)", "(?, Size)"]),
        ty(["(Size, ?)", "(Age, ?)"]),
      );
    switch (met) {
    | Some({ term: Prod(tys), _ }) =>
      Alcotest.(check(list(string)))(
        "of the first",
        ["Size", "Age"],
        names_in(List.nth_exn(tys, 400)),
      );
      Alcotest.(check(list(string)))(
        "of the second",
        [],
        names_in(List.nth_exn(tys, 401)),
      );
    | _ => Alcotest.fail("no meet")
    };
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

/* ==================== What is shown ==================== */

let one_line = (s: string): string =>
  String.split_lines(s)
  |> List.map(~f=String.strip)
  |> String.concat(~sep=" ");

/* [ty] as a message shows it where [ctx] is in scope. */
let shown = (ctx: Ctx.t, ty: Typ.t): string =>
  Haz3lcore.ErrorPrint.Print.typ(~ctx, ty) |> one_line;

/* The same, whichever ids its tags show: `A~4d7.T` as `A~.T`, and `A'.T` too */
let without_sites = (shown: string): string =>
  shown
  |> Str.global_replace(Str.regexp("~[0-9a-f]+"), "~")
  |> Str.global_replace(Str.regexp("'+"), "~");

/* A module `A` that hides its type `T` */
let hidden_a = "module A : { type T; let start : T } = { type T = Int; let start = 0 }";
let hidden_start = hidden_a ++ " in ";

/* The type of `it` in [source], as it is, and written out. */
let shows = (name, source, expected) =>
  test(
    name,
    () => {
      let (ctx, ty) = last(source);
      Alcotest.(check(string))(
        source,
        expected,
        without_sites(shown(ctx, ty)),
      );
      Alcotest.(check(string))(
        "written out, " ++ source,
        expected,
        without_sites(shown(ctx, Typ.normalize(ctx, ty))),
      );
    },
  );

let shown_tests = [
  shows(
    "Equal types by the names each was written with",
    "type Age = Int in type Size = Int in let it : (Age, Size, Int) = ? in it",
    "(Age, Size, Int)",
  ),
  shows(
    "The outermost name",
    "type T = Int in type U = T in let it : (U, T) = ? in it",
    "(U, T)",
  ),
  shows(
    "The next name where the outermost cannot be read",
    "type T = Int in type U = T in let it : U = ? in type U = Bool in it",
    "T",
  ),
  shows(
    "Another name of that name",
    "type T = Int in type U = T in let it : T = ? in type T = Bool in it",
    "U",
  ),
  shows(
    "No other name for an equal type",
    "type Age = Int in type Size = Int in let it : Age = ? in type Age = Bool in it",
    "Int",
  ),
  shows(
    "A member of a module by the path that is left to it",
    "module A = { type T = Int; let x : T = 1 } in module P = { type T = A.T } in let it = A.x in module A = { type T = Int } in it",
    "P.T",
  ),
  shows(
    "Not by the path of another module of that name",
    "module Stack = { type T = [Int] } in let it : Stack.T = ? in module Stack = { type T = [Int] } in it",
    "[Int]",
  ),
  shows(
    "A family at arguments",
    "type Tag(a) = Int in type R(a, b) = (a, b) in let it : (Tag(Bool), R(Int, Tag(Int))) = ? in it",
    "(Tag(Bool), R(Int, Tag(Int)))",
  ),
  shows(
    "An alias of a family at arguments, where the family cannot be read",
    "type R(a, b) = (a, b) in type P = R(Int, Bool) in let it : R(Int, Bool) = ? in type R = Int in it",
    "P",
  ),
  shows(
    "A family that cannot be read, at its argument",
    "type R(a) = (a, [a]) in let it : R(Int) = ? in type R = Int in it",
    "(Int, [Int])",
  ),
  shows(
    "An argument that cannot be read",
    "type Tag(a) = Int in type T = Bool in let it : Tag(T) = ? in type T = Int in it",
    "Tag(Bool)",
  ),
  shows(
    "A recursive family",
    "type Tree(a) = + L + N(a, Tree(a)) in let it : Tree(Int) = ? in it",
    "Tree(Int)",
  ),
  shows(
    "A recursive family of a module",
    "module M = { type Tree(a) = + L + N(a, Tree(a)); let leaf : Tree(Int) = L } in let it = M.leaf in it",
    "M.Tree(Int)",
  ),
  shows(
    "A signature with a member of the name of an outer alias",
    "type T = Bool in let it : { type U = T; type T = Int; let y : U; let z : T } = ? in it",
    "{ type U = Bool; type T = Int; let y:U; let z:T }",
  ),
  shows(
    "Two members that are one type, not each by the other",
    "type T = Bool in let it : { type U = T; type V = T; type T = Int; let y : V } = ? in it",
    "{ type U = Bool; type V = Bool; type T = Int; let y:V }",
  ),
  shows(
    "A member by a path of another module, where a member has its name",
    "type T = Bool in let m : { type A = T } = ? in let it : { type U = T; type T = Int } = ? in it",
    "{ type U = m.A; type T = Int }",
  ),
  shows(
    "A signature in one with a member of its name",
    "let it : { type T = Int; module M : { type T = Bool; let x : T }; let y : T } = ? in it",
    "{ type T = Int; module M:{ type T = Bool; let x:T }; let y:T }",
  ),
  shows(
    "A member, inside a signature with one of its name",
    "let it : { type U = Bool; type T = [U]; module M : { type T = Int; type U = Int; let x : T }; let y : T } = ? in it",
    "{ type U = Bool; type T = [U]; module M:{ type T = Int; type U = Int; let x:T }; let y:T }",
  ),
  test("A member that one further in has the name of", () => {
    /* As no program writes it: `x` is of the outer `T`. */
    let member = (label, up): Typ.t =>
      TypeMember({
        up,
        path: [label],
      })
      |> Typ.temp;
    let type_ = (x, def): Sig.t =>
      SigType(Var(TyVar.of_written(x)) |> TPat.fresh, def) |> Sig.temp;
    let value = (x, typ): Sig.t =>
      SigLet(Asc(Var(x) |> Pat.fresh, typ) |> Pat.fresh) |> Sig.temp;
    let sig_ = (items): Typ.t =>
      Sig(Closed(ClosedSig.of_items(items))) |> Typ.temp;
    let int: Typ.t = Atom(Int) |> Typ.temp;
    let bool: Typ.t = Atom(Bool) |> Typ.temp;
    Alcotest.(check(string))(
      "written out as it is defined, `U` inside it too",
      "{ type U = Bool; type T = [U]; let m:{ type T = Int; type U = Int; let x:[Bool]; let y:T } }",
      shown(
        Ctx.empty,
        sig_([
          type_("U", bool),
          type_("T", List(member("U", 0)) |> Typ.temp),
          value(
            "m",
            sig_([
              type_("T", int),
              type_("U", int),
              value("x", member("T", 1)),
              value("y", member("T", 0)),
            ]),
          ),
        ]),
      ),
    );
  }),
  shows(
    "A path in a signature with a module of that name",
    "module M = { type T = Int } in let it : { let x : M.T; module M : { type T = Bool }; let y : M.T } = ? in it",
    "{ let x:M.T; module M:{ type T = Bool }; let y:M.T }",
  ),
  test("A path below a module of that name in a signature", () => {
    /* `y` is of the outer `M.T`. */
    let source = rest => "module M = { type T = Int } in " ++ rest;
    let (ctx, outer) = last(source("let it : M.T = ? in it"));
    let (_, inner) = last(source("let it : { type T = Bool } = ? in it"));
    let value = (x, typ): Sig.t =>
      SigLet(Asc(Var(x) |> Pat.fresh, typ) |> Pat.fresh) |> Sig.temp;
    let ty: Typ.t =
      Sig(
        Closed(ClosedSig.of_items([value("M", inner), value("y", outer)])),
      )
      |> Typ.temp;
    Alcotest.(check(string))(
      "written out",
      "{ let M:{ type T = Bool }; let y:Int }",
      shown(ctx, ty),
    );
  }),
  shows(
    "Not by the path of an alias below a module of its name",
    "type S = { type T = Int } in let it : S.T = ? in module S = { type T = Bool } in it",
    "Int",
  ),
  shows(
    "Nor by a label of a tuple's alias",
    "type P = (x=Int) in let it : P.x = ? in module P = { type x = Bool } in it",
    "Int",
  ),
  shows(
    "An alias below a module of its name, which is no type",
    "type S = Int in let it : S = ? in module S = { type T = Bool } in it",
    "S",
  ),
  shows(
    "A hidden type in a signature with a module of its module's name",
    hidden_start
    ++ "let s = A.start in let it = { module A = { type T = Bool }; let x = s } in it",
    "{ module A:{ type T = Bool }; let x:A~.T }",
  ),
  shows(
    "A hidden type of a signature, in one further in with a module of that name",
    "let it = { "
    ++ hidden_a
    ++ "; let s = A.start; let m = { module A = { type T = Bool }; let x = s } } in it",
    "{ module A:{ type T; let start:T }; let s:A.T; let m:{ module A:{ type T = Bool }; let x:A~.T } }",
  ),
  shows(
    "By a type's path before a module of its name",
    "let it : { type M = { type T = Int }; let a : { let b : M.T }; module M : { type T = Bool } } = ? in it",
    "{ type M = { type T = Int }; let a:{ let b:M.T }; module M:{ type T = Bool } }",
  ),
  shows(
    "A builtin type below an alias of its name",
    "let it : Ord = ? in type Ord = Int in it",
    "+ Lt + Eq+ Gt",
  ),
  shows(
    "A binder of the name of an outer alias",
    "type T = Int in type U = T in type F = poly T -> (T, U) in let it : F = ? in type F = Int in type U = Int in it",
    "poly T -> (T, Int)",
  ),
  test("An argument that nothing here names", () => {
    /* `c` is gone; `Tag` does not depend on it, and `R` does. */
    let (ctx, ty) =
      last(
        "type Tag(a) = Int in type R(a) = [a] in let it : poly c -> (Tag(c), R(Int)) = ? in it",
      );
    switch (Typ.normalize(ctx, ty).term) {
    | Poly(_, body) =>
      Alcotest.(check(string))(
        "the body",
        "(Tag(?), R(Int))",
        shown(ctx, body),
      )
    | _ => Alcotest.fail("not a poly type")
    };
  }),
];

/* What [source] evaluates to, and what it elaborates to, as they are shown */
let result = (source: string): string => {
  let (_, elab) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      parse_exp(source),
    );
  let value = Test_Evaluator_Prelude.evaluate(elab);
  Haz3lcore.ExpToSegment.exp_to_segment(
    ~settings={
      ...
        Haz3lcore.ExpToSegment.Settings.of_core(
          ~inline=true,
          ~fold_fn_bodies=`NoFold,
          CoreSettings.on,
        ),
      show_ascriptions: true,
    },
    value,
  )
  |> Haz3lcore.Printer.of_segment(~holes="?")
  |> one_line;
};

let results = (name, source, expected) =>
  test(name, () =>
    Alcotest.(check(string))(source, expected, result(source))
  );

let result_tests = [
  results(
    "A function of a module, whose types are gone",
    "let m = { type T = Int; let f = fun (x : T) -> x } in m.f",
    "fun (x:((Int))):(Int) -> x",
  ),
  results(
    "A builtin type",
    "type T = Int in fun (x : Option(T)) -> x",
    "fun (x:((Option(Int)))):(Option(Int)) -> x",
  ),
  results(
    "A builtin type inside a type function that binds its name",
    "type O = Option(Int) in typfun Option -> fun (x : (Option, O)) -> x",
    "typfun Option -> fun (x:(((Option, (None + Some(Int)))))):((Option, (None + Some(Int)))) -> x",
  ),
];

/* ==================== Laws ==================== */

let pick = (xs, rs) => QCheck.Gen.oneof_list(xs, rs);
let below = (n, rs) => QCheck.Gen.int_bound(n - 1, rs);

/* What a type can be written with at some place of a program. */
type names = {
  types: list(string),
  families: list(string),
};
let without = (x, xs) =>
  List.filter(xs, ~f=y =>
    !String.equal(x, y) && !String.is_prefix(y, ~prefix=x ++ ".")
  );
/* The paths from [x] are gone, as below a module [x], but not a type [x]. */
let below_module = (x, names) => {
  let kept = List.filter(~f=y => !String.is_prefix(y, ~prefix=x ++ "."));
  {
    types: kept(names.types),
    families: kept(names.families),
  };
};
/* [x], bound anew, as whatever [names] adds; what it was is no more to be
   named by it. */
let bind = (x, ~types=[], ~families=[], names) => {
  types: types @ without(x, names.types),
  families: families @ without(x, names.families),
};

let rec gen_type = (~fuel, names, rs): string => {
  let sub = names => gen_type(~fuel=fuel - 1, names, rs);
  switch (fuel <= 0 ? below(4, rs) : below(16, rs)) {
  | 0 => "Int"
  | 1 => "Bool"
  | 4
  | 5 when !List.is_empty(names.families) =>
    sprintf("%s(%s)", pick(names.families, rs), sub(names))
  | 6 => sprintf("[%s]", sub(names))
  | 7
  | 8 => sprintf("(%s, %s)", sub(names), sub(names))
  | 9 => sprintf("(%s -> %s)", sub(names), sub(names))
  | 10 =>
    /* Named by how deep it is, as another around it would hide it. */
    let a = sprintf("a%d", fuel);
    sprintf("(poly %s -> %s)", a, sub(bind(a, ~types=[a], names)));
  | 11 =>
    let x = pick(["T", "U"], rs);
    let def = sub(bind(x, names));
    let y = sub(bind(x, ~types=[x], names));
    sprintf("{ type %s = %s; let y : %s; let z : %s }", x, def, y, x);
  | 12
  | 13 =>
    let m = pick(["M", "N"], rs);
    let before = sub(names);
    let def = sub(bind("T", names));
    let inside = below_module(m, names);
    let after =
      sub({
        ...inside,
        types: [m ++ ".T", ...inside.types],
      });
    sprintf(
      "{ let x : %s; module %s : { type T = %s }; let y : %s; let z : %s.T }",
      before,
      m,
      def,
      after,
      m,
    );
  | _ => List.is_empty(names.types) ? "Int" : pick(names.types, rs)
  };
};

/* How a module that hides a type starts, in a program made here */
let hiding = "module  ";

/* A binding, and the names after it. A type's own name is not used in its
   definition, where it would mean the type itself. */
let gen_binding = (names, rs): (string, names) =>
  switch (below(6, rs)) {
  | 0 =>
    let x = pick(["T", "U", "V"], rs);
    (
      sprintf("type %s = %s in ", x, gen_type(~fuel=2, bind(x, names), rs)),
      bind(x, ~types=[x], names),
    );
  | 1 =>
    let f = pick(["F", "G"], rs);
    let inside = bind("b", ~types=["b"], bind(f, names));
    (
      sprintf("type %s(b) = %s in ", f, gen_type(~fuel=2, inside, rs)),
      bind(f, ~families=[f], names),
    );
  /* An alias that a type is projected from, of the name of a module or two */
  | 2 =>
    let s = pick(["M", "N"], rs);
    let inside = bind("T", bind(s, names));
    let t = gen_type(~fuel=1, inside, rs);
    let (def, member) =
      below(2, rs) == 0
        ? (sprintf("{ type T = %s }", t), "T")
        : (sprintf("(x=%s, y=Int)", t), "x");
    (
      sprintf("type %s = %s in ", s, def),
      bind(s, ~types=[s, s ++ "." ++ member], names),
    );
  | 3 =>
    let m = pick(["M", "N"], rs);
    let t = gen_type(~fuel=1, bind("T", names), rs);
    let after = below_module(m, names);
    (
      sprintf(
        "%s%s : { type T; let v : T } = { type T = %s; let v = ? } in ",
        hiding,
        m,
        t,
      ),
      {
        ...after,
        types: [m ++ ".T", ...after.types],
      },
    );
  | _ =>
    let m = pick(["M", "N"], rs);
    let t = gen_type(~fuel=2, bind("T", names), rs);
    let within = bind("T", ~types=["T"], names);
    let u = gen_type(~fuel=2, bind("U", within), rs);
    let f =
      gen_type(
        ~fuel=1,
        bind(
          "b",
          ~types=["b"],
          bind("F", bind("U", ~types=["U"], within)),
        ),
        rs,
      );
    (
      sprintf(
        "module %s = { type T = %s; type U = %s; type F(b) = %s; type x = T } in ",
        m,
        t,
        u,
        f,
      ),
      {
        let after = below_module(m, names);
        {
          types: [m ++ ".T", m ++ ".U", m ++ ".x"] @ after.types,
          families: [m ++ ".F", ...after.families],
        };
      },
    );
  };

type shown_program = {
  before: string,
  written: list(string),
  after: string,
};
let source_of = ({ before, written, after }) =>
  before
  ++ sprintf("let it : (%s) = ? in ", String.concat(~sep=", ", written))
  ++ after
  ++ "it";

let gen_program = rs => {
  let bindings = (n, names) =>
    List.fold(
      List.init(n, ~f=Fn.id),
      ~init=("", names),
      ~f=((bindings, names), _) => {
        let (binding, names) = gen_binding(names, rs);
        (bindings ++ binding, names);
      },
    );
  let (before, names) =
    bindings(
      1 + below(5, rs),
      {
        types: [],
        families: [],
      },
    );
  {
    before,
    written: List.init(2, ~f=_ => gen_type(~fuel=2, names, rs)),
    after: below(3, rs) == 0 ? "" : fst(bindings(1 + below(3, rs), names)),
  };
};

/* A type as it is written, where [ctx] is in scope. */
let read = (ctx: Ctx.t, written: string): Typ.t =>
  switch (parse_exp("(? : " ++ written ++ ")")) {
  | { term: Asc(_, ty), _ }
  | { term: Parens({ term: Asc(_, ty), _ }), _ } =>
    TypeDecl.close(ctx, Typ.resolve_vars(ctx, ty))
  | _ => Alcotest.fail("not an ascription: " ++ written)
  };

let law = (~count, name, holds) =>
  QCheck_alcotest.to_alcotest(
    QCheck.Test.make(
      ~name,
      ~count,
      QCheck.make(~print=source_of, gen_program),
      program => {
        let (ctx, ty) = last(source_of(program));
        holds(program, ctx, ty);
      },
    ),
  );

let same = (what, a, b) =>
  String.equal(a, b)
  || QCheck.Test.fail_reportf("%s: %s, not %s", what, a, b);

let hides = program =>
  String.is_substring(source_of(program), ~substring=hiding);

/* Whether what is shown reads as [ty], or has a tag that says it cannot be
   written there. Only a hidden type can need one: no variable here stands for
   no type but those bound in the type. */
let reads_as = (~hides, ctx, ty, shown) =>
  (
    String.exists(shown, ~f=c => Char.equal(c, '~') || Char.equal(c, '\''))
      ? hides : Typ.equal_up_to_aliases(ctx, read(ctx, shown), ty)
  )
  || QCheck.Test.fail_reportf("shown as %s", shown);

let laws = [
  law(
    ~count=300,
    "a type written out is shown as it was written, where it was",
    (program, _, _) => {
      let (ctx, ty) =
        last(
          source_of({
            ...program,
            after: "",
          }),
        );
      /* The printer puts in the parentheses a type needs. */
      let ty =
        Typ.map_term(
          ~f_typ=(continue, ty) => continue(Typ.strip_wrappers(ty)),
          ty,
        );
      let as_written =
        TyVar_Util.typ_as_written(ty)
        |> Haz3lcore.ErrorPrint.Print.typ(~ctx=Ctx.empty)
        |> one_line;
      same("as it is", shown(ctx, ty), as_written)
      && same("written out", shown(ctx, Typ.normalize(ctx, ty)), as_written);
    },
  ),
  law(
    ~count=600,
    "what is shown, read where it is shown, is the type",
    (program, ctx, ty) => {
      let reads_as = reads_as(~hides=hides(program), ctx);
      /* The types of the modules in scope too, as the context inspector shows
         them. */
      let modules =
        List.filter_map(["M", "N"], ~f=m =>
          Ctx.lookup_var(ctx, m)
          |> Option.map(~f=(v: Ctx.var_entry) => v.typ)
        );
      List.for_all([ty, ...modules], ~f=ty =>
        reads_as(ty, shown(ctx, ty))
        && reads_as(ty, shown(ctx, Typ.normalize(ctx, ty)))
      );
    },
  ),
  law(
    ~count=300,
    "what is shown where nothing is in scope has no name in it",
    (program, ctx, ty) =>
    reads_as(
      ~hides=hides(program),
      Ctx.empty,
      Typ.normalize(ctx, ty),
      shown(Ctx.empty, Typ.normalize(ctx, ty)),
    )
  ),
  law(
    ~count=300,
    "names change no comparison",
    (_, ctx, ty) => {
      let named = Typ.normalize(ctx, ty);
      let plain = Typ.nameless(named);
      switch (named.term, plain.term) {
      | (Prod([a, b]), Prod([a', b'])) =>
        let same_meet = (m, m') => Option.equal(Typ.fast_equal, m, m');
        Typ.fast_equal(named, plain)
        && Bool.equal(
             Typ.is_consistent(ctx, a, b),
             Typ.is_consistent(ctx, a', b'),
           )
        && Bool.equal(
             Typ.equal_up_to_aliases(ctx, a, b),
             Typ.equal_up_to_aliases(ctx, a', b'),
           )
        && same_meet(Typ.meet(ctx, a, b), Typ.meet(ctx, a', b'));
      | _ => QCheck.Test.fail_report("not a pair")
      };
    },
  ),
  law(
    ~count=200,
    "names change no result",
    ({ before, written, _ }, _, _) => {
      let casts =
        List.concat_map(["1", "[true]", "(1, true)", "fun x -> x"], ~f=v =>
          List.map(written, ~f=ty => sprintf("((%s : ?) : (%s))", v, ty))
        );
      let (_, elab) =
        Statics.mk(
          CoreSettings.on,
          Builtins.ctx_init(Some(Int)),
          parse_exp(before ++ "[" ++ String.concat(~sep=", ", casts) ++ "]"),
        );
      let plain = Exp.map_term(~f_typ=(_, ty) => Typ.nameless(ty), elab);
      Exp.fast_equal(
        Test_Evaluator_Prelude.evaluate(elab),
        Test_Evaluator_Prelude.evaluate(plain),
      );
    },
  ),
];

let tests = (
  "Statics.Naming",
  kept_tests @ unseen_tests @ shown_tests @ result_tests @ laws,
);
