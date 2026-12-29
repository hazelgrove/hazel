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
    ["Tag(T)", "R(Int, Bool)", "T"],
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
        names_in(TupleEntry.value(List.nth_exn(tys, 400))),
      );
      Alcotest.(check(list(string)))(
        "of the second",
        [],
        names_in(TupleEntry.value(List.nth_exn(tys, 401))),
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
  Haz3lcore.ErrorPrint.Print.typ_among(ctx, [ty], ty) |> one_line;

/* The type of `it` in [source], as it is, and written out. */
let shows = (name, source, expected) =>
  test(
    name,
    () => {
      let (ctx, ty) = last(source);
      Alcotest.(check(string))(source, expected, shown(ctx, ty));
      Alcotest.(check(string))(
        "written out, " ++ source,
        expected,
        shown(ctx, Typ.normalize(ctx, ty)),
      );
    },
  );

/* As [shows], with implicit quantifiers hidden. */
let shows_hidden = (name, source, expected) =>
  test(
    name,
    () => {
      let (ctx, ty) = last(source);
      Haz3lcore.TypToSegment.typ_to_segment(
        ~settings=
          Haz3lcore.ProjectorInfo.seg_settings(
            ~inline=true,
            ~show_implicit_quantifiers=false,
          ),
        ~ctx,
        ty,
      )
      |> Haz3lcore.Printer.of_segment(~holes="?")
      |> Alcotest.(check(string))(source, expected);
    },
  );

let error_says = (source, phrase) => {
  let (infos, _) =
    Statics.mk(
      CoreSettings.on,
      Builtins.ctx_init(Some(Int)),
      AtOnce.exp(source),
    );
  let msgs = Haz3lcore.ErrorPrint.all(infos) |> List.map(~f=one_line);
  if (!List.exists(msgs, ~f=String.is_substring(_, ~substring=phrase))) {
    Alcotest.failf(
      "%s\nexpected %s in %s",
      source,
      phrase,
      String.concat(~sep="\n", msgs),
    );
  };
};

let shown_tests = [
  test("Earlier tuple bindings name the module in later annotations", () => {
    let def = "module M = {type T=Int} in ";
    let whole = "(M, [?, ?, ?])";
    let check = (tuple, pattern, name) => {
      let expect = "inconsistent type (" ++ name ++ ", Int)";
      let body = "((c, 1) : String)";
      error_says(
        def ++ "let " ++ pattern ++ " = " ++ tuple ++ " in " ++ body,
        expect,
      );
      error_says(
        def
        ++ "case "
        ++ tuple
        ++ " | "
        ++ pattern
        ++ " => "
        ++ body
        ++ " | _ => \"\" end",
        expect,
      );
    };
    List.iter(["n.T", "M.T"], ~f=first =>
      List.iter(["n.T", "M.T"], ~f=second =>
        check(
          whole,
          "(n, [a:" ++ first ++ ", b:" ++ second ++ ", c])",
          String.equal(first, "n.T") && String.equal(second, "n.T")
            ? "n.T" : "M.T",
        )
      )
    );
    check("(xs=[?,?,?], m=M)", "(m=n, xs=[a:n.T, b:M.T, c])", "M.T");
    check("(M, M, [?,?,?])", "(n, k, [a:n.T, b:k.T, c])", "M.T");
    check(
      "(module K={type T=Int} in (K, K, [?,?,?]))",
      "(n, k, [a:n.T, b:k.T, c])",
      "n.T",
    );
    check(whole, "(n:{type T=Int}, [a:n.T, b:M.T, c])", "Int");
    check("({type T=Int}, [?,?,?])", "(n, [a:n.T, b:M.T, c])", "Int");
  }),
  test("An anonymous field keeps its name beside a named projection", () => {
    let def = "type A = (A..x, y=A..x, x=Int) in ";
    let fields = "(u, y=_, x=_, z=_)";
    List.iter(
      ["if true then p else q", "if true then q else p"],
      ~f=join => {
        error_says(
          def
          ++ "let p : (A ... (z=Int)) = ? in let q : (?, y=?, x=?, z=?) = ? in let "
          ++ fields
          ++ " = "
          ++ join
          ++ " in (u : Bool)",
          "inconsistent type A..x",
        );
        error_says(
          def
          ++ "let p : [(A ... (z=Int))] = ? in let q : [(?, y=?, x=?, z=?)] = ? in case "
          ++ join
          ++ " | "
          ++ fields
          ++ " :: _ => (u : Bool) | _ => false end",
          "inconsistent type A..x",
        );
      },
    );
  }),
  Alcotest.test_case(
    "Selecting from a type with one dot",
    `Quick,
    () => {
      error_says(
        "type Person=(age=Int) in (1:Person.age)",
        "Use Person..age",
      );
      List.iter(
        [
          "(1:Int.T)",
          "type L=[Int] in (1:L.T)",
          "let f:poly a -> a.T -> Int=typfun a -> fun _ -> 1 in f",
          "type S={type U=Int} in (1:S.T)",
          "type T=(a=Int) in (1:T.b)",
        ],
        ~f=source =>
        error_says(source, "A single dot selects from a module value")
      );
      let src = "type S={type T=Int} in module m:S={type T=Int} in (1:S.T)";
      error_says(src, "S is a signature");
      error_says(src, "for example m.T");
      error_says(src, "use S..T");
      error_says("module M={type T=Int} in (1:M..T)", "M is a module");
    },
  ),
  shows(
    "The readable alias can be beyond another hidden name",
    "module M={type T=+X+Y(T)} in type B=M.T in type C=B in let it:M.T=X in module M={} in type B=Int in it",
    "C",
  ),
  shows(
    "The readable alias can go through an earlier sibling",
    "module M={type A=Int;type B=A} in type U=M.A in let it:M.B=1 in module M={} in it",
    "U",
  ),
  shows(
    "A type alias can replace the prefix of a recursive entry",
    "module M={type T=(a=+X+Y(T..a));let x:T..a=X} in type U=M.T in let it=M.x in module M={} in it",
    "U..a",
  ),
  shows(
    "A second name can be an exported submodule",
    "module A={type T=Int;let x:T=1} in module P={module Alias=A} in let it=A.x in module A={} in it",
    "P.Alias.T",
  ),
  shows(
    "A second name can be under an application",
    "module M={type F(a)={type T=a}} in module N=M in let it=(1:M.F(Int)..T) in module M={} in it",
    "N.F(Int)..T",
  ),
  shows(
    "A readable name at the next argument of a recursive family",
    "type T=+K+S(T) in type R(a)={type U=a;module Next:R(T)} in module M:R(Int)=? in let it:T=K in type T=Int in it",
    "M.Next.U",
  ),
  shows(
    "A hidden module with no alias leaves a finite recursive type",
    "module M={type T=+X+Y(T);let x:T=X} in let it=M.x in module M={} in it",
    "rec T -> (+ X + Y(T))",
  ),
  shows(
    "A chain of sibling aliases agrees at the first name",
    "module M={type A=Int;type B=A;type C=B} in let it=[(1:M.A),(1:M.C)] in it",
    "[M.A]",
  ),
  shows(
    "A second module name keeps all the earlier sibling names",
    "module M={module X={type A=Int;type B=A;type C=B}} in module N=M in let it=[(1:N.X.C),(1:M.X.A)] in it",
    "[M.X.A]",
  ),
  shows(
    "A chain of type functions retains the argument of the shared name",
    "module M={type A(a)=[a];type B=A;type C=B} in let it=[([]:M.A(Int)),([]:M.C(Int))] in it",
    "[M.A(Int)]",
  ),
  shows(
    "An applied sibling is another name of the application",
    "module M={type A(a)=[a];type B=A(Int);type C=B} in let it=[([]:M.A(Int)),([]:M.C)] in it",
    "[M.A(Int)]",
  ),
  shows(
    "A submodule is a second name after its enclosing module leaves",
    "module M={type T=Int;let x:T=1} in let it=(module P={module N=M} in P.N.x) in it",
    "M.T",
  ),
  shows(
    "A module agrees with its second name under a projection",
    "module M={type T=Int;let x:T=1} in module P={module N=M} in let it=[M.x,P.N.x] in it",
    "[M.T]",
  ),
  shows(
    "Two names of a local module leave together",
    "module P=(module L={type T=Int;let x:T=1} in {module I=L;module J=L}) in let it=[P.I.x,P.J.x] in it",
    "[P.I.T]",
  ),
  shows(
    "A module path with a root that also spells an atomic type reads back",
    "module Int={type T=Bool;let x:T=true} in let it=Int.x in it",
    "Int.T",
  ),
  shows(
    "An exported proposition can be the only name for a hidden capture",
    "module A={let x=true} in let it={type P=proof_of A.x end} in module A={} in it",
    "{ type P = it.P }",
  ),
  shows(
    "A proposition uses the name still in scope after a shadow",
    "module A={let x=true} in let saved:proof_of A.x end=? in module B=A in module A={let x=false} in let it=saved in it",
    "proof_of B.x end",
  ),
  shows(
    "A proposition keeps the outer value by its type alias when its owner is hidden",
    "module A={let x=true} in let saved={type P=proof_of A.x end;let y=1} in type S=proof_of A.x end in module A={} in let it=saved in it",
    "{ type P = S; let y:Int }",
  ),
  shows(
    "A proposition uses a type alias when a scalar would be captured",
    "let x=true in let saved:proof_of x end=? in type P=proof_of x end in let x=1 in let it=saved in it",
    "P",
  ),
  shows(
    "A second name for a whole quoted prefix",
    "module A={module I={let x=true}} in let saved:proof_of A.I.x end=? in let b=A.I in module A={} in let it=saved in it",
    "proof_of b.x end",
  ),
  shows(
    "A quoted alias can be longer than the original name",
    "module A={let x=true} in let saved:proof_of A.x end=? in module P={module J=A} in module A={} in let it=saved in it",
    "proof_of P.J.x end",
  ),
  shows(
    "A binder in a quotation can hide one of two aliases",
    "module A={let x=true} in let saved:proof_of let b=false in A.x end=? in module C=A in let b=A in module A={} in let it=saved in it",
    "proof_of let b = false in C.x end",
  ),
  shows(
    "A sibling type in a proposition gets its module's name",
    "module M={type T=Bool;let x=proof_object (true:T) end} in let it=M.x in it",
    "proof_of(true:M.T) end",
  ),
  shows(
    "A local path in a proposition becomes its definition",
    "let it=(module M={type T=Bool} in proof_object (true:M.T) end) in it",
    "proof_of(true:Bool) end",
  ),
  shows(
    "A second name under a type application can leave a block",
    "module M={type F(a)={type T=a}} in let it=(module N=M in (1:N.F(Int)..T)) in it",
    "M.F(Int)..T",
  ),
  shows(
    "Rebasing the callee still closes over the argument",
    "module M={type F(a)=(t=a)} in let it=(module N=M in module Q={type T=Int} in (1:N.F(Q.T)..t)) in it",
    "M.F(Int)..t",
  ),
  shows(
    "A value cannot inherit the name of a reordered type member",
    "type A=Int in let m=if true then {type X=A; let x=1} else {let x=1; type X=A} in let it=m.x in it",
    "Int",
  ),
  shows(
    "A nested field keeps its module path when a signature is reordered",
    "module A={type T=Int; let x:T=1} in module B={type T=Int; let x:T=1} in let m=if true then {module N={let x=A.x; let y=B.x}} else {module N={let y=B.x; let x=A.x}} in let it=m.N.x in it",
    "A.T",
  ),
  test("An applied type member can tell us a later value is scalar", () => {
    error_says(
      "type p=(t=Bool) in let it:{type I(a)=a;let p:I(Int);let y:p..t}=? in (it:Bool)",
      "let y:p..t",
    );
    error_says(
      "type p=(t=Bool) in let it={type I(a)=a;let p:I(Int)=1;let y:p..t=true} in (it:Bool)",
      "let y:p..t",
    );
  }),
  Alcotest.test_case(
    "A recursive entry can be read at its binder beside a module", `Quick, () =>
    error_says(
      "module T = { type a = Bool } in (true : (rec T -> (a=Int, b=T..a))..b)",
      "rec T -> (a=Int, b=T..a)",
    )
  ),
  test(
    "the closed signature carries only the declared type of an annotated member",
    () => {
    List.iter(
      ["let x : a : Int", "let (x : a) : Int", "module M : a : Int"],
      ~f=item => {
        let src =
          "let g = fun (m : (abs a -> { "
          ++ item
          ++ " })(Bool)) -> (m : String) in g";
        error_says(src, "Expecting type Int but got inconsistent type a");
        let name =
          String.is_prefix(item, ~prefix="let") ? "let x" : "module M";
        error_says(src, "got inconsistent type { " ++ name ++ ":Int }");
      },
    )
  }),
  test("a synthesized capitalized member is declared with module", () => {
    error_says(
      "let f = fun (a : { let x : Int; ? }) -> fun (b : { module P : Int; ? }) -> let c = if true then b else a in (c : Int) in f",
      "module P:Int",
    );
    error_says(
      "let f = fun (a : { let x : Int; ? }) -> fun (b : { module P : Int; ? }) -> let c = if true then a else b in (c : Int) in f",
      "module P:Int",
    );
    let item = Sig.item_of_member(Val("P", Typ.fresh_atom(Int)));
    Alcotest.(check(bool))(
      "the member of a module value",
      true,
      switch (item.term) {
      | SigModule(_) => true
      | _ => false
      },
    );
  }),
  test("names stored by a join are relative to the signature", () => {
    error_says(
      "let m = { type T = Int; let x : T = 1; let y = if true then x else 1 } in (m : Int)",
      "let y:T",
    );
    error_says(
      "module B = { module I = { type T = Int; let x : T = 1 }; module J = I; let y = if true then I.x else J.x } in (B.y : String)",
      "got inconsistent type B.I.T",
    );
    error_says(
      "module B = { module I = { type T = Int; type F(a) = (a, a) }; module J = I; let y = if true then ((1, 1) : I.F(I.T)) else ((1, 1) : J.F(J.T)) } in (B.y : String)",
      "got inconsistent type B.I.F(B.I.T)",
    );
  }),
  shows(
    "a sibling name survives joining a list",
    "module M = { type T = Int; let x : T = 1; let y = [x, 1] } in let it = M.y in it",
    "[M.T]",
  ),
  shows(
    "a sibling name survives matching",
    "module M = { type T = Int; let x : T = 1; let y = case true | true => x | false => 1 end } in let it = M.y in it",
    "M.T",
  ),
  shows(
    "a path rooted at a sibling of a value module",
    "let m = { module P = { type T = Int; let v : T = 1 }; let y = if true then P.v else 1 } in let it = m.y in it",
    "m.P.T",
  ),
  test(
    "an error chooses names where it occurred, even when a builtin is shadowed",
    () => {
    error_says(
      "let x = if true then (Ctrl : KeyMod) else (Ctrl : (+ Meta + Ctrl + Shift + Alt)) in type KeyMod = Int in let y : KeyMod = x in y",
      "Expecting type KeyMod but got inconsistent type + Meta + Ctrl + Shift + Alt",
    );
    error_says(
      "let x = if true then (Some(1) : Option(Int)) else (None : (+ None + Some(Int))) in type Option(a) = Int in let y : Option(Int) = x in y",
      "Expecting type Option(Int) but got inconsistent type + None + Some(Int)",
    );
  }),
  test("an error showing a join can refer to a sibling module", () => {
    error_says(
      "({ module I = { type T = Int; let x : T = 1 }; let y = if true then I.x else 1 } : Int)",
      "Expecting type Int but got inconsistent type { module I:",
    );
    error_says(
      "({ module I = { type T = Int; let x : T = 1 }; module J = I; let y = if true then I.x else J.x } : String)",
      "Expecting type String but got inconsistent type { module I:",
    );
  }),
  shows(
    "Expanding a family before or after reading its argument as a sibling",
    "type G(a) = (a, a) in type U = { type T = ?; let v : G(T) } in let it : U = ? in it",
    "U",
  ),
  shows(
    "A name under an implicit `poly`",
    "type Age = Int in let it : a -> Age = fun x -> 1 in it",
    "a -> Age",
  ),
  shows_hidden(
    "A name under an implicit `poly` that is hidden",
    "type Age = Int in let it : a -> Age = fun x -> 1 in it",
    "a -> Age",
  ),
  shows_hidden(
    "A module's type in a member that its signature's line quantifies",
    "module M : { type T = Int; let id : (a, T) -> a } = { type T = Int; let id = fun (x, y) -> x } in let it = M.id in it",
    "(a, M.T) -> a",
  ),
  shows_hidden(
    "As written by the module's second name",
    "module M : { type T = Int; let id : (a, T) -> a } = { type T = Int; let id = fun (x, y) -> x } in let n = M in let it : n.T -> Int = fun x -> n.id((1, x)) in it",
    "n.T -> Int",
  ),
  shows_hidden(
    "By the second name where the first one cannot be read",
    "module M : { type T = Int; let id : (a, T) -> a } = { type T = Int; let id = fun (x, y) -> x } in let n = M in module M = { let z = 1 } in let it = n.id in it",
    "(a, n.T) -> a",
  ),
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
    "A path still visible four modules down",
    "module A = { type T = Int; let x : T = 1 } in module P = { module Q = { module R = { module S = { type U = A.T } } } } in let it = A.x in module A = { type T = Int } in it",
    "P.Q.R.S.U",
  ),
  shows(
    "Deep paths through ordinary value members",
    "type T = Int in let v : { let a : { let b : { let c : { type U = T } } } } = ? in let it : T = 1 in type T = Bool in it",
    "v.a.b.c.U",
  ),
  {
    /* Sixteen definitions give the same type 32768 paths. */
    let names = List.init(15, ~f=i => "S" ++ Int.to_string(i));
    let declarations =
      List.mapi(names, ~f=(i, name) =>
        "type S"
        ++ Int.to_string(i + 1)
        ++ " = { module L : "
        ++ name
        ++ "; module R : "
        ++ name
        ++ " } in "
      );
    shows(
      "Shared signatures need only one path from the same root",
      "type T = Int in type S0 = { type U = T } in "
      ++ String.concat(declarations)
      ++ "module P : S15 = ? in let it : T = 1 in type T = Bool in it",
      "P" ++ String.concat(List.map(names, ~f=_ => ".L")) ++ ".U",
    );
  },
  shows(
    "A recursive module has a finite path to its own type member",
    "type T = Int in type S = { module N : S; type U = T } in module Root : S = ? in let it : T = 1 in type T = Bool in it",
    "Root.U",
  ),
  shows(
    "A recursive family can change its arguments at every step",
    "type T = Int in type S(a) = { module N : S([a]) } in module Root : S(Int) = ? in let it : T = 1 in type T = Bool in it",
    "Int",
  ),
  shows(
    "A hidden root does not hide a sibling with the same signature",
    "type T = Int in type S = { type U = T } in module Root : S = ? in module Other : S = ? in let it : T = 1 in type T = Bool in module Other = {} in it",
    "Root.U",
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
  {
    /* What a function gives is kept by its argument once a type is large. */

    let many = String.concat(List.init(60, ~f=_ => "F(Int), "));
    shows(
      "Arguments that differ in their names alone, in a large type",
      "type Age = Int in type Size = Int in type F(a) = (a, a) in let it : ("
      ++ many
      ++ "F(Age), F(Size)) = ? in it",
      "(" ++ many ++ "F(Age), F(Size))",
    );
  },
  shows(
    "The name that a hidden name of a recursive type has for it",
    "type V = + L + N(Int, V) in type R(b) = + L + N(b, R(b)) in module M = { type T = V; type U = R(Int); type F(b) = b } in let it : (M.T, M.U) = ? in module M = { type T = Int } in it",
    "(V, R(Int))",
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
        root: TypeRoot(label),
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
    "A binder of the name of an outer alias",
    "type T = Int in type U = T in type F = poly T -> (T, U) in let it : F = ? in type F = Int in type U = Int in it",
    "poly T -> (T, Int)",
  ),
  shows(
    "A hidden variable in an argument that the type does not depend on",
    "type Tag(a) = Int in type R(a) = [a] in typfun c -> let it : (Tag([c]), R(Int)) = ? in typfun c -> it",
    "(Tag([?]), R(Int))",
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
  shows(
    "A hidden nested module path resolves relative to its own signature",
    "module it = { type A = String; module P = { type A = Int; module M = { type T = A }; module Inner = { let x : M.T = 1; module M = { type T = Bool } } } } in it",
    "{ type A = String; module P:{ type A = Int; module M:{ type T = A }; module Inner:{ let x:M.T; module M:{ type T = Bool } } } }",
  ),
  shows(
    "A hidden doubly-nested module path does not mis-index into an inner A",
    "module it = { type A = String; module P = { type A = Int; module M = { module N = { type T = A } }; module Inner = { type A = Bool; let x : M.N.T = 1; module M = { module N = { type T = Bool } } } } } in it",
    "{ type A = String; module P:{ type A = Int; module M:{ module N:{ type T = A } }; module Inner:{ type A = Bool; let x:M.N.T; module M:{ module N:{ type T = Bool } } } } }",
  ),
  shows(
    "A hidden module path through a sibling signature alias resolves",
    "module it = { type S = { type T = Int }; module M : S = { type T = Int }; module Inner = { let x : M.T = 1; module M = { type T = Bool } } } in it",
    "{ type S = { type T = Int }; module M:S; module Inner:{ let x:M.T; module M:{ type T = Bool } } }",
  ),
  shows(
    "So does one that a module before it hides",
    "module it = { type A = String; module P = { type A = Int; module M = { type T = A; let v : T = 1 }; let v = M.v; module Inner = { module M = { type T = Bool }; let x = v } } } in it",
    "{ type A = String; module P:{ type A = Int; module M:{ type T = A; let v:T }; let v:M.T; module Inner:{ module M:{ type T = Bool }; let x:A } } }",
  ),
  shows(
    "And where the name of its definition is hidden too",
    "module it = { type A = String; module P = { type A = Int; module M = { module N = { type T = A; let v : T = 1 } }; let v = M.N.v; module Inner = { type A = Bool; module M = { module N = { type T = Bool } }; let x = v } } } in it",
    "{ type A = String; module P:{ type A = Int; module M:{ module N:{ type T = A; let v:T } }; let v:M.N.T; module Inner:{ type A = Bool; module M:{ module N:{ type T = Bool } }; let x:Int } } }",
  ),
  shows(
    "And in a module at a signature that goes by a name",
    "module it = { type S = { type T = Int; let v : T }; module M : S = { type T = Int; let v = 1 }; let v = M.v; module Inner = { module M = { type T = Bool }; let x = v } } in it",
    "{ type S = { type T = Int; let v:T }; module M:S; let v:M.T; module Inner:{ module M:{ type T = Bool }; let x:Int } }",
  ),
  shows(
    "A type member hidden by a poly binder inside the signature",
    "type F(a) = poly T -> a in module it = { type T = Int; let x : F(T) = typfun T -> 1 } in type F = Bool in it",
    "{ type T = Int; let x:poly T -> Int }",
  ),
  shows(
    "A type member directly under a poly binder inside the signature",
    "module it = { type T = Int; let x = (type F(a) = poly T -> a in let z : F(T) = typfun T -> 1 in z) } in it",
    "{ type T = Int; let x:poly T -> Int }",
  ),
  shows(
    "A type member path stays readable beside a later module member",
    "module it = { type T = (a=Int, b=Bool); let v : T..a = 1; module T = { type a = String }; let w = v } in it",
    "{ type T = (a=Int, b=Bool); let v:T..a; module T:{ type a = String }; let w:T..a }",
  ),
  shows(
    "A module member path stays readable beside a later type member",
    "module it = { module M = { type T = Int; let v : T = 1 }; let a = M.v; type M = { type T = Bool }; let b = a } in it",
    "{ module M:{ type T = Int; let v:T }; let a:M.T; type M = { type T = Bool }; let b:M.T }",
  ),
  test("A shadowed type function with a large DAG argument finishes fast", () => {
    let n = 20;
    let defs =
      String.concat(
        List.init(n, ~f=i =>
          sprintf("type T%d = (T%d, T%d) in ", i + 1, i, i)
        ),
      );
    let shadows =
      String.concat(
        List.init(n + 1, ~f=i => sprintf("type T%d = Bool in ", i)),
      );
    let src =
      sprintf(
        "type F(a) = Int in type T0 = Int in %s let it : F(T%d) = 1 in type F = Bool in %s it",
        defs,
        n,
        shadows,
      );
    let (ctx, ty) = last(src);
    Alcotest.(check(string))("result", "Int", shown(ctx, ty));
  }),
  shows(
    "A recursive type leaving a second-name scope keeps its canonical name",
    "module A = { type T = + L + N(Int, T); let x : T = L } in let it = (module B = A in case B.x | L => B.x | N(_, t) => t end) in it",
    "A.T",
  ),
  shows(
    "A parameterized recursive type leaving a second-name scope keeps its canonical name and argument",
    "module A = { type T = Bool; type Tree(a) = + L + N(a, Tree(a)); let x : Tree(T) = L } in let it = (module B = A in case B.x | L => B.x | N(_, t) => t end) in it",
    "A.Tree(A.T)",
  ),
  shows(
    "The argument of a name that discards it, out of the scope of its module",
    "type Tag(a) = Int in let (a : ?, it) = (module M = { type T = Bool } in let p : ({ let x : Int }, Tag(M.T)) = ({ let x = 1 }, 1) in p) in it",
    "Tag(Bool)",
  ),
  shows(
    "The argument of a name that discards it, a type of a module by its second name",
    "type Tag(a) = Int in module A = { type T = Bool } in let (a : ?, it) = (module B = A in let p : ({ let x : Int }, Tag(B.T)) = ({ let x = 1 }, 1) in p) in it",
    "Tag(A.T)",
  ),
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
    ~ctx=Haz3lcore.ExpToSegment.in_scope_everywhere,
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
    "fun (x:Int):Int -> x",
  ),
  results(
    "A builtin type",
    "type T = Int in fun (x : Option(T)) -> x",
    "fun (x:Option(Int)):Option(Int) -> x",
  ),
  results(
    "A builtin type inside a type function that binds its name",
    "type O = Option(Int) in typfun Option -> fun (x : (Option, O)) -> x",
    "typfun Option -> fun (x:(Option, (None + Some(Int)))):(Option, (None + Some(Int))) -> x",
  ),
  results(
    "A builtin type inside a module value that shadows its name",
    "type T = Option(Int) in { type Option(a) = Bool; let f = fun (x : T) -> x }",
    "{ type Option = abs a -> Bool; let f = fun (x:(None + Some(Int))):(None + Some(Int)) -> x }",
  ),
  results(
    "A builtin type inside a module value that shadows its name with a plain type",
    "type T = Option(Int) in { type Option = Int; let f = fun (x : T) -> x }",
    "{ type Option = Int; let f = fun (x:(None + Some(Int))):(None + Some(Int)) -> x }",
  ),
];

/* ==================== Names that meet ==================== */

/* The names that disagree of [ty] or of a part of it, each two as the inspector
   has them beside that type. */
let note = (ctx: Ctx.t, ty: Typ.t): string => {
  let notes = ref([]);
  TypWalk.each(
    ty =>
      Naming.disagreement(ctx, ty)
      |> Option.iter(~f=((x, y)) =>
           notes := [shown(ctx, x) ++ " and " ++ shown(ctx, y), ...notes^]
         ),
    ty,
  );
  String.concat(~sep="; ", List.rev(notes^));
};

let named_as = (source: string): (string, string) => {
  let (ctx, ty) = last(source);
  (shown(ctx, ty), note(ctx, ty));
};

/* [its] are the same things put together in different ways: each is shown as
   [ty], with [said] beside it. */
let together = (name, ~said="", before, its, ty) =>
  test(name, () =>
    List.iter(
      its,
      ~f=it => {
        let source = sprintf("%slet it = %s in it", before ++ " ", it);
        Alcotest.(check(pair(string, string)))(
          source,
          (ty, said),
          named_as(source),
        );
        /* The same written out, as an elaboration has it. */
        let (ctx, own) = last(source);
        Alcotest.(check(pair(string, string)))(
          "written out: " ++ source,
          (ty, said),
          {
            let ty = Typ.normalize(ctx, own);
            (shown(ctx, ty), note(ctx, ty));
          },
        );
      },
    )
  );

let point_and_vector = "module Point = { type T = (Int, Int); let origin : T = (0, 0) } in module Vector = { type T = (Int, Int); let velocity : T = (1, 1) } in let p = Point.origin in let v = Vector.velocity in";
let identities = "type Id = poly a -> a -> a in type Same = poly a -> a -> a in let f : Id = fun x -> x in let g : Same = fun x -> x in";
let ages = "type Age = Int in type Size = Int in let a : Age = 1 in let s : Size = 2 in";
let point_or_vector = "Point.T and Vector.T";
let age_or_size = "Age and Size";

let nested = "module P = { module N = { type T = Int; let x : T = 1 } } in module Q = { module K = { type T = Int; let x : T = 2 } } in";
let together_tests = [
  together(
    "Disagreement follows the member in either order of the branches",
    ~said="Age and Size",
    ages,
    [
      "(if true then {let x=a;let y=s} else {let y=a;let x=s}).x",
      "(if false then {let y=a;let x=s} else {let x=a;let y=s}).x",
    ],
    "Int",
  ),
  together(
    "the paths in a disagreement are relative to the signature",
    ~said="M.A and M.B",
    "module M = { type A = Int; type B = Int; let a : A = 1; let b : B = 2; let x = if true then a else b } in",
    ["M.x"],
    "Int",
  ),
  together(
    "neither of two nested paths wins by being last",
    ~said="P.N.T and Q.K.T",
    nested,
    ["if true then P.N.x else Q.K.x", "if true then Q.K.x else P.N.x"],
    "Int",
  ),
  together(
    "nested paths disagree in either list order",
    ~said="P.N.T and Q.K.T",
    nested,
    ["[P.N.x, Q.K.x]", "[Q.K.x, P.N.x]"],
    "[Int]",
  ),
  together(
    "a longer path and a shorter path disagree",
    ~said="M.T and P.N.T",
    nested ++ " module M = { type T = Int; let x : T = 2 } in",
    ["if true then M.x else P.N.x", "if true then P.N.x else M.x"],
    "Int",
  ),
  test(
    "paths with one root disagree in label order regardless of interning", () =>
    List.iter(
      ["1", "2", "3", "4"],
      ~f=i => {
        let p = "P" ++ i;
        let q = "Q" ++ i;
        ignore(TypHash.of_string(q));
        let src =
          sprintf(
            "module M = { type %s = Int; type %s = Int; let a : %s = 1; let b : %s = 2 } in let it = [M.a, M.b] in it",
            p,
            q,
            p,
            q,
          );
        Alcotest.(check(pair(string, string)))(
          src,
          ("[Int]", "M." ++ p ++ " and M." ++ q),
          named_as(src),
        );
      },
    )
  ),
  together(
    "Two names give the structure",
    ~said=point_or_vector,
    point_and_vector,
    [
      "[Point.origin, Vector.velocity]",
      "[Vector.velocity, Point.origin]",
      "[p, v, p]",
      "p :: [v]",
      "v :: [p]",
      "[p] @ [v]",
      "[v] @ [p]",
      "[if true then p else v]",
      "[case 1 | 1 => v | _ => p end]",
    ],
    "[(Int, Int)]",
  ),
  together(
    "A third does not bring one of them back",
    ~said=point_or_vector,
    point_and_vector,
    [
      "p :: (v :: [p])",
      "p :: (p :: [v])",
      "v :: (p :: [p])",
      "[p, if true then v else p]",
      "[if true then (if true then p else v) else p]",
      "([p] @ [v]) @ [p]",
      "[(0, 0)] @ (p :: (v :: [p]))",
    ],
    "[(Int, Int)]",
  ),
  together(
    "The same name stays, and stays beside none",
    point_and_vector,
    ["[p, p]", "[p, (1, 2)]", "[(1, 2), p]", "(1, 2) :: [p]", "p :: []"],
    "[Point.T]",
  ),
  together(
    "Of the whole type",
    ~said=age_or_size,
    ages,
    ["if true then a else s", "if true then s else a"],
    "Int",
  ),
  together(
    "Two names of a polymorphic type",
    ~said="Id and Same",
    identities,
    ["[f, g]", "[g, f]", "f :: [g]", "[g] @ [f]"],
    "[poly a -> a -> a]",
  ),
  together(
    "One name of a polymorphic type",
    identities,
    ["[f, f]", "f :: [f]"],
    "[Id]",
  ),
  together(
    "Each part has its own names",
    ~said=age_or_size,
    ages,
    ["[(a, s), (s, s)]", "[(s, s), (a, s)]", "(a, s) :: [(s, s)]"],
    "[(Int, Size)]",
  ),
  together(
    "A name for another name is the same name",
    ages ++ " type Years = Age in let y : Years = 3 in",
    ["[a, y]", "[y, a]", "y :: [a]", "a :: (y :: [1])"],
    "[Age]",
  ),
  together(
    "What two names both stand for is a name of both",
    "type Num = Int in type Years = Num in type Hours = Num in let n : Num = 1 in let y : Years = 1 in let h : Hours = 1 in",
    ["[y, h]", "[h, y]", "[n, y, h]", "h :: (n :: [y])", "y :: (h :: [n])"],
    "[Num]",
  ),
  together(
    "Another name of the module",
    point_and_vector ++ " module P = Point in",
    ["[p, P.origin]", "[P.origin, p]"],
    "[Point.T]",
  ),
  together(
    "A name for an application is at home in it",
    "type Found = Option(Int) in let f : Found = None in",
    [
      "[f, None@<Int>]",
      "[None@<Int>, f]",
      "[f, Some@<Int>(1)]",
      "[Some@<Int>(1), f]",
    ],
    "[Option(Int)]",
  ),
  together(
    "The arguments of one name",
    ~said=age_or_size,
    ages
    ++ " let some_a = Some(a) in let some_s : Option(Size) = Some(s) in let o : Option(Age) = None in",
    ["[o, some_s]", "[some_s, o]"],
    "[Option(Int)]",
  ),
  together(
    "What one says of an argument and the other does not",
    "type Either(a, b) = + Left(a) + Right(b) in let l : Either(Int, ?) = Left(1) in let r : Either(?, Bool) = Right(true) in",
    ["[l, r]", "[r, l]"],
    "[Either(Int, Bool)]",
  ),
  together(
    "Three names",
    ~said=age_or_size,
    ages ++ " type Weight = Int in let w : Weight = 3 in",
    ["[a, s, w]", "[w, s, a]", "s :: (w :: [a])"],
    "[Int]",
  ),
  together(
    "A name hides what its parts are called",
    ~said=age_or_size,
    ages ++ " type Pair = (Age, Size) in let p : Pair = (a, s) in",
    ["[p, (s, s)]", "[(s, s), p]"],
    "[Pair]",
  ),
  together(
    "What one name hides comes back when names disagree",
    ~said="",
    "type Pair(a) = (a, a) in type Same = Option((Int, Int)) in type Some = Same in type Other = Option((Int, Int)) in let pair : Option(Pair(Int)) = None in let same : Same = None in let some : Some = None in let other : Other = None in",
    [
      "([some] @ [pair, same]) @ [other]",
      "([pair] @ [some, same]) @ [other]",
      "[some] @ ([pair, same] @ [other])",
      "[other, same, pair, some]",
    ],
    "[Option(Pair(Int))]",
  ),
  together(
    "The names of an argument that the type has no use for",
    ~said="",
    "type Tag(a) = Int in type Age = Int in type One = Tag(Int) in type Two = Tag(Tag(One)) in let one : One = 1 in let two : Two = 2 in let tag : Tag(Age) = 3 in",
    [
      "[one, two, tag]",
      "[two, tag] @ [one]",
      "[one] @ [two, tag]",
      "tag :: [two, one]",
    ],
    "[Tag(Int)]",
  ),
  together(
    "The names cannot be read here",
    "let it = (type Age = Int in type Size = Int in let a : Age = 1 in let s : Size = 2 in [a, s]) in",
    ["it"],
    "[Int]",
  ),
  together(
    "A name that a module has for its own name",
    "module M = { type T = Int; type U = T; let t : T = 1; let u : U = 2 } in",
    ["[M.t, M.u]", "[M.u, M.t]"],
    "[M.T]",
  ),
  together(
    "An application that is its argument",
    ~said="",
    ages ++ " type F(a) = a in let x : F(Age) = 1 in let y : F(Size) = 2 in",
    ["[x, y]", "[y, x]"],
    "[F(Int)]",
  ),
  together(
    "An application that is its argument, out of its scope",
    ages,
    [
      "(type F(a) = a in let x : F(Age) = 1 in let y : F(Size) = 2 in [x, y])",
      "(type F(a) = a in let x : F(Age) = 1 in let y : F(Size) = 2 in [y, x])",
    ],
    "[Int]",
  ),
  together(
    "An argument that is not used, met where one says less",
    ages
    ++ " type F(a, b) = (a, Int) in let x : F(?, Age) = (?, 1) in let y : F(Int, ?) = (1, 1) in let z : F(Int, Size) = (1, 1) in",
    ["[x, y, z]", "[x, z, y]", "[y, z, x]", "[z, y, x]"],
    "[F(Int, Int)]",
  ),
  together(
    "Two names of a recursive type",
    ~said="A and B",
    "type A = + N + C(Int, A) in type B = + N + C(Int, B) in let a : A = ? in let b : B = ? in",
    ["[a, b]", "[b, a]", "a :: [b]", "[b, a, b]"],
    "[rec A -> (+ N + C(Int, A))]",
  ),
  together(
    "Two names of a recursive type, one unfolded further",
    ~said="A and B",
    "type A = + N + C(Int, A) in type B = + N + C(Int, + N + C(Int, B)) in let a : A = ? in let b : B = ? in",
    ["[a, b]", "[b, a]", "a :: [b]", "[b, a, b]"],
    "[rec A -> (+ N + C(Int, A))]",
  ),
  together(
    "Two names of a polymorphic type, each with a variable of its own",
    ~said="F and G",
    "type F = poly b -> [b] in type G = poly a -> [a] in let f : F = ? in let g : G = ? in",
    ["[f, g]", "[g, f]"],
    "[poly a -> [a]]",
  ),
  together(
    "Another name of the module that ends",
    ~said="Other.T and Outer.T",
    "module Outer = { type T = Int; let o : T = 1 } in module Other = { type T = Int; let x : T = 2 } in",
    [
      "(module N = Outer in let n : N.T = 1 in [n, Other.x])",
      "(module N = Outer in let n : N.T = 1 in [Other.x, n])",
    ],
    "[Int]",
  ),
  together(
    "A name at an unknown argument",
    ~said="Both and Pair",
    "type Both(a) = (a, a) in type Pair = (Int, Int) in let b : Both(?) = (?, ?) in let p : Pair = (1, 2) in",
    ["[p, b]", "[b, p]"],
    "[(Int, Int)]",
  ),
  test("Under a binder", () =>
    List.iter(
      ["[f, g]", "[g, f]"],
      ~f=it => {
        let (ctx, ty) =
          last(
            "type a = Int in type F(x) = (x, x) in type G(x) = (x, x) in let f : (poly a -> F(a)) = typfun a -> ? in let g : (poly a -> G(a)) = typfun a -> ? in let it = "
            ++ it
            ++ " in it",
          );
        Alcotest.(check(string))(it, "[poly a -> (a, a)]", shown(ctx, ty));
      },
    )
  ),
];

/* ==================== Laws ==================== */

let pick = (xs, rs) => QCheck.Gen.oneof_list(xs, rs);
let below = (n, rs) => QCheck.Gen.int_bound(n - 1, rs);

/* What a type can be written with at some place of a program. */
type names = {
  types: list(string),
  families: list(string),
  /* Each with the types `T`, `U`, the family `F` and a value `x` of them. */
  modules: list(string),
};
let without = (x, xs) =>
  List.filter(xs, ~f=y =>
    !String.equal(x, y) && !String.is_prefix(y, ~prefix=x ++ ".")
  );
/* [x], bound anew, as whatever [names] adds; what it was is no more to be
   named by it. */
let bind = (x, ~types=[], ~families=[], ~modules=[], names) => {
  types: types @ without(x, names.types),
  families: families @ without(x, names.families),
  modules: modules @ without(x, names.modules),
};
let bind_module = m =>
  bind(
    m,
    ~types=[m ++ ".T", m ++ ".U"],
    ~families=[m ++ ".F"],
    ~modules=[m],
  );

/* Each `poly` of a program binds a name of its own: a type of a family's
   definition can come to stand in another, whose variable it would hide. */
let binders = ref(0);

let rec gen_type = (~fuel, names, rs): string => {
  let sub = names => gen_type(~fuel=fuel - 1, names, rs);
  switch (fuel <= 0 ? below(4, rs) : below(18, rs)) {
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
    incr(binders);
    let a = sprintf("a%d", binders^);
    sprintf("(poly %s -> %s)", a, sub(bind(a, ~types=[a], names)));
  | 12 => sprintf("(+ A + B(%s))", sub(names))
  | 13 => sprintf("(l=%s, m=%s)", sub(names), sub(names))
  | 14 => "?"
  | 11 =>
    let x = pick(["T", "U"], rs);
    let def = sub(bind(x, names));
    let y = sub(bind(x, ~types=[x], names));
    sprintf("{ type %s = %s; let y : %s; let z : %s }", x, def, y, x);
  | _ => List.is_empty(names.types) ? "Int" : pick(names.types, rs)
  };
};

/* A definition of [itself], in which that is the type itself, if it is in it. */
let gen_definition = (~itself, names, rs): string => {
  let ty = gen_type(~fuel=2, names, rs);
  below(4, rs) == 0 ? sprintf("+ Leaf + Node(%s, %s)", ty, itself) : ty;
};

/* A binding, and the names after it. A module can be bound to another's name, by
   `module` or by `let`. [abstract]: also a variable that stands for no type. */
let gen_binding = (~abstract, names, rs): (string, names) =>
  switch (below(abstract ? 5 : 4, rs)) {
  | 4 =>
    let x = pick(["T", "U"], rs);
    (sprintf("typfun %s -> ", x), bind(x, ~types=[x], names));
  | 0 =>
    let x = pick(["T", "U", "V"], rs);
    (
      sprintf(
        "type %s = %s in ",
        x,
        gen_definition(~itself=x, bind(x, names), rs),
      ),
      bind(x, ~types=[x], names),
    );
  | 1 =>
    let f = pick(["F", "G"], rs);
    let inside = bind("b", ~types=["b"], bind(f, names));
    (
      sprintf(
        "type %s(b) = %s in ",
        f,
        gen_definition(~itself=f ++ "(b)", inside, rs),
      ),
      bind(f, ~families=[f], names),
    );
  | 2 when !List.is_empty(names.modules) =>
    let (keyword, x) =
      pick([("module", "M"), ("module", "N"), ("let", "m")], rs);
    let other = pick(names.modules, rs);
    /* With its signature written there, what the other has besides is left out,
       and it is a module of its own. */
    let signature =
      below(2, rs) == 0
        ? ""
        : sprintf(
            " : { type T = %s.T; type U = %s.U; type F(b) = %s.F(b); let x : (T, U, F(T)) }",
            other,
            other,
            other,
          );
    (
      sprintf("%s %s%s = %s in ", keyword, x, signature, other),
      bind_module(x, names),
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
    /* What a signature leaves out has names of its own for what is kept. */
    let (signature, first, t', x') =
      below(2, rs) == 0
        ? ("", "", t, "(T, U, F(T))")
        : (
          sprintf(
            " : { type T = %s; type U = %s; type F(b) = %s; let x : (T, U, F(T)) }",
            t,
            u,
            f,
          ),
          sprintf("type Gone = %s; module Lost = { type T = Gone }; ", t),
          pick(["Gone", "Lost.T"], rs),
          pick(["(Gone, U, F(Lost.T))", "(Lost.T, U, F(Gone))"], rs),
        );
    (
      sprintf(
        "module %s%s = { %stype T = %s; type U = %s; type F(b) = %s; let x : %s = ? } in ",
        m,
        signature,
        first,
        t',
        u,
        f,
        x',
      ),
      bind_module(m, names),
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

let gen_bindings = (~abstract=false, n, names, rs) =>
  List.fold(
    List.init(n, ~f=Fn.id),
    ~init=("", names),
    ~f=((bindings, names), _) => {
      let (binding, names) = gen_binding(~abstract, names, rs);
      (bindings ++ binding, names);
    },
  );
let no_names = {
  types: [],
  families: [],
  modules: [],
};

let gen_program = rs => {
  binders := 0;
  let bindings = (n, names) => gen_bindings(n, names, rs);
  let (before, names) = bindings(1 + below(5, rs), no_names);
  {
    before,
    written: List.init(2, ~f=_ => gen_type(~fuel=2, names, rs)),
    after: below(3, rs) == 0 ? "" : fst(bindings(1 + below(3, rs), names)),
  };
};

/* A type as it is written, where [ctx] is in scope. */
let read = (ctx: Ctx.t, written: string): Typ.t => {
  /* A sum that starts with `+` is no type after a `:` as it stands. */
  let written =
    String.is_prefix(written, ~prefix="+") ? "(" ++ written ++ ")" : written;
  switch (parse_exp("(? : " ++ written ++ ")")) {
  | { term: Asc(_, ty), _ }
  | { term: Parens({ term: Asc(_, ty), _ }), _ } =>
    TypeDecl.close(ctx, Typ.resolve_vars(ctx, ty))
  | _ => Alcotest.fail("not an ascription: " ++ written)
  };
};

let law = (~quick=3, ~count, name, holds) =>
  QuickAndSlow.law(
    ~quick,
    ~count,
    name,
    QCheck.make(~print=source_of, gen_program),
    program => {
      let (ctx, ty) = last(source_of(program));
      holds(program, ctx, ty);
    },
  );

let same = (what, a, b) =>
  String.equal(a, b)
  || QCheck.Test.fail_reportf("%s: %s, not %s", what, a, b);

/* The names in [shown] with a tag, which tells them from the name as it is
   read here. */
let tagged = (shown: string): list(string) => {
  let is_name = c => Char.is_alphanum(c) || Char.equal(c, '_');
  String.to_list(shown)
  |> List.fold(~init=("", []), ~f=((word, found), c) =>
       is_name(c)
         ? (word ++ Char.to_string(c), found)
         : (
           "",
           Char.equal(c, '~') || Char.equal(c, '\'')
             ? [word, ...found] : found,
         )
     )
  |> snd;
};

/* Whether [shown], without a tag in it, reads as [ty]. A tuple's entry `(?)` is
   shown without its parentheses. */
let reads_as_shown = (ctx, ty, shown) => {
  let as_shown = ty => Typ.as_shown(Typ.normalize(ctx, ty));
  Typ.equal_up_to_aliases(ctx, as_shown(read(ctx, shown)), as_shown(ty));
};

/* Each generated free name here is transparent. A hidden recursive name
   can be written out with a local rec binder. Reject a tag, which cannot
   be read back, even when the scope contains other recursive aliases. */
let reads_as = (ctx, ty, shown) =>
  List.is_empty(tagged(shown))
  && reads_as_shown(ctx, ty, shown)
  || QCheck.Test.fail_reportf(
       "shown as %s\nread as %s\nis %s",
       shown,
       Typ.pretty_print(read(ctx, shown)),
       Typ.pretty_print(ty),
     );

let laws =
  List.concat([
    [
      test("A hidden recursive type reads back through its local binder", () =>
        List.iter(
          [
            "type Tree(a)=+L+N(a,Tree(a)) in let it:Tree(Int)=L in type Tree=Int in it",
            "type Expr=+Num(Int)+Neg(Expr) in type Many=[Expr] in let it:Many=[] in type Many=Int in type Expr=Int in it",
            "module M={type T=+X+Y(T);let x:T=X} in let it=M.x in module M={} in it",
          ],
          ~f=source => {
            let (ctx, ty) = last(source);
            Alcotest.(check(bool))(
              source,
              true,
              reads_as_shown(ctx, ty, shown(ctx, ty)),
            );
          },
        )
      ),
    ],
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
          |> Haz3lcore.ErrorPrint.Print.typ
          |> one_line;
        same("as it is", shown(ctx, ty), as_written)
        && same(
             "written out",
             shown(ctx, Typ.normalize(ctx, ty)),
             as_written,
           );
      },
    ),
    law(
      ~count=600,
      "what is shown, read where it is shown, is the type",
      (_, ctx, ty) =>
      reads_as(ctx, ty, shown(ctx, ty))
      && reads_as(ctx, ty, shown(ctx, Typ.normalize(ctx, ty)))
    ),
    law(
      ~count=300,
      "what is shown where nothing is in scope has no name in it",
      (_, ctx, ty) =>
      reads_as(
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
          let (a, b, a', b') =
            TupleEntry.(value(a), value(b), value(a'), value(b'));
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
            parse_exp(
              before ++ "[" ++ String.concat(~sep=", ", casts) ++ "]",
            ),
          );
        let plain = Exp.map_term(~f_typ=(_, ty) => Typ.nameless(ty), elab);
        Exp.fast_equal(
          Test_Evaluator_Prelude.evaluate(elab),
          Test_Evaluator_Prelude.evaluate(plain),
        );
      },
    ),
  ]);

/* ==================== Messages ==================== */

/* Values at types, one from a block with names of its own, more bindings over
   them, and then an error of each kind whose message shows types. */
let gen_errors = (rs): string => {
  binders := 0;
  let bindings = gen_bindings(~abstract=true);
  let (before, names) = bindings(1 + below(4, rs), no_names, rs);
  let ty = names => gen_type(~fuel=2, names, rs);
  let (inside, names_inside) = gen_bindings(below(3, rs), names, rs);
  let (a, b) = (ty(names), ty(names));
  let v =
    switch (names_inside.modules) {
    | [_, ..._] as modules when below(2, rs) == 0 =>
      sprintf("(%s%s.x)", inside, pick(modules, rs))
    | _ => sprintf("(%s(? : (%s)))", inside, ty(names_inside))
    };
  let (after, names) = bindings(below(4, rs), names, rs);
  let member = names => {
    let t = ty(bind("T", names));
    let r = ty(bind("R", bind("T", ~types=["T"], names)));
    sprintf("{ type T = %s; type R = %s }", t, r);
  };
  before
  ++ sprintf("let v = %s in let f : (%s) -> (%s) = ? in ", v, a, b)
  ++ after
  ++ String.concat(
       ~sep=", ",
       [
         sprintf("((v : (%s))", ty(names)),
         sprintf("(if true then v else (? : (%s)))", ty(names)),
         "f()",
         "(f == f)",
         "(? : v.T)",
         sprintf(
           "(module Q : %s = %s in 1))",
           member(names),
           member(names),
         ),
       ],
     );
};

/* What [text] has between the literal parts of [form], a type for each `%`.
   None if it has another form. */
let between = (form: string, text: string): option(list(string)) => {
  let rec go = (parts, text) =>
    switch (parts) {
    | [] => String.is_empty(text) ? Some([]) : None
    | [last] when String.is_empty(last) => Some([text])
    | [part, ...parts] =>
      String.substr_index(text, ~pattern=part)
      |> Option.bind(~f=i =>
           go(parts, String.drop_prefix(text, i + String.length(part)))
           |> Option.map(~f=found => [String.prefix(text, i), ...found])
         )
    };
  switch (String.split(form, ~on='%')) {
  | [] => None
  | [first, ...parts] =>
    String.chop_prefix(text, ~prefix=first)
    |> Option.bind(~f=text => go(parts, text))
  };
};

/* The types the message of [mark] shows as [text], each with what it is; None
   if this one shows none. */
let types_said =
    (mark: Mark.t, text: string): option((string, list((string, Typ.t)))) => {
  /* What to do about it comes after the types. */
  let text =
    List.fold(
      [
        "; a function is polymorphic only where",
        "; missing label",
        "; unexpected label",
      ],
      ~init=text,
      ~f=(text, pattern) =>
      String.substr_index(text, ~pattern)
      |> Option.value_map(~default=text, ~f=String.prefix(text))
    );
  let said = (form, tys) =>
    between(form, text)
    |> Option.map(~f=found => (form, List.zip_exn(found, tys)));
  switch (mark) {
  | ExpectationMismatch({ ana, syn, _ }) =>
    said("Expecting type % but got inconsistent type %", [ana, syn])
  | NoMeet(_, tys) =>
    /* Read as one tuple type, as a type can have a comma in it. */
    let form = "Expecting branches to have consistent types but got types: %";
    let tuple: Typ.t =
      Prod(List.map(Typ.of_source(tys), ~f=ty => Grammar.Unlabeled(ty)))
      |> Typ.temp;
    between(form, text)
    |> Option.map(~f=found =>
         (form, List.map(found, ~f=ty => ("(" ++ ty ++ ")", tuple)))
       );
  | BadTrivAp(ty) =>
    said("Function argument type \"%\" inconsistent with ()", [ty])
  | CompareFun({ ty, found }) =>
    switch (
      said(
        "Values of type % cannot be compared: the function type % has no equality",
        [ty, found.ty],
      )
    ) {
    | Some(said) => Some(said)
    | None =>
      said(
        "Values of type % cannot be compared: functions have no equality",
        [ty],
      )
    }
  | TypWantModule({ typ, _ }) =>
    said("v is a value of type %, not a module", [typ])
  | ModuleTypeMemberMismatch({ name, expected, actual }) =>
    said(
      "Type member " ++ name ++ " is defined as % but its signature declares %",
      [actual, expected],
    )
  /* No other of these programs' errors shows a type. */
  | _ => None
  };
};

/* Whether a signature in [ty] has a type member [name]. */
let has_type_member = (ty: Typ.t, name: string): bool => {
  let found = ref(false);
  let _: Typ.t =
    Typ.map_term(
      ~f_sig=
        (continue, item) => {
          switch (Sig.member_of_item(item)) {
          | Some(TypeManifest(label, _)) when String.equal(label, name) =>
            found := true
          | Some(TypeManifest(_) | Val(_))
          | None => ()
          };
          continue(item);
        },
      ty,
    );
  found^;
};

/* A tag is for a variable that stands for no type, where another has its
   name, at the error or in [ty] itself. There is no other way to write it. */
let needs_tag = (ctx: Ctx.t, ty: Typ.t, name: string): bool => {
  let ty = Typ.normalize(ctx, ty);
  List.exists(Typ.free_vars(ty), ~f=x =>
    String.equal(TyVar.written(x), name)
    && (
      !Option.exists(Typ.read_in(~as_root=false, ctx, x), ~f=TyVar.equal(x))
      || has_type_member(ty, name)
    )
    && (
      switch (Ctx.lookup_tvar(ctx, x)) {
      | Some(Abstract | Called(_))
      | None => true
      | Some(Singleton(_)) => false
      }
    )
  );
};

/* [ctx], with a name for each variable of [ty] that belongs to an implicit
   `typfun` (ImplicitQuantification): nobody can write that one, and it shows by
   the name it is short for, if that means nothing else at the error. */
let with_unnameable = (ctx: Ctx.t, ty: Typ.t): Ctx.t =>
  List.fold(
    Typ.free_vars(Typ.normalize(ctx, ty)),
    ~init=ctx,
    ~f=(ctx, x) => {
      let written = TyVar.of_written(TyVar.written(x));
      let unnameable =
        List.exists(ctx.entries, ~f=entry =>
          switch (entry) {
          | Ctx.TVarEntry({ name, in_term, _ }) =>
            TyVar.equal(name, x)
            && Option.is_none(TyVar.as_written(in_term))
          | VarEntry(_)
          | ConstructorEntry(_)
          | LivelitEntry(_) => false
          }
        );
      unnameable && Option.is_none(Ctx.lookup_in_term(ctx, written))
        ? Ctx.extend_tvar(
            ctx,
            {
              name:
                TyVar.fresh(
                  ~taken=y => Option.is_some(Ctx.lookup_tvar(ctx, y)),
                  x,
                ),
              in_term: written,
              written_at: None,
              id: Id.mk(),
              kind: Singleton(Typ.temp(Var(x))),
              typ_kind: Unknown,
            },
          )
        : ctx;
    },
  );

let read_back = {
  let seen = Hash_set.create((module String));
  let laws =
    QuickAndSlow.law(
      ~quick=8,
      ~count=120,
      "a type in a message, read where the error is, is that type",
      QCheck.make(~print=Fn.id, gen_errors),
      source => {
        let (infos, _) =
          Statics.mk(
            CoreSettings.on,
            Builtins.ctx_init(Some(Int)),
            parse_exp(source),
          );
        Id.Map.for_all(infos, ~f=(info: Info.t) =>
          List.for_all(
            Info.marks_of(info),
            ~f=mark => {
              let text =
                Haz3lcore.ErrorPrint.string_of_marks(info, [mark])
                |> one_line;
              switch (types_said(mark, text)) {
              | None => true
              | Some((form, types)) =>
                Hash_set.add(seen, form);
                let ctx = Info.ctx_of(info);
                List.for_all(types, ~f=((shown, ty)) =>
                  switch (tagged(shown)) {
                  | [] =>
                    let ctx = with_unnameable(ctx, ty);
                    reads_as_shown(ctx, ty, shown)
                    || QCheck.Test.fail_reportf(
                         "%s\nshows %s\nwhich is %s\nnot %s",
                         text,
                         shown,
                         Typ.pretty_print(
                           Typ.normalize(ctx, read(ctx, shown)),
                         ),
                         Typ.pretty_print(Typ.normalize(ctx, ty)),
                       );
                  | [_, ..._] as names =>
                    List.for_all(names, ~f=needs_tag(ctx, ty))
                    || QCheck.Test.fail_reportf(
                         "%s\nhas a needless tag",
                         text,
                       )
                  }
                );
              };
            },
          )
        );
      },
    );
  let all_seen = () =>
    Alcotest.(check(int))(
      "kinds of message seen",
      7,
      Hash_set.length(seen),
    );
  List.map(laws, ~f=((name, speed, run)) =>
    switch (speed) {
    /* Else it says nothing of the message that was not there. */
    | `Slow => (
        name,
        speed,
        (
          () => {
            run();
            all_seen();
          }
        ),
      )
    /* Few programs do not have every message. */
    | _ => (name, speed, run)
    }
  );
};

/* ==================== Laws of names that meet ==================== */

/* Shapes of types, so that any two of one shape meet. */
type shape =
  | Number
  | Two(shape, shape)
  | Many(shape)
  | Function(shape, shape)
  | Maybe(shape)
  | Any(shape)
  | Tree;
let rec gen_shape = (~fuel, rs): shape => {
  let sub = () => gen_shape(~fuel=fuel - 1, rs);
  switch (fuel <= 0 ? 0 : below(9, rs)) {
  | 2
  | 3 =>
    let first = sub();
    Two(first, sub());
  | 4 => Many(sub())
  | 5 =>
    let first = sub();
    Function(first, sub());
  | 6 => Maybe(sub())
  | 7 => Any(sub())
  | 8 => Tree
  | _ => Number
  };
};

/* A type of [shape]: one of the names in [names] that has it, or written out,
   some with a part that says nothing. What is recursive has a name, [self]. */
let rec gen_of_shape =
        (~unknown=true, ~self=?, names: list((string, shape)), shape, rs)
        : string => {
  let sub = shape => gen_of_shape(~unknown, names, shape, rs);
  let named = List.filter(names, ~f=((_, s)) => Poly.equal(s, shape));
  switch (below(10, rs)) {
  | 0 when unknown => "?"
  | n when n < 7 && !List.is_empty(named) => fst(pick(named, rs))
  | _ =>
    switch (shape) {
    | Number => below(6, rs) == 0 ? sprintf("Tag(%s)", sub(Number)) : "Int"
    | Two(a, b) when Poly.equal(a, b) && below(2, rs) == 0 =>
      sprintf("%s(%s)", pick(["Both", "Twice"], rs), sub(a))
    | Two(a, b) =>
      let first = sub(a);
      sprintf("(%s, %s)", first, sub(b));
    | Many(a) => sprintf("[%s]", sub(a))
    | Function(a, b) =>
      let first = sub(a);
      sprintf("(%s -> %s)", first, sub(b));
    | Maybe(a) => sprintf("Option(%s)", sub(a))
    | Any(a) =>
      let x = pick(["a", "b", "c"], rs);
      sprintf("(poly %s -> %s -> %s)", x, x, sub(a));
    | Tree =>
      switch (self) {
      | None => pick(["Tree", "Wood"], rs)
      | Some(self) =>
        let node = rest =>
          sprintf("+ Leaf + Node(%s, %s)", sub(Number), rest);
        below(2, rs) == 0 ? node(self) : node(node(self));
      }
    }
  };
};

type meeting = {
  bindings: string,
  elements: list(string),
  /* The elements as a list, put together in different ways. */
  ways: list(string),
};

/* The parts of [shape], itself among them. */
let rec shapes_in = (shape: shape): list(shape) => [
  shape,
  ...switch (shape) {
     | Number
     | Tree => []
     | Two(a, b)
     | Function(a, b) => shapes_in(a) @ shapes_in(b)
     | Many(a)
     | Any(a)
     | Maybe(a) => shapes_in(a)
     },
];

/* [xs] in one list: each pair of neighbours can be put together first. */
let rec gen_way = (xs: list(string), rs): string =>
  switch (xs) {
  | [] => "[]"
  | [x] => pick([sprintf("[%s]", x), sprintf("(%s :: [])", x)], rs)
  | [x, ...rest] =>
    let (before, after) =
      List.split_n(xs, 1 + below(List.length(xs) - 1, rs));
    switch (below(5, rs)) {
    | 0 => sprintf("[%s]", String.concat(~sep=", ", xs))
    | 1 => sprintf("(%s :: %s)", x, gen_way(rest, rs))
    | 2 =>
      let first = gen_way(before, rs);
      sprintf("(%s @ %s)", first, gen_way(after, rs));
    | 3 =>
      let first = gen_way(before, rs);
      sprintf("(if true then %s else %s)", first, gen_way(after, rs));
    | _ =>
      let first = gen_way(before, rs);
      sprintf("(case 1 | 1 => %s | _ => %s end)", first, gen_way(after, rs));
    };
  };

let gen_meeting = (~unknown, rs): meeting => {
  let shape = gen_shape(~fuel=2, rs);
  let (bindings, names) =
    List.fold(
      List.init(2 + below(6, rs), ~f=Fn.id),
      ~init=(
        "type Tag(a) = Int in type Both(a) = (a, a) in type Twice(a) = Both(a) in type Tree = + Leaf + Node(Int, Tree) in type Wood = + Leaf + Node(Int, + Leaf + Node(Int, Wood)) in ",
        [],
      ),
      ~f=((bindings, names), i) => {
        let of_ = pick(shapes_in(shape), rs);
        let in_module = below(3, rs) == 0;
        let self = in_module ? "T" : sprintf("N%d", i);
        let def = gen_of_shape(~unknown=false, ~self, names, of_, rs);
        in_module
          ? (
            sprintf("%smodule M%d = { type T = %s } in ", bindings, i, def),
            [(sprintf("M%d.T", i), of_), ...names],
          )
          : (
            sprintf("%stype N%d = %s in ", bindings, i, def),
            [(sprintf("N%d", i), of_), ...names],
          );
      },
    );
  let elements =
    List.init(2 + below(3, rs), ~f=_ =>
      sprintf("(? : %s)", gen_of_shape(~unknown, names, shape, rs))
    );
  {
    bindings,
    elements,
    ways:
      List.init(6, ~f=_ =>
        gen_way(QCheck.Gen.shuffle_list(elements, rs), rs)
      ),
  };
};
let source_of_way = ({ bindings, _ }, way) =>
  sprintf("%slet it = %s in it", bindings, way);

let meeting_law = (~unknown, name, holds) =>
  QuickAndSlow.law(
    ~quick=2,
    ~count=300,
    name,
    QCheck.make(
      ~print=
        meeting =>
          List.map(meeting.ways, ~f=source_of_way(meeting))
          |> String.concat(~sep="\n"),
      gen_meeting(~unknown),
    ),
    holds,
  );

/* [ty] without the parentheses it was written in: they are no part of what it
   is called, and stay or go by where it was taken from. */
let without_parens: Typ.t => Typ.t =
  Typ.map_term(~f_typ=(continue, ty) =>
    switch (ty.term) {
    | Parens(ty) => continue(ty)
    /* Only parentheses are dropped. */
    | _ => continue(ty)
    }
  );

let same_in_all_ways = meeting => {
  let shown =
    List.map(
      meeting.ways,
      ~f=way => {
        let (ctx, ty) = last(source_of_way(meeting, way));
        (way, (shown(ctx, without_parens(ty)), note(ctx, ty)));
      },
    );
  let (first, (ty, said)) = List.hd_exn(shown);
  List.for_all(shown, ~f=((way, (ty', said'))) =>
    String.equal(ty, ty')
    && String.equal(said, said')
    || QCheck.Test.fail_reportf(
         "%s\nis %s (%s)\n%s\nis %s (%s)",
         first,
         ty,
         said,
         way,
         ty',
         said',
       )
  );
};

let meeting_laws =
  meeting_law(
    ~unknown=false,
    "the order in which types come together does not decide the name",
    same_in_all_ways,
  )
  @ meeting_law(
      ~unknown=true,
      "names that are shared change no type",
      ({ bindings, elements, _ }) => {
        let (ctx, ty) =
          last(
            sprintf(
              "%slet it = (%s) in it",
              bindings,
              String.concat(~sep=", ", elements),
            ),
          );
        switch (ty.term) {
        | Prod([a, b, ..._]) =>
          let (a, b) = TupleEntry.(value(a), value(b));
          /* A recursive type can come out unfolded less. */
          let same = (x, y) =>
            Typ.is_more_precise(ctx, x, y) && Typ.is_more_precise(ctx, y, x);
          same(Typ.called_as(ctx, a, b), a)
          && Option.for_all(Typ.meet(ctx, a, b), ~f=met =>
               same(Typ.shared_names(ctx, ~met, a, b), met)
             );
        | _ => QCheck.Test.fail_report("not a tuple")
        };
      },
    );

type instances = {
  bindings: string,
  ways: list(string),
};
let gen_instance = rs => {
  /* The site that supplies the name can be on either side of a join. */
  let (arg, ty) = pick([("1", "Int"), ("(1,2)", "(a=Int,b=Int)")], rs);
  let use =
    pick(["None", "n", "Some(" ++ arg ++ ")", "z(" ++ arg ++ ")"], rs);
  {
    bindings:
      sprintf(
        "type Found = Option(%s) in let f : Found = None in let z : a -> Option(a) = fun x -> Some(x) in let n : Option(a) = None in ",
        ty,
      ),
    ways: [
      sprintf("[f, (%s : Found)]", use),
      sprintf("[f, %s]", use),
      sprintf("[%s, f]", use),
      sprintf("%s :: [f]", use),
      sprintf("f :: [%s]", use),
      sprintf("[f] @ [%s]", use),
      sprintf("[%s] @ [f]", use),
    ],
  };
};
let instance_tests = [
  test("An inferred payload follows the name and labels", () => {
    let before = "let p : Option((a=Int,b=Int)) = Some@<(a=Int,b=Int)>(a=1,b=2) in ";
    List.iter(
      [
        "[p, Some((1,2))]",
        "[Some((1,2)), p]",
        "[p, Some@<(a=Int,b=Int)>((1,2))]",
      ],
      ~f=it => {
        let exp = parse_exp(before ++ it);
        let (infos, _) =
          Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), exp);
        let info =
          Statics.Map.lookup_exp(Exp.rep_id(exp), infos) |> Option.value_exn;
        List.iter([info.syn_ty, info.elab_syn_ty], ~f=ty =>
          Alcotest.(check(string))(
            it,
            "[Option((a=Int, b=Int))]",
            Typ.pretty_print(ty),
          )
        );
      },
    );
  }),
];
let instances =
  QuickAndSlow.law(
    ~quick=3,
    ~count=80,
    "an inferred instance follows the written name in either order",
    QCheck.make(gen_instance, ~print=m =>
      m.bindings ++ String.concat(m.ways, ~sep=", ")
    ),
    m =>
    List.for_all(
      m.ways,
      ~f=way => {
        let (ctx, ty) = last(m.bindings ++ "let it = " ++ way ++ " in it");
        String.equal(shown(ctx, ty), "[Found]");
      },
    )
  );
let tests = (
  "Statics.Naming",
  kept_tests
  @ unseen_tests
  @ shown_tests
  @ result_tests
  @ together_tests
  @ laws
  @ meeting_laws
  @ instance_tests
  @ instances
  @ read_back,
);
