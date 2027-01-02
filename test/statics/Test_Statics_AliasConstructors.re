open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Only a written sum introduces constructors. */
let info_map = (program: string): Statics.Map.t =>
  statics(AtOnce.exp(program));

/* The errors as the user reads them, which name no ids. */
let messages = (program: string): list(string) =>
  Haz3lcore.ErrorPrint.all(info_map(program))
  |> List.sort(~compare=String.compare);

type expected =
  /* no errors at all */
  | Fits
  /* exactly these constructors, by use, are not defined; there may be
     other errors */
  | Undefined(list(string));

let undefined = (program: string): list(string) =>
  errors(info_map(program))
  |> List.concat_map(~f=snd)
  |> List.filter_map(~f=mark =>
       switch (mark) {
       | Mark.FreeConstructor(name) => Some(name)
       /* The other marks are not about an undefined constructor. */
       | _ => None
       }
     )
  |> List.sort(~compare=String.compare);

/* Uses of `+ A + B(Int)` in expressions and in patterns. */
let uses = "case (B(3) : T) | A => 0 | B(n) => n end";

let shadow = "type T = + A(Int) in type V = + A(Bool) in ";
let exported = "module M = { type O = + N + S(Int) } in ";

let rows: list((string, string, expected)) = [
  (
    "an expected alias selects the earlier constructor and pattern",
    shadow ++ "type U = T in let x : U = A(1) in case x | A(n) => n end",
    Fits,
  ),
  (
    "a module's own sum is visible to later items",
    "module M = { type T(a) = (+ MadeHere(a) + Empty); let x = MadeHere(1) } in M.x",
    Fits,
  ),
  (
    "a module's alias introduces no constructors to later items",
    "module M = { type O = + Fresh(Int) } in module P = { type U = M.O; let x = Fresh(1) } in P.x",
    Undefined(["Fresh"]),
  ),
  (
    "an alias member still exports constructors through the module",
    exported ++ "module P = { type U = M.O } in P.S(1)",
    Fits,
  ),
  (
    "an alias outside a module introduces no constructors",
    "module M = { type O = + Fresh(Int) } in type O = M.O in Fresh(1)",
    Undefined(["Fresh"]),
  ),
  (
    "an alias with parameters binds only the type name",
    "module M = { type T(a) = + Build(a) } in type U(a) = M.T(a) in Build(true)",
    Undefined(["Build"]),
  ),
  (
    "a sum in a projector",
    "type T = ^^fold((+ Packed(Int))) in Packed(3)",
    Fits,
  ),
  (
    "a written recursive sum",
    "type T = rec X -> (+ StopHere + Again(X)) in Again(StopHere)",
    Fits,
  ),
  (
    "a module's sum",
    "module M = { type T = + A + B(Int) } in type T = M.T in " ++ uses,
    Fits,
  ),
  (
    "a lowercase module's sum",
    "let m = { type T = + A + B(Int) } in type T = m.T in " ++ uses,
    Fits,
  ),
  (
    "a labeled tuple's sum",
    "type P = (t = + A + B(Int), u = Int) in type T = P..t in " ++ uses,
    Fits,
  ),
  (
    "a sum in an extended labeled tuple",
    "type P = (t = + A + B(Int)) in type T = (P ... (u = Int))..t in " ++ uses,
    Fits,
  ),
  (
    "a module's sum, named in another module",
    "module M = { type T = + A + B(Int) } in module N = { type T = M.T; let y = "
    ++ uses
    ++ " } in N.y",
    Fits,
  ),
  (
    "a module's alias of its own sum",
    "module M = { type T = + A + B(Int); type U = T } in type T = M.U in "
    ++ uses,
    Fits,
  ),
  (
    "a recursive sum",
    "module M = { type T = + Z + S(T) } in type N = M.T in case (S(S(Z)) : N) | S(S(_)) => 1 | _ => 0 end",
    Fits,
  ),
  (
    "a recursive sum in parentheses, projected from a tuple",
    "type T = ((t = (+ A + B(T))))..t in case (B(A) : T) | A => 0 | B(_) => 1 end",
    Fits,
  ),
  (
    "a sum named again after its constructors were reused",
    "type T = + A + B(Int) in type V = + B(Bool) in type U = T in " ++ uses,
    Fits,
  ),
  (
    "the same as members of a module",
    "module N = { type T = + A + B(Int); type V = + B(Bool); type U = T; let y = "
    ++ uses
    ++ " } in N.y",
    Fits,
  ),
  (
    "constructors reused after the sum is named",
    "module M = { type T = + A + B(Int) } in type T = M.T in type V = + B(Bool) in case B(true) | B(b) => b end",
    Fits,
  ),
  ("an application", "type IntOption = Option(Int) in Some(true)", Fits),
  (
    "a module's alias of an application",
    "module M = { type IntOption = Option(Int) } in type T = M.IntOption in Some(true)",
    Fits,
  ),
  (
    "an alias of an alias of an application",
    "type IntOption = Option(Int) in type T = IntOption in Some(true)",
    Fits,
  ),
  (
    "an application of the module's own family",
    "module M = { type F(a) = + C(a); type I = F(Int) } in type F = M.F in type T = M.I in M.C(true)",
    Fits,
  ),
  (
    "an application in a tuple the module projects from",
    "module M = { type P = (a = Option(Int)); type T = P..a } in type T = M.T in Some(true)",
    Fits,
  ),
  /* These need a name absent from the prelude. B above is also an
     HTML element, so it would still be in scope without a projection. */
  (
    "a projection from an application",
    "type P(a) = (t = + A + Projected(a)) in type T = P(Int)..t in Projected(3)",
    Undefined(["Projected"]),
  ),
  (
    "a projection from an application in a module",
    "module M = { type P(a) = (t = + A + Projected(a)); type T = P(Int)..t } in type T = M.T in Projected(3)",
    Undefined(["Projected"]),
  ),
  (
    "a projection from an extended application",
    "type P(a) = (t = + A + Projected(a)) in type T = (P(Int) ... (u = Int))..t in Projected(3)",
    Undefined(["Projected"]),
  ),
  (
    "a module's family",
    "module M = { type L(a) = + E + C(a, L(a)) } in type L = M.L in (M.C(1, M.E), M.C(true, M.E), case (C(1, E) : L(Int)) | C(n, _) => n | E => 0 end)",
    Fits,
  ),
  /* The parameter `a` of the family must not capture the alias. */
  (
    "a module's family under its parameter's name",
    "module M = { type L(a) = + E + C(a, L(a)) } in type a = M.L in let x : a(Int) = C(1, E) in M.C(true, M.E)",
    Fits,
  ),
  ("a loop", "type T = T in A", Undefined(["A"])),
  ("a loop of families", "type T(a) = T in A", Undefined(["A"])),
  (
    "a recursive abstraction with a missing parameter gives no constructors",
    "type x(?) = x in A",
    Undefined(["A"]),
  ),
  (
    "two modules that name each other",
    "module M = { type T = N.T } in module N = { type T = M.T } in type T = N.T in A",
    Undefined(["A"]),
  ),
  (
    "an ill-kinded definition",
    "type T = Int(Bool) in type U = T in A",
    Undefined(["A"]),
  ),
];

let row = ((name, program, expected)) =>
  test_case(name, `Quick, () =>
    switch (expected) {
    | Fits => check(list(string), program, [], messages(program))
    | Undefined(names) =>
      check(list(string), program, names, undefined(program))
    }
  );

/* A step of a chain of names and projections: the declarations that name
   the type PATH once more, and its new path. */
type step =
  | Alias
  | Module
  | LowercaseModule
  | InnerModule
  | Field
  | Parens
  | Apply;

let take = (i: int, path: string, step: step): (string, string) => {
  let n = Int.to_string(i);
  switch (step) {
  | Alias => ("type T" ++ n ++ " = " ++ path ++ " in ", "T" ++ n)
  | Module => (
      "module M" ++ n ++ " = { type T = " ++ path ++ " } in ",
      "M" ++ n ++ ".T",
    )
  | LowercaseModule => (
      "let m" ++ n ++ " = { type T = " ++ path ++ " } in ",
      "m" ++ n ++ ".T",
    )
  | InnerModule => (
      "module M" ++ n ++ " = { module I = { type T = " ++ path ++ " } } in ",
      "M" ++ n ++ ".I.T",
    )
  | Field => (
      "type P" ++ n ++ " = (t = " ++ path ++ ", u = Int) in ",
      "P" ++ n ++ "..t",
    )
  | Parens => ("", "(" ++ path ++ ")")
  | Apply => ("type T" ++ n ++ " = Id(" ++ path ++ ") in ", "T" ++ n)
  };
};

/* Insert a fresh alias after a second sum has reused the names. */
let program = (family, steps, body): string => {
  let (_, declarations, path) =
    List.fold(
      steps,
      ~init=(0, "", "S"),
      ~f=((i, declarations, path), step) => {
        let (declaration, path) = take(i, path, step);
        (i + 1, declarations ++ declaration, path);
      },
    );
  String.concat([
    "type Id(a) = a in ",
    family ? "type S(a) = + A + B(a) in " : "type S = + A + B(Int) in ",
    declarations,
    "type V = + A(Bool) + B([Bool]) in ",
    "type Unused = " ++ path ++ " in ",
    body,
  ]);
};

let chain = (~apply: bool): QCheck.arbitrary(string) => {
  open QCheck.Gen;
  let gen = rs => {
    /* A family is neither an argument of `Id` nor a tuple's field: both are
       types. */
    let family = !apply && bool(rs);
    let step =
      oneof_list(
        [Alias, Module, LowercaseModule, InnerModule, Parens]
        @ (family ? [] : [Field]),
      );
    let before = list_size(int_range(0, 4), step, rs);
    let after = list_size(int_range(0, 4), step, rs);
    let steps = before @ (apply ? [Apply] : []) @ after;
    program(family, steps, bool(rs) ? "B(3)" : "B([true])");
  };
  QCheck.make(gen, ~print=Fn.id);
};

let typed =
  QCheck.make(
    ~print=Fn.id,
    rs => {
      let { types, typ, value, _ }: Programs.typed =
        Programs.gen_typed(Programs.running, rs);
      types ++ "type Unused = " ++ typ ++ " in " ++ value;
    },
  );

/* Remove exactly the inserted declaration, keeping every other site's id. */
let without_alias = exp => {
  let removed = ref(0);
  let before =
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          | TyAlias({ term: Var(x), _ }, _, body)
              when String.equal(TyVar.written(x), "Unused") =>
            incr(removed);
            body;
          /* Only the unique inserted declaration is removed. Every other
             node keeps its shape and may contain that declaration. */
          | _ => continue(e)
          },
      exp,
    );
  check(int, "fresh alias", 1, removed^);
  before;
};

let issues = infos =>
  List.map(errors(infos), ~f=((id, ms)) =>
    (Id.to_string(id), Marks(ms))
  );

/* Adding an unused alias preserves each error, the types at each site and the value. */
let unused_alias = source => {
  let exp = Programs.parse(source);
  let (before, elab) =
    StandaloneProgram.statics_and_elab(without_alias(exp));
  let (after, elab') = StandaloneProgram.statics_and_elab(exp);
  check(
    list(pair(string, testable_issue)),
    "errors",
    issues(before),
    issues(after),
  );
  check(
    list(string),
    "types",
    [],
    Test_Statics_TypeBinders.changed_types("Unused", before, after),
  );
  Test_Evaluator_Prelude.(
    check(dhexp_typ, "value", evaluate(elab), evaluate(elab'))
  );
  true;
};

let examples = [
  test_case(
    "only the later sum supplies the unqualified constructor", `Quick, () =>
    List.iter(
      [
        (shadow, "type U = T in ", "A(1)"),
        (exported, "type O = M.O in ", "S(1)"),
      ],
      ~f=((prefix, alias, use)) => {
        /* S already belongs to Html. Both programs have a payload mismatch. */
        let expected = messages(prefix ++ use);
        check(int, use, 1, List.length(expected));
        check(
          list(string),
          use,
          expected,
          messages(prefix ++ alias ++ use),
        );
      },
    )
  ),
  test_case("holes introduce no constructors", `Quick, () =>
    List.iter(["?", ""], ~f=rhs =>
      check(
        list(string),
        rhs,
        messages("Fresh(1)"),
        messages("type U = " ++ rhs ++ " in Fresh(1)"),
      )
    )
  ),
  test_case(
    "only a signature's own sum binds constructors for later items",
    `Quick,
    () => {
      let source = "module M = { type T = + Outside } in type P = { type U = M.T; type V = + Inside; let x : V } in 0";
      let infos = info_map(source);
      check(list(string), source, [], Haz3lcore.ErrorPrint.all(infos));
      let ctx =
        Id.Map.data(infos)
        |> List.find_map(
             ~f=
               fun
               | Info.InfoSig({ user_term: { term: SigLet(_), _ }, ctx, _ }) =>
                 Some(ctx)
               /* Only the fixture's single signature let records the
                  incoming scope we are sampling. */
               | _ => None,
           )
        |> Option.value_exn;
      check(
        bool,
        "Inside",
        true,
        Option.is_some(Ctx.lookup_ctr(ctx, "Inside")),
      );
      check(
        bool,
        "Outside",
        false,
        Option.is_some(Ctx.lookup_ctr(ctx, "Outside")),
      );
    },
  ),
];

let tests = (
  "Statics.AliasConstructors",
  List.map(rows, ~f=row)
  @ examples
  @ QuickAndSlow.law(
      ~quick=4,
      ~count=30,
      "unused_alias",
      chain(~apply=false),
      unused_alias,
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=30,
      "unused_alias through an application",
      chain(~apply=true),
      unused_alias,
    )
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=30,
      "unused_alias in generated programs",
      typed,
      unused_alias,
    ),
);
