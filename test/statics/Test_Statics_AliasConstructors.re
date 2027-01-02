open Alcotest;
open Language;
open Test_Statics_Prelude;

/* Which constructors a type declaration brings into scope
   (TypeDecl.bind_constructors): those of the sum its definition leads to
   through names and projections, and none once a type application is met. */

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
let uses = "case B(3) | A => 0 | B(n) => n end";

let rows: list((string, string, expected)) = [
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
    "module M = { type T = + Z + S(T) } in type N = M.T in case S(S(Z)) | S(S(_)) => 1 | _ => 0 end",
    Fits,
  ),
  (
    "a recursive sum in parentheses, projected from a tuple",
    "type T = ((t = (+ A + B(T))))..t in case B(A) | A => 0 | B(_) => 1 end",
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
    "module M = { type F(a) = + C(a); type I = F(Int) } in type F = M.F in type T = M.I in C(true)",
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
    "module M = { type L(a) = + E + C(a, L(a)) } in type L = M.L in (C(1, E), C(true, E), case C(1, E) | C(n, _) => n | E => 0 end)",
    Fits,
  ),
  /* The parameter `a` of the family must not capture the alias. */
  (
    "a module's family under its parameter's name",
    "module M = { type L(a) = + E + C(a, L(a)) } in type a = M.L in let x : a(Int) = C(1, E) in C(true, E)",
    Fits,
  ),
  ("a loop", "type T = rec t -> t in A", Undefined(["A"])),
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

type chain = {
  family: bool,
  steps: list(step),
};

/* `U` naming the sum S through the chain, or as DIRECT. The constructors
   are used again before `U`, so that they are S's only if `U` brings them. */
let program = (~direct=?, { family, steps }): string => {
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
    "type U = ",
    Option.value(direct, ~default=path),
    " in (A, B(3), B(true), B([true]), A(true), fun B(n) -> n + 1, ",
    uses,
    ")",
  ]);
};

let chain = (~apply: bool): QCheck.arbitrary(chain) => {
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
    {
      family,
      steps: before @ (apply ? [Apply] : []) @ after,
    };
  };
  QCheck.make(gen, ~print=program(~direct=?None));
};

let same_errors = (name, ~apply, ~direct) =>
  QuickAndSlow.law(
    ~quick=8,
    ~count=30,
    name,
    chain(~apply),
    chain => {
      let through_chain = messages(program(chain));
      let directly = messages(program(~direct=direct(chain), chain));
      List.equal(String.equal, through_chain, directly)
      || QCheck.Test.fail_reportf(
           "through the chain:\n%s\ndirectly:\n%s",
           String.concat(~sep="\n", through_chain),
           String.concat(~sep="\n", directly),
         );
    },
  );

let tests = (
  "Statics.AliasConstructors",
  List.map(rows, ~f=row)
  @ [
    test_case(
      "A module member naming another module's sum keeps its constructors",
      `Quick,
      () =>
      List.iter(
        [
          (true, [Module, Module]),
          (true, [InnerModule, LowercaseModule]),
          (false, [Field, Module]),
        ],
        ~f=((family, steps)) => {
          let declaration = {
            family,
            steps,
          };
          let direct = family ? "abs a -> + A + B(a)" : "+ A + B(Int)";
          check(
            list(string),
            program(declaration),
            messages(program(~direct, declaration)),
            messages(program(declaration)),
          );
        },
      )
    ),
  ]
  @ same_errors(
      "a sum named through a chain gives the errors of naming it directly",
      ~apply=false,
      ~direct=({ family, _ }) =>
      family ? "abs a -> + A + B(a)" : "+ A + B(Int)"
    )
  @ same_errors(
      "an application on a chain gives the errors of naming no sum",
      ~apply=true,
      ~direct=_ =>
      "Int"
    ),
);
