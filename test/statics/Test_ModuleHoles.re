/* A hole adds no error: a program without errors stays without one if an
   expression in it becomes a hole, or a written type becomes `?`. */

open Language;
module Laws = Test_ModuleEquality;
module Gen = QCheck.Gen;
let fmt = Printf.sprintf;

let read = Test_ModuleDesign.read;
let errors = e => Haz3lcore.ErrorPrint.all(Test_Statics_Prelude.statics(e));

let s0 = "type S = { type T; let x : T; let read : T -> Int } in ";
let a0 =
  s0
  ++ "module A : S = { type T = Int; let x = 1; let read(n) = n } in let reads = fun (m : S) -> m.read(m.x) in ";
let f0 =
  a0
  ++ "module F : S -> S = fun m -> ({ type T = Int; let x = 2; let read(n) = n } : S) in ";
let mk0 =
  a0
  ++ "let mk = typfun t -> fun (m : S) -> ({ type T = Int; let x = 2; let read(n) = n } : S) in ";
let m0 = "module M : S = { type T = Int; let x = 1; let read(n) = n } in ";
let n0 = "module N : S = { type T = Bool; let x = true; let read(b) = 1 } in ";

type row = {
  name: string,
  pre: string,
  /* With a □ for the part. */
  body: string,
  part: string,
};
let row = (name, pre, body, part) => {
  name,
  pre,
  body,
  part,
};
let rows = [
  row(
    "the argument of a call, in a type",
    f0,
    "let g : F(□).T -> Int = F(A).read in g(F(A).x)",
    "A",
  ),
  row("the argument of a call, of a value", f0, "F(A).read(F(□).x)", "A"),
  row(
    "the argument of a call, by a name",
    f0,
    "module N = □ in F(A).read(F(N).x)",
    "A",
  ),
  row(
    "a type argument, in a type",
    mk0,
    "let g : mk@<□>(A).T -> Int = mk@<Int>(A).read in g(mk@<Int>(A).x)",
    "Int",
  ),
  row(
    "a type argument, of a value",
    mk0,
    "mk@<Int>(A).read(mk@<□>(A).x)",
    "Int",
  ),
  row(
    "a branch that is a hole, and two entries for one module",
    s0,
    "case (if true then ("
    ++ m0
    ++ "(M, M.x)) else □) | (m, x) => m.read(x) end",
    "(" ++ n0 ++ "(N, N.x))",
  ),
  row(
    "a branch that is a hole, and two members that are one module",
    s0,
    "let r = (if true then ("
    ++ m0
    ++ "{ module P = M; module Q = M }) else □) in r.P.read(r.Q.x)",
    "(" ++ n0 ++ "{ module P = N; module Q = N })",
  ),
  row(
    "an entry of a branch",
    s0,
    "let (x, read) = (if true then ("
    ++ m0
    ++ "(M.x, M.read)) else ("
    ++ n0
    ++ "(□, N.read))) in read(x)",
    "N.x",
  ),
  row(
    "a member of a hole, as an argument",
    s0
    ++ "module G : Int -> S = fun n -> ({ type T = Int; let x = n; let read(k) = k } : S) in let r = { let n = 1 + 1; module M = G(n) } in ",
    "G(□.n).read(r.M.x)",
    "r",
  ),
  row(
    "a signature in what a function gives, whose module ends there",
    f0,
    "let f : S -> { module I : □; let v : I.T } = fun m -> (module M = F(m) in { module I = M; let v = M.x }) in f(A).I",
    "S",
  ),
  row(
    "the type of what ends in a function",
    f0,
    "let f : S -> { module I : S; let v : □ } = fun m -> (module M = F(m) in { module I = M; let v = M.x }) in f(A).I",
    "I.T",
  ),
  row(
    "the member that shows a type of a parameter",
    s0,
    "fun (m : S) -> { module M = □; let v = m.x }",
    "m",
  ),
  row(
    "the member that shows a type of a module from inside",
    s0,
    "fun (n : Int) -> (" ++ m0 ++ "{ module I = □; let v = M.x })",
    "M",
  ),
  row(
    "a module that is taken for what it is, not for its type",
    a0,
    "module B : { type T = A.T; let x : T; let read : T -> Int } = □ in reads(B)",
    "A",
  ),
  row(
    "what the type of such a module says",
    a0,
    "module B : { type T = □; let x : T; let read : T -> Int } = A in reads(B)",
    "A.T",
  ),
  row(
    "the signature of a member that a type goes through",
    "type K = { type S = { type T = Int } } in ",
    "type B = { module I : □ } in let y : B..I..T = 1 in y",
    "K..S",
  ),
  row("a module itself", a0, "module B = □ in A.read(B.x)", "A"),
  row(
    "the signature of a module",
    a0,
    "module B : □ = A in B.read(B.x)",
    "S",
  ),
  row(
    "a type by a call",
    f0,
    "let g : □ -> Int = F(A).read in g(F(A).x)",
    "F(A).T",
  ),
];

let test_row = ({ name, pre, body, part }) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let with_ = part =>
        pre ++ String.substr_replace_all(body, ~pattern="□", ~with_=part);
      let adds_none = part =>
        Alcotest.(check(list(string)))(
          with_(part),
          [],
          errors(read(with_(part))),
        );
      adds_none(part);
      adds_none("?");
    },
  );

/* [e] with its [n]th part a hole, from the first again after the last. */
let with_hole = (n, e: Exp.t): Exp.t => {
  let next = ref(0);
  let holed = n => {
    next := 0;
    let is_next = () => {
      let it = next^ == n;
      incr(next);
      it;
    };
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          /* It leaves an argument open and is none. */
          | Deferral(_) => e
          | _ when is_next() => {
              ...e,
              term: EmptyHole,
            }
          | _ => continue(e)
          },
      ~f_typ=
        (continue, ty) =>
          switch (ty.term) {
          /* The arguments of an application are no type. */
          | TypTuple(_) => continue(ty)
          | _ when is_next() => {
              ...ty,
              term: Unknown(Hole(EmptyHole)),
            }
          | _ => continue(ty)
          },
      e,
    );
  };
  let _: Exp.t = holed(-1);
  holed(n % next^);
};

/* A type that is not written has no constructors, and no type variable that is
   quantified where it is used. */
let of_what_it_bound = [
  "Constructor is not defined",
  "Expected a constructor",
  "Module has no member",
  "Expecting type poly",
];

let gen: Gen.t((string, int)) = {
  open Gen;
  let written =
    List.concat_map(Test_HiddenTypesDesign.programs, ~f=((_, rows)) =>
      List.filter_map(rows, ~f=(r: Test_HiddenTypesDesign.row) =>
        switch (r.gives) {
        | Gives(_) => Some(r.program)
        | Errors(_) => None
        }
      )
    )
    @ List.map(Test_ModuleDesign.programs, ~f=((_, program, _)) => program)
    @ List.concat_map(Test_ModuleCallsDesign.programs, ~f=((_, rows)) =>
        List.map(rows, ~f=(r: Test_ModuleCallsDesign.row) => r.program)
      );
  let program =
    oneof([
      oneof_list(written),
      map(
        (p: Laws.scoped_pair) => Laws.decl_scoped ++ p.s,
        Laws.gen_scoped_pair,
      ),
      map(
        ((_, pre, client, f, arg)) => pre ++ client(f, arg),
        Laws.gen_call,
      ),
    ]);
  pair(program, int_bound(10000));
};

let law = {
  let holds = QuickAndSlow.aim(~minimum=300, "no error added");
  QuickAndSlow.law(
    ~quick=6,
    ~count=600,
    ~parts=6,
    ~aims=[holds],
    "a hole adds no error",
    QCheck.make(
      ~print=((program, n)) => fmt("part %d of %s", n, program),
      gen,
    ),
    ((program, n)) => {
      let e = read(program);
      if (List.is_empty(errors(e))) {
        switch (errors(with_hole(n, e))) {
        | [] => QuickAndSlow.reach(holds)
        | found =>
          let is_known = e =>
            List.exists(of_what_it_bound, ~f=substring =>
              String.is_substring(e, ~substring)
            );
          switch (List.filter(found, ~f=e => !is_known(e))) {
          | [] => ()
          | new_ => Alcotest.fail(String.concat(~sep="\n", new_))
          };
        };
      };
      true;
    },
  );
};

let tests = ("Module holes", List.map(rows, ~f=test_row) @ law);
