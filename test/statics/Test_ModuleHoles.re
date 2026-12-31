/* Removing a part preserves the ordinary checks. Inference can report
   an escaping type exactly on the new hole. */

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
let g0 = "module G : Int -> S = fun n -> { type T = Int; let x = n; let read(k) = k + n } in ";
let mk1 =
  a0
  ++ "let mk : Int -> S -> S = fun n -> fun m -> { type T = Int; let x = n; let read(k) = k } in ";
let n0 = "module N : S = { type T = Bool; let x = true; let read(b) = 1 } in ";

type row = {
  name: string,
  pre: string,
  /* With a □ for the part. */
  body: string,
  part: string,
  problem: option(string),
};
let row = (~problem=?, name, pre, body, part) => {
  problem,
  name,
  pre,
  body,
  part,
};
/* An uppercase name that nothing defines is an error where `?` is expected, too, as
   modules have uppercase names (the page on holes, the law). */
let undefined = [
  ("let x : ? = Aa in x", "Aa"),
  ("type T = ? in (Aa : T)", "Aa"),
  ("let f : ? -> Int = fun x -> 1 in f(Aa)", "Aa"),
  ("let x : (Int, ?) = (1, Aa) in x", "Aa"),
];
/* By a name for `?`. */
let by_a_name = [
  row(
    "the result of a recursive function with a type parameter",
    "",
    "type R = □ in let f : poly a -> R = typfun b -> fun x -> f@<b>(x) in 1",
    "(Int -> Int)",
  ),
  row(
    ~problem="This type hole would contain its own type",
    "a recursive function whose type gives itself",
    "",
    "type F = poly a -> (a -> F) in type R = □ in let f : R = typfun a -> fun (x : a) -> f in 1",
    "F",
  ),
  row(
    "what the operators are read at",
    "",
    "type R = □ in use R in 1",
    "Int",
  ),
];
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
    ~problem="This expression hole would need a type outside its scope",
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
    ~problem="This expression hole would need a type outside its scope",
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
    "what a function takes, written, that is made by a call",
    mk1,
    "let g : □ -> S = mk(1) in mk(1)(A).read(g(A).x)",
    "S",
  ),
  row(
    "an argument before the last, in a type",
    mk1,
    "let h : mk(□)(A).T -> Int = mk(1)(A).read in h(mk(1)(A).x)",
    "1",
  ),
  row(
    "two holes side by side, in one type and in a value",
    mk1,
    "let h : mk(□)(A).T -> Int = mk(□)(A).read in h(mk(□)(A).x)",
    "1",
  ),
  row("two holes side by side, as arguments", f0, "F(□).read(F(□).x)", "A"),
  row(
    "two holes side by side, as type arguments",
    mk0,
    "mk@<□>(A).read(mk@<□>(A).x)",
    "Int",
  ),
  row(
    "the type of a module, by a name, whose constructor is a pattern",
    "",
    "type R = □ in fun (m : R) -> case ? | m.Aa => 1 | _ => 2 end",
    "{ type T = Aa + Bb }",
  ),
  row(
    ~problem="This type hole would need a type outside its scope",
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

let test_row = ({ name, pre, body, part, problem }) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let with_ = part =>
        pre ++ String.substr_replace_all(body, ~pattern="□", ~with_=part);
      let check = (text, expected) =>
        Alcotest.(check(list(pair(string, string))))(
          text,
          expected,
          List.map(errors(read(text)), ~f=Test_ModuleDesign.split_error),
        );
      check(with_(part), []);
      check(
        with_("?"),
        List.map(Option.to_list(problem), ~f=why => ("", why)),
      );
    },
  );

/* What there is `?`, and what is not: only what speaks of a hidden type of a thing that
   depends on a hole. So an error of anything else stays. */
let o0 =
  a0
  ++ "type O = { type T; let w : T; let n : Int; let r : T -> Int } in module H : S -> O = fun m -> { type T = Int; let w = 1; let n = 2; let r(k) = k } in ";
let made = (name, items) =>
  fmt(
    "(module %s : { %s } = { type T = Int; let n = 1; let i = 0 } in %s.n)",
    name,
    items,
    name,
  );
let one_thing_or_two = (first, second) =>
  s0
  ++ g0
  ++ "let c = true in if c then G(if c then "
  ++ made("X", first)
  ++ " else "
  ++ made("Y", second)
  ++ ").x else ("
  ++ m0
  ++ "M.x)";
let nested_branch =
  s0
  ++ "let c = true in (if c then (if c then ("
  ++ m0
  ++ "(M.x, M.read)) else ("
  ++ n0
  ++ "(?, N.read))) else (module K : S = { type T = Int; let x = 1; let read(n) = n } in (K.x, K.read)))";
/* The failed suggestion does not change the type or the result
   of evaluating the branch which the program selects. */
let around_escape = () => {
  let exp = read(nested_branch);
  let got =
    Test_HiddenTypesDesign.observations(
      exp,
      Test_ModuleDesign.value_of(exp),
    );
  Alcotest.(check(list(string)))(
    nested_branch,
    ["((?), (K.T) -> Int)", "(1, fun n:T:Int -> n:Int)"],
    Test_HiddenTypesDesign.show(got),
  );
};

let says =
  Test_HiddenTypesDesign.[
    row(
      "erasing a reference to a sibling can force two answers",
      "type S = {type T; let x:T} in module F:S -> S = fun m -> ({type T=Int; let x=1}:{type T; let x:?}) in 1",
      Errors([": This type hole has conflicting types"]),
    ),
    row(
      "the client cannot turn the solved member back into a sibling",
      "type S = {type T; let x:T} in let make = fun () -> ({type T=Int; let x=1}:{type T; let x:?}) in (make():S)",
      Errors([
        "make(()): Expecting type S but got inconsistent type { type T; let x:Int }",
      ]),
    ),
    row(
      "the implementation alone supplies the representation",
      "module A:{type T;let x:T;let read:T->Int}={type T=?;let x=1;let read(n)=n} in A.read(A.x)",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
    /* A choice among members (the page on holes, §4). */
    row(
      "a member that is a hole could be the parameter",
      a0 ++ "let f = fun (m : S) -> { module M = ?; let v = m.x } in f(A).v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole, before the one that is the module",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = ?; module Q = M; let v = M.x }))(1).v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole, after the one that is the module",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = M; module Q = ?; let v = M.x }))(1).v",
      Gives({
        ty: "it.P.T",
        value: "1",
      }),
    ),
    row(
      "a number that is a hole is no module",
      a0
      ++ "let f = fun (m : S) -> { let a = (? : Int); module M = m; let v = m.x } in f(A).v",
      Gives({
        ty: "f(A).M.T",
        value: "1",
      }),
    ),
    row(
      "a hole of the module could be any member",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ ?; module Q = M; let v = M.x }))(1).v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole in the nearest signature",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module P = M; module K = { module L = ?; let v = M.x } }))(1).K.v",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a member that is a hole in a signature further out",
      s0
      ++ "(fun (n : Int) -> ("
      ++ m0
      ++ "{ module L = ?; module K = { module P = M; let v = M.x } }))(1).K.v",
      Gives({
        ty: "it.K.P.T",
        value: "1",
      }),
    ),
    row(
      "two members that are one module in one branch, where another has a hole",
      a0
      ++ "let r = (if true then { module P = A; module Q = A } else { module P = ?; module Q = A }) in (r.P.x, r.Q.x, A.read(r.Q.x), A.read(r.P.x))",
      Gives({
        ty: "((?), A.T, Int, Int)",
        value: "(1, 1, 1, 1)",
      }),
    ),
    /* Branches (§2). */
    row(
      "a number that one branch does not know",
      s0
      ++ g0
      ++ "(G(if true then 1 else ?).x, G(1).read(G(if true then 1 else ?).x))",
      Gives({
        ty: "((?), Int)",
        value: "(1, 2)",
      }),
    ),
    row(
      "a hole in a branch of a branch",
      nested_branch,
      Errors([": This expression hole would need a type outside its scope"]),
    ),
    row(
      "two modules that are not joined to the one beside them",
      one_thing_or_two(
        "type T; let n : Int; let i : Int",
        "type T; let n : Int; let i : Int",
      ),
      Errors([
        "if c then G(if c then (module X:{ type T; let n:Int; let i:Int } = { type T = Int; let n = 1; let i = 0 } in X.n) else (module Y:{ type T; let n:Int; let i:Int } = { type T = Int; let n = 1; let i = 0 } in Y.n)).x else (module M:S = { type T = Int; let x = 1; let read(n) = n } in M.x): Expecting branches to have consistent types but got types: G(Y~.n).T, M~.T",
      ]),
    ),
    row(
      "two modules that are joined only by a hole, and one beside them",
      one_thing_or_two(
        "type T; let n : Int; let i : Int",
        "type T; let n : Int; ?",
      ),
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "two modules that are joined only by two holes, and one beside them",
      one_thing_or_two("type T; let n : Int; ?", "type T; let n : Int; ?"),
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "the members of what a function gives, one by one, and one is a hole",
      s0
      ++ "let r = (fun (n : Int) -> ("
      ++ m0
      ++ "{ let x = ?; let read = M.read }))(1) in (r.x, r.read(1))",
      Gives({
        ty: "((?), Int)",
        value: "(?, 1)",
      }),
    ),
    row(
      "a constructor of a module, whose type is no signature",
      "type R = Int in fun (m : R) -> case 1 | m.Aa => 1 | _ => 2 end",
      Errors(["Aa: Expected a constructor"]),
    ),
    row(
      "a constructor of a module, whose signature has a hole",
      "type R = { type T; ? } in fun (m : R) -> case 1 | m.Aa => 1 | _ => 2 end",
      Gives({
        ty: "{ type T; ? } -> Int",
        value: "fun (m:{ type T; ? }):{ type T; ? } -> case 1 | ? => 1| _ => 2 end",
      }),
    ),
    /* What a function gives for a hole (§1). */
    row(
      "a member without a hidden type",
      o0 ++ "H(?).n",
      Gives({
        ty: "Int",
        value: "2",
      }),
    ),
    row(
      "a member without a hidden type, used as another",
      o0 ++ "H(?).n && true",
      Errors(["H().n: Expecting type Bool but got inconsistent type Int"]),
    ),
    row(
      "a member of a hidden type",
      o0 ++ "H(?).w",
      Gives({
        ty: "?",
        value: "1",
      }),
    ),
    row(
      "a function of a hidden type",
      o0 ++ "H(?).r",
      Gives({
        ty: "? -> Int",
        value: "fun k:T:Int -> k:Int",
      }),
    ),
    row(
      "what a function of a hidden type gives, used as another",
      o0 ++ "H(?).r(1) && true",
      Errors(["H().r(1): Expecting type Bool but got inconsistent type Int"]),
    ),
    row(
      "a member that is not there",
      o0 ++ "H(?).zz",
      Errors(["zz: Module has no member zz; its members are w, n, r"]),
    ),
    row(
      "a member of a hidden type, where one of a known module is wanted",
      o0 ++ "H(A).r(H(?).w)",
      Gives({
        ty: "Int",
        value: "1",
      }),
    ),
  ];
let test_says = ({ name, program, gives, _ }: Test_HiddenTypesDesign.row) =>
  Alcotest.test_case(
    name,
    `Quick,
    () => {
      let show = Test_HiddenTypesDesign.show;
      let answer = show(Test_HiddenTypesDesign.given(program));
      Alcotest.(check(list(string)))(program, show(gives), answer);
    },
  );

let test_undefined = ((program, name)) =>
  Alcotest.test_case("nothing defines the name: " ++ program, `Quick, () =>
    Alcotest.(check(list(string)))(
      program,
      [name ++ ": Constructor is not defined"],
      Test_HiddenTypesDesign.show(Test_HiddenTypesDesign.given(program)),
    )
  );

/* Erasing an abstract binder or a reference to it changes sharing.
   Different implementations and type arguments can supply different
   types. Test gradual erasure there with Any, including references
   through aliases. Check the inferred conflicts above. */
let shared_type = (original, ty) =>
  switch (Statics.Map.lookup_typ(Typ.rep_id(ty), original)) {
  | Some({ ty, ctx, _ }) =>
    let shared = t =>
      List.exists(Typ.free_vars(t), ~f=Ctx.is_abstract(ctx));
    Typ.hides_members(ctx, ty)
    || shared(ty)
    || shared(Typ.normalize(ctx, ty));
  /* Parts without a checked type are still tried with a hole. */
  | None => false
  };

let erased = QuickAndSlow.aim("erased sharing with Any");
let escaping = QuickAndSlow.aim("unnameable at the new hole");

/* [e] with its parts at these places a hole each, from the first again after the last,
   and those parts. */
let with_holes = (original, places, e: Exp.t): (Exp.t, list(Any.t)) => {
  let next = ref(0);
  let gone = ref([]);
  let holed = places => {
    next := 0;
    let is_next = () => {
      let it = List.mem(places, next^, ~equal=Int.equal);
      incr(next);
      it;
    };
    Exp.map_term(
      ~f_exp=
        (continue, e) =>
          switch (e.term) {
          /* It leaves an argument open and is none. */
          | Deferral(_) => e
          | _ when is_next() =>
            gone := [(Exp(e): Any.t), ...gone^];
            {
              ...e,
              term: EmptyHole,
            };
          | _ => continue(e)
          },
      ~f_typ=
        (continue, ty) =>
          switch (Typ.written_term(ty)) {
          /* The arguments of an application are no type. */
          | TypTuple(_) => continue(ty)
          | _ when is_next() =>
            gone := [(Typ(ty): Any.t), ...gone^];
            let hole: TermBase.type_provenance =
              if (shared_type(original, ty)) {
                QuickAndSlow.reach(erased);
                Dynamic;
              } else {
                Hole(EmptyHole);
              };
            Typ.with_term(ty, Unknown(hole));
          | _ => continue(ty)
          },
      e,
    );
  };
  let _: Exp.t = holed([]);
  let holed = holed(List.map(places, ~f=n => n % next^));
  (holed, gone^);
};

/* The replacement law requires the same scope. At a new expression
   hole only, check an escape against its sources. Neither a complaint
   elsewhere nor a second mark at the hole qualifies. */
let escapes = (infos, gone, info) =>
  switch (Info.marks_of(info)) {
  | [Mark.InferenceConflict(Expression, Escape)] =>
    let id = Info.id_of(info);
    let ctx = Info.ctx_of(info);
    let outside = (source: Typ.source) =>
      !List.is_empty(TypWalk.hidden_in(source.ty))
      || List.exists(Typ.free_vars(source.ty), ~f=x => !Typ.is_bound(ctx, x));
    List.exists(gone, ~f=e => Id.equal(Any.rep_id(e), id))
    && List.exists(Inference.answers(infos, id), ~f=(a: Solver.answer) =>
         List.exists(Lazy.force(a.sources), ~f=outside)
       );
  /* All other errors count, including a conflict of two visible types. */
  | _ => false
  };

/* A name whose binder became a hole does not count, by its reason:
   - a constructor that is among what is [gone], or whose type is `?` now, where it
     stands. Nothing defines it, and an uppercase name that nothing defines is an error
     where `?` is expected, too;
   - a type variable that is quantified where it is used, and is among what is gone. */
let is_of_what_went = (infos, gone: list(Any.t)) => {
  let undefined = ref([]);
  let rec is_open = (ctx, ana) =>
    switch (Typ.written_term(Typ.head(ctx, ana))) {
    | Unknown(_) => true
    /* It is applied. */
    | Arrow(_, sum) => is_open(ctx, sum)
    /* Any other type is one, and has it or not. */
    | _ => false
    };
  let find = (ctx, ana, marks) =>
    List.iter(
      marks,
      ~f=
        fun
        | Mark.FreeConstructor(c) when is_open(ctx, ana) =>
          undefined := [c, ...undefined^]
        | _ => (),
    );
  Id.Map.iter(infos, ~f=(info: Info.t) =>
    switch (info) {
    | InfoExp({ ctx, ana, marks, _ }) => find(ctx, ana, marks)
    | InfoPat({ ctx, ana, marks, _ }) => find(ctx, ana, marks)
    /* Nothing else is a constructor. */
    | _ => ()
    }
  );
  let names = ref([]);
  let add = x => names := [x, ...names^];
  List.iter(gone, ~f=part =>
    ignore(
      Any.map_term(
        ~f_typ=
          (continue, ty) => {
            switch (Typ.written_term(ty)) {
            | Sum(variants) =>
              List.iter(
                variants,
                ~f=
                  fun
                  | ConstructorMap.Variant(c, _, _) => add(c)
                  | BadEntry(_) => (),
              )
            | Var(x) => add(TyVar.written(x))
            /* No other type has a name that it could bind. */
            | _ => ()
            };
            continue(ty);
          },
        part,
      ),
    )
  );
  let (constructors, variables) =
    List.partition_tf(names^, ~f=x => Char.is_uppercase(x.[0]));
  let says = (error, what) =>
    List.exists(what, ~f=substring => String.is_substring(error, ~substring));
  error =>
    says(error, ["Constructor is not defined"])
    && says(error, undefined^ @ constructors)
    || says(
         error,
         List.map(constructors, ~f=c => "Module has no member " ++ c),
       )
    || says(error, ["Expecting type poly", "it needs a type argument"])
    && !List.is_empty(variables);
};

/* Two holes side by side can be filled differently, so a third of the programs have
   more than one. */
let gen: Gen.t((string, list(int))) = {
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
  let place = int_bound(10000);
  pair(
    program,
    oneof_weighted([
      (2, list_size(return(1), place)),
      (1, list_size(int_range(2, 3), place)),
    ]),
  );
};

let check_remaining = (holed, infos, gone) => {
  let ordinary = Id.Map.filter(infos, ~f=i => !escapes(infos, gone, i));
  if (Id.Map.length(ordinary) < Id.Map.length(infos)) {
    QuickAndSlow.reach(escaping);
  };
  switch (
    List.filter(Haz3lcore.ErrorPrint.all(ordinary), ~f=e =>
      !is_of_what_went(infos, gone, e)
    )
  ) {
  | [] => ()
  | new_ =>
    let program =
      Haz3lcore.ExpToSegment.read_exp_to_segment(holed)
      |> Haz3lcore.Printer.of_segment(~holes="?");
    Alcotest.fail(String.concat(~sep="\n", [program, ...new_]));
  };
};

let law = {
  let holds = QuickAndSlow.aim(~minimum=300, "no error added");
  let several = QuickAndSlow.aim(~minimum=100, "by more than one hole");
  /* Deletion must preserve every ordinary check that can still be made. */
  let preserves_checks = ((program, places)) => {
    let e = read(program);
    let original = Test_Statics_Prelude.statics(e);
    if (List.is_empty(Haz3lcore.ErrorPrint.all(original))) {
      let (holed, gone) = with_holes(original, places, e);
      let infos = Test_Statics_Prelude.statics(holed);
      switch (Haz3lcore.ErrorPrint.all(infos)) {
      | [] =>
        QuickAndSlow.reach(holds);
        if (List.length(places) > 1) {
          QuickAndSlow.reach(several);
        };
      | [_, ..._] => check_remaining(holed, infos, gone)
      };
    };
    true;
  };
  QuickAndSlow.law(
    ~quick=1,
    ~count=600,
    ~parts=6,
    ~aims=[holds, several, erased, escaping],
    "a hole adds no error",
    QCheck.make(
      ~print=
        ((program, places)) =>
          fmt(
            "parts %s of %s",
            String.concat(~sep=", ", List.map(places, ~f=Int.to_string)),
            program,
          ),
      gen,
    ),
    preserves_checks,
  );
};

let tests = (
  "Module holes",
  List.map(rows @ by_a_name, ~f=test_row)
  @ [
    Alcotest.test_case(
      "recover around an escaping type",
      `Quick,
      around_escape,
    ),
  ]
  @ List.map(says, ~f=test_says)
  @ List.map(undefined, ~f=test_undefined)
  @ law,
);
