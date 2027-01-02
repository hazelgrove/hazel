/* Draw the equations once. Read them as entries of a single recursive
   product, as type items, and as a signature in a different order. Compare
   the types at a use (including the parts the value never visits), the
   marks at the program that uses them, and the result. */
open Language;
open Test_Statics_Prelude;

let read = Test_Statics_ParameterizedTypes.parse_menhir_exp;
let check = (source, expected) => {
  let program = read(source);
  let (map, elab) =
    Statics.mk(CoreSettings.on, Builtins.ctx_init(Some(Int)), program);
  let marks = List.concat_map(infos_in(map), ~f=Info.marks_of);
  let kinds = List.map(marks, ~f=Mark.Variants.to_name);
  if (!List.equal(String.equal, expected, kinds)) {
    QCheck.Test.fail_reportf(
      "expected [%s], got [%s]\n%s\n%s",
      String.concat(~sep=", ", expected),
      String.concat(~sep=", ", kinds),
      source,
      String.concat(~sep="\n", Haz3lcore.ErrorPrint.all(map)),
    );
  };
  let { ctx, elab_syn_ty, _ }: Info.exp =
    info_where(
      map,
      fun
      | Var("witness") => true
      /* Only the occurrence of witness carries the type being compared. */
      | _ => false,
    );
  let ty =
    Typ.leave_scope(~inner=ctx, ~outer=Ctx.empty, ()).typ(elab_syn_ty)
    |> Typ.normalize(Ctx.empty);
  if (Typ.has_unknown(ty)) {
    QCheck.Test.fail_reportf(
      "unknown in %s\n%s",
      Typ.pretty_print(ty),
      source,
    );
  };
  let result =
    List.is_empty(marks)
      ? Some(
          Test_Evaluator_Prelude.evaluate(elab) |> QCheck_Util.show_core_exp,
        )
      : None;
  (ty, marks, result);
};

type use =
  | Fits
  | Wrong
  | Missing
  | Redundant;

type ring = {
  order: list(int),
  family: bool,
  grow: bool,
  start: int,
  use,
};

let ring = (~most, rs) => {
  open QCheck.Gen;
  let n = int_range(2, most, rs);
  let family = bool(rs);
  {
    order: shuffle_list(List.range(0, n), rs),
    family,
    grow: family && bool(rs),
    start: int_bound(n - 1, rs),
    use: oneof_list([Fits, Fits, Wrong, Missing, Redundant], rs),
  };
};

let spellings = ({ order, family, grow, start, use }) => {
  let n = List.length(order);
  let next = i => (i + 1) mod n;
  let at = arg => family ? "(" ++ arg ++ ")" : "";
  let arg = family ? "a" : "Int";
  let name = Printf.sprintf("T%d");
  let field = Printf.sprintf("t%d");
  let named = (i, a) => name(i) ++ at(a);
  let paired = (i, a) => "Pair" ++ at(a) ++ ".." ++ field(i);
  let body = (refers, i) =>
    Printf.sprintf(
      "+ Stop%d(%s) + Step%d(%s)",
      i,
      arg,
      i,
      refers(next(i), grow ? "[a]" : arg),
    );
  let pair =
    Printf.sprintf(
      "type Pair%s = (%s) in ",
      at(arg),
      List.init(n, ~f=i => field(i) ++ " = " ++ body(paired, i))
      |> String.concat(~sep=", "),
    );
  let items = order =>
    "{ "
    ++ String.concat(
         ~sep="; ",
         List.map(order, ~f=i =>
           "type " ++ named(i, arg) ++ " = " ++ body(named, i)
         ),
       )
    ++ " }";
  let second = next(start);
  let stop = Printf.sprintf("Stop%d(%s)");
  let step = Printf.sprintf("Step%d(%s)");
  let payload =
    switch (use) {
    | Wrong => "false"
    | Fits
    | Missing
    | Redundant => "7"
    };
  let value =
    step(start, stop(second, grow ? "[" ++ payload ++ "]" : payload));
  let arms = [stop(start, "_"), step(start, stop(second, "_"))];
  let arms =
    switch (use) {
    | Missing => arms
    | Fits
    | Wrong => arms @ [step(start, step(second, "_"))]
    | Redundant =>
      arms @ [step(start, "_"), step(start, step(second, "_"))]
    };
  let program = (prefix, ty) =>
    Printf.sprintf(
      "%slet witness : %s = %s in case witness %s end",
      prefix,
      ty,
      value,
      numbered_arms(arms),
    );
  let module_ = items(order);
  let signature = items(List.rev(order));
  let member = named(start, "Int");
  [
    program(pair, paired(start, "Int")),
    program("module M = " ++ module_ ++ " in ", "M." ++ member),
    program("module M = " ++ signature ++ " in ", "M." ++ member),
    program(
      "type S = "
      ++ signature
      ++ " in module M = { module I : S = "
      ++ module_
      ++ " } in module N = M.I in ",
      "N." ++ member,
    ),
  ];
};

/* The type at the use is the same in both directions, even on paths
   the value never visits. */
let same_type = (source, first, other) =>
  Typ.equal_up_to_aliases(Ctx.empty, first, other)
  && Typ.equal_up_to_aliases(Ctx.empty, other, first)
  || QCheck.Test.fail_reportf(
       "different types at witness\n%s\n%s\n%s",
       Typ.pretty_print(first),
       Typ.pretty_print(other),
       source,
     );

/* The payload and coverage errors are the same for each spelling. */
let same_marks = (source, marks, found) =>
  List.equal(equal_mark, marks, found)
  || QCheck.Test.fail_reportf("different diagnostics\n%s", source);

/* Every unmarked client evaluates to 1. */
let right_value = (source, expected, result) =>
  Option.equal(
    String.equal,
    result,
    Option.some_if(List.is_empty(expected), "1"),
  )
  || QCheck.Test.fail_reportf("wrong result for %s", source);

let same_observation = (programs, expected) => {
  let source = List.hd_exn(programs);
  let (first, marks, result) = check(source, expected);
  right_value(source, expected, result)
  && List.for_all(
       List.tl_exn(programs),
       ~f=source => {
         let (other, found, value) = check(source, expected);
         same_type(source, first, other)
         && same_marks(source, marks, found)
         && right_value(source, expected, value);
       },
     );
};

let same = ({ use, _ } as sample) => {
  let expected =
    switch (use) {
    | Fits => []
    | Wrong => ["ExpectationMismatch"]
    | Missing => ["InexhaustiveMatch"]
    | Redundant => ["Redundant"]
    };
  let programs = spellings(sample);
  same_observation(programs, expected);
};

/* Compare diagnostics as well as successful programs. Put the
   mistake at a payload, independently of the spelling of the type. */
let payload = rs =>
  QCheck.Gen.bool(rs) ? ("false", ["ExpectationMismatch"]) : ("2", []);
let print_variants = ((_, programs)) => String.concat(~sep="\n", programs);
let same_variants = ((expected, programs)) =>
  same_observation(programs, expected);

/* A re-export under an existing name is transparent. A module must
   keep the member for a client that selects it. There compare with a
   second name bound outside and the same export. */
let reexports = rs => {
  open QCheck.Gen;
  let family = bool(rs);
  let parameters = family ? "(a)" : "";
  let arguments = family ? "(Int)" : "";
  let body = family ? "(a, [a])" : "(Int, [Int])";
  let (value, expected) = payload(rs);
  let name = "T" ++ parameters;
  let prefix = "type " ++ name ++ " = " ++ body ++ " in ";
  let alias = "type " ++ name ++ " = ";
  let same = alias ++ (bool(rs) ? "(" ++ name ++ ")" : name);
  let at = "T" ++ arguments;
  let use = (before, typ) =>
    prefix
    ++ before
    ++ "let witness : "
    ++ typ
    ++ " = (1,["
    ++ value
    ++ "]) in let (n, _) = witness in n";
  let items = rhs => "{ type Entry = " ++ at ++ "; " ++ rhs ++ " }";
  let export = line =>
    use("module M = " ++ items(line) ++ " in ", "M.Entry");
  let via = "type Outer = T in ";
  let other = alias ++ "Outer" ++ parameters;
  let signed = (line, def) =>
    use(
      via
      ++ "type S = "
      ++ items(line)
      ++ " in module M : S = "
      ++ items(def)
      ++ " in ",
      "M." ++ at,
    );
  (
    expected,
    [
      use("", at),
      use(same ++ " in ", at),
      export(same),
      use(via ++ "module M = " ++ items(other) ++ " in ", "M.Entry"),
      signed(same, other),
      signed(other, same),
    ],
  );
};

/* The name is fresh in this definition, and each type it reads is
   already in scope. The nonrec word should make no difference at
   any use, including one from an earlier type line. */
let preceding = rs => {
  open QCheck.Gen;
  let family = bool(rs);
  let (head, p, q) = family ? ("A(a)", "a", "A(Int)") : ("A", "Int", "A");
  let wrap = (s, x) =>
    List.fold(
      List.range(0, oneof_list([0, 1, 2], rs)),
      ~init=(s, x),
      ~f=((t, e), _) =>
      ("[" ++ t ++ "]", "[" ++ e ++ "]")
    );
  let (part, expected) = payload(rs);
  let (payload, value) = wrap("(T," ++ p ++ ")", "(true, " ++ part ++ ")");
  let signature = modifier =>
    "{ type First = "
    ++ q
    ++ "; type T = Bool; type "
    ++ modifier
    ++ head
    ++ " = "
    ++ payload
    ++ " }";
  let empty = signature("");
  let explicit = signature("nonrec ");
  let use = prefix =>
    prefix ++ "let witness : M.First = " ++ value ++ " in let _ = witness in 1";
  let signed = (s, m) =>
    use("type S = " ++ s ++ " in module M : S = " ++ m ++ " in ");
  (
    expected,
    [
      use("module M = " ++ empty ++ " in "),
      use("module M = " ++ explicit ++ " in "),
      signed(empty, explicit),
      signed(explicit, empty),
    ],
  );
};

let rings = most =>
  QCheck.make(ring(~most), ~print=r =>
    String.concat(~sep="\n", spellings(r))
  );

/* Each annotated hole projects the type of the next one. The last
   projection reaches Int, independently of which alias asks first. */
let path_clients = ((n, field, (value, expected))) => {
  let rec links = (i, ty) =>
    if (i == n) {
      "let q=" ++ ty ++ ";type D" ++ Int.to_string(i) ++ "=q.T;";
    } else {
      let here = Int.to_string(i);
      let next = Int.to_string(i + 1);
      Printf.sprintf(
        "type C%s=D%s;let p%s:C%s=?;type D%s=p%s.T;%s",
        next,
        next,
        next,
        next,
        here,
        next,
        links(i + 1, "{type T=" ++ ty ++ "}"),
      );
    };
  let (binding, result) =
    field
      ? ("let r:C0=?;let p0=r.x;", "{type T={let x:{type T=Int}}}")
      : ("let p0:C0=?;", "{type T={type T=Int}}");
  let program = (~via="type B=p0.T;", before, after) => {
    let middle = "type C0=D0;" ++ binding ++ via ++ links(0, result);
    "{" ++ before ++ middle ++ after ++ value ++ ":Client}";
  };
  let client = "type Client=B;";
  (
    expected,
    [
      program("", client),
      program("type Unused=B;", client),
      program(client, ""),
      program(~via="let holder={type U=p0.T};type B=holder.U;", client, ""),
    ],
  );
};

/* Adding an unused alias or moving a type equation preserves errors,
   even through a chain of annotated holes. */
let same_path_errors = ((expected, programs)) => {
  let marks = Test_Statics_Modules.marks_of;
  let first = marks(List.hd_exn(programs));
  List.equal(
    String.equal,
    expected,
    List.map(first, ~f=Mark.Variants.to_name),
  )
  && List.for_all(List.tl_exn(programs), ~f=source =>
       same_marks(source, first, marks(source))
     );
};

/* A sealed member rejects the same literal through either name of its module. */
let sealed_clients = read => {
  let (signature, body, client) =
    read
      ? (
        ";let read:T -> Bool",
        "Bool;let read=fun b -> !b",
        ";let result=p.read(x)",
      )
      : ("", "Int", "");
  let program = root => {
    let items =
      Printf.sprintf(
        "{type A=B;let x:A=1;module p:{type T%s}={type T=%s};let q=p;type B=%s.T%s}",
        signature,
        body,
        root,
        client,
      );
    read ? "module M = " ++ items ++ " in M.result" : items;
  };
  [program("p"), program("q")];
};

/* A literal cannot inhabit the abstract type, even under a second name. */
let rejects_literal = programs =>
  List.for_all(
    programs,
    ~f=source => {
      let marks =
        Test_Statics_Modules.marks_at(
          source,
          fun
          | InfoExp({ user_term: { term: Atom(Int(_)), _ }, _ }) => true
          /* Only the literal tests the abstract type. */
          | _ => false,
        );
      List.exists(marks, ~f=Mark.is_expectationmismatch)
      || QCheck.Test.fail_reportf("accepted literal in %s", source);
    },
  );

let same_chain_errors = ((chain, sealed)) =>
  same_path_errors(chain) && rejects_literal(sealed);

let chains = (~most, use) => {
  QCheck.Gen.(
    QCheck.make(
      map(
        ((_, field, _) as sample) =>
          (path_clients(sample), sealed_clients(field)),
        triple(int_bound(most), bool, use),
      ),
      ~print=((chain, sealed)) =>
      print_variants(chain) ++ "\n" ++ String.concat(~sep="\n", sealed)
    )
  );
};

let examples = {
  open Test_Statics_Modules;
  open Test_Statics_Naming;
  let good = no_marks_test;
  let two = "{ type A = + X + Y(B); type B = + Z(A) }";
  let reversed = "{ type B = + Z(A); type A = + X + Y(B) }";
  let loop = (name, src) =>
    single_mark_test(name, src, Mark.is_typentrydependsonitself);
  [
    good(
      "The tree and the forest",
      "module M = { type Tree = + Node(Int, Forest); type Forest = + Nil + Cons(Tree, Forest); let leaf : Tree = Node(0, Nil) } in (M.leaf : M.Tree)",
    ),
    test("The two spellings of the tree and forest", () => {
      let use = (prefix, tree) =>
        prefix
        ++ " in let witness : "
        ++ tree
        ++ " = Node(1, Nil) in case witness | Node(n, _) => n end";
      Alcotest.(check(bool))(
        "same type and result",
        true,
        same_observation(
          [
            use(
              "type Both = (tree = + Node(Int, Both..forest), forest = + Nil + Cons(Both..tree, Both..forest))",
              "Both..tree",
            ),
            use(
              "module M = {type Tree = + Node(Int, Forest); type Forest = + Nil + Cons(Tree, Forest)}",
              "M.Tree",
            ),
          ],
          [],
        ),
      );
    }),
    good(
      "A type can see a later family in a signature",
      "type S = { type T = P(Int); type P(a) = [a]; let x : T } in module M : S = {type P(a) = [a]; type T = [Int]; let x = [1]} in (M.x : [Int])",
    ),
    good(
      "Only a type line sees the later type",
      "type Forest = Bool in { type T = Forest; let before : Forest = true; type Forest = Int; let after : T = 1 }",
    ),
    single_mark_test(
      "The local T is the one Skel names (Skel.Stacks)",
      "type T = + A in {type Skel = T; type T = [Skel]; let x : T = [A]}",
      Mark.is_expectationmismatch,
    ),
    good(
      "Re-exporting a type does not rebind a constructor",
      "type T = + X in type U = + X + Z in type T = T in let x = X in (x : U)",
    ),
    good(
      "A type re-exported under its name",
      "type T = Int in type T = ((T)) in module M = {type T = T} in (1 : M.T)",
    ),
    good(
      "A signature can re-export a surrounding parameter",
      "type S(T) = {type T = T; let x : T} in module M : S(Int) = {type T = Int; let x = 1} in (M.x : Int)",
    ),
    good(
      "A re-export uses the binding immediately before it",
      "type T = Bool in module M = {type A = B; type T = Int; type T = T; type B = T} in ((1 : M.A), (2 : M.T))",
    ),
    good(
      "A re-export in the middle of a group",
      "type T = Int in module M = {type A = (T, B); type T = T; type B = [A]} in ((1, []) : M.A)",
    ),
    good(
      "Re-export of a family with the same arguments",
      "type T(a,b) = (a,b) in type T(x,y) = (T(x,y)) in module M = {type T(a,b) = T(a,b)} in ((1,true) : M.T(Int,Bool))",
    ),
    good(
      "A re-export inside a family signature",
      "type T(a) = [a] in type S = {type T(b) = T(b)} in fun (m : S) -> ([1] : m.T(Int))",
    ),
    good(
      "Nonrec stays a name in values and labels",
      "let nonrec = 1 in ((nonrec=nonrec, other=0).nonrec : Int)",
    ),
    good(
      "The same name in a type, a nonrec type and a value",
      "type T = Int in module M = {type A = T; type nonrec B = T; let x : T = 1; type T = Bool} in ((true : M.A), (M.x : M.B))",
    ),
    good(
      "An explicit nonrec only sees preceding types",
      "type Forest = Int in module M = {type Earlier = A; type nonrec A = Forest; type Forest = Bool} in ((1 : M.Earlier), (2 : M.A), (true : M.Forest))",
    ),
    good(
      "Nonrec inside a signature",
      "type T = Int in type S = {type U = A; type nonrec A = [T]; type T = Bool} in fun (m : S) -> ([1] : m.U)",
    ),
    good(
      "A nonrec family can wrap the preceding family",
      "type T(a) = [a] in module M = {type nonrec T(a) = (a,T(a))} in ((1,[1]) : M.T(Int))",
    ),
    good(
      "A nonrec alias outside a module uses the surrounding name",
      "type T = Int in type nonrec T = [T] in ([1] : T)",
    ),
    good(
      "A nonrec alias still introduces constructors",
      "module M = {type nonrec T = + This + That; let x : T = This} in M.x",
    ),
    single_mark_test(
      "A nonrec line cannot see a later name",
      "{type nonrec A = B; type B = Int}",
      equal_mark(TypFreeTypeVariable("B")),
    ),
    single_mark_test(
      "A nonrec line cannot see itself",
      "type nonrec A = [A] in 1",
      equal_mark(TypFreeTypeVariable("A")),
    ),
    loop("A return through a nonrec line", "{type A = B; type nonrec B = A}"),
    loop(
      "A return through a nonrec line under a constructor",
      "{type A = [B]; type nonrec B = A}",
    ),
    loop(
      "A nonrec return in a signature",
      "type S = {type A = [B]; type nonrec B = (Int,A)} in 1",
    ),
    good(
      "A list is still recursive under a surrounding alias",
      "type T = Bool in type T = [T] in ([[]] : T)",
    ),
    single_mark_test(
      "Without a preceding type an identity is unbound",
      "{type T = T}",
      equal_mark(TypFreeTypeVariable("T")),
    ),
    single_mark_test(
      "Without a preceding family an identity is unbound",
      "type T(a) = T(a) in 1",
      equal_mark(TypFreeTypeVariable("T")),
    ),
    good(
      "The first binder reaches back and the last is exported",
      "module M = { type A = T; type T = Int; type B = T; type T = Bool } in ((1 : M.A), (2 : M.B), (true : M.T))",
    ),
    good(
      "A parameter binds more closely",
      "module M = { type Id(a) = a; type a = Bool } in (1 : M.Id(Int))",
    ),
    good(
      "A later name hides an outer parameter",
      "type S(a) = { type T = a; type a = Int } in module M : S(Bool) = {type T = Int; type a = Int} in (1 : M.T)",
    ),
    good(
      "Type lines on either side of a value",
      "{ type A = B; let x : A = 1; type B = Int }",
    ),
    good(
      "A list guards recursion",
      "{ type A = B; type B = [A]; let x : B = [[]] }",
    ),
    loop(
      "One mark for two families",
      "{ type A(a) = B(a); type B(b) = A(b) }",
    ),
    good(
      "A fold preserves a literal re-export",
      "type T=Int in type T=^^fold(T) in (1:T)",
    ),
    has_mark_test(
      "Permuted parameters make a recursive call",
      "type T(a,b)=Int in type T(a,b)=T(b,a) in ()",
      Mark.is_typonlyitself,
    ),
    good(
      "A folded argument still re-exports its family",
      "type T(a)=Int in type T(a)=T(^^fold(a)) in (1:T(Int))",
    ),
    good(
      "A parameter shadows a later nonrec type",
      "{type A(B)=B;type nonrec B=A(Int)}",
    ),
    good(
      "A path through its own inferred field stops unfolding",
      "{type A=B;let r:A=?;let p=r.x;type B={let x:{type T=[p.T]}}}",
    ),
    loop("A cycle cannot take parameters forever", "{type A=B;type B(a)=A}"),
    loop(
      "A cycle through a sibling projection",
      "{type A=B..x;type B=(x=A,y=Int)}",
    ),
    good(
      "A sibling projection keeps the selected type",
      "{type A=B..x;type B=(x=Int,y=A);let x:A=1}",
    ),
    single_mark_test(
      "A Boolean cannot inhabit the sibling's Int field",
      "module M={type A=B..x;type B=(x=Int,y=A);let x:A=true} in M.x+1",
      Mark.is_expectationmismatch,
    ),
    single_mark_test(
      "A sibling alias of a family needs its argument",
      "{type A=B;type B(a)=[A]}",
      Mark.is_typkindmismatch,
    ),
    single_mark_test(
      "A sibling alias accepts only the family's arity",
      "module M={type A=B;type B(a)=[A(a)];let x:A(Int,Int)=1} in if M.x then 0 else 1",
      Mark.is_typparamapplyaritymismatch,
    ),
    test("A closed alias keeps the kind of a later abstract family", () => {
      List.iter(
        [
          "{type A=F; type F(a); let x:A(Int)}",
          "{type F(a); type A=F; let x:A(Int)}",
        ],
        ~f=source => {
          let ctx = Ctx.empty;
          let ty =
            TypeDecl.close(ctx, Typ.resolve_vars(ctx, parse_typ(source)));
          let (_, map) =
            Statics.utyp_to_info_map(
              ~ctx,
              ~ancestors=[],
              ty,
              Statics.Map.empty,
            );
          let kinds =
            List.filter_map(
              infos_in(map),
              ~f=info => {
                let ctx = Info.ctx_of(info);
                Option.bind(
                  Ctx.lookup_tvar_as_written(ctx, "A"),
                  ~f=Ctx.lookup_tvar_typ_kind(ctx),
                );
              },
            );
          Alcotest.(check(bool))(
            source,
            true,
            !List.is_empty(kinds)
            && List.for_all(
                 kinds,
                 ~f=TypKind.equal(TypKind.arrows([Type], Type)),
               ),
          );
        },
      )
    }),
    test("A type label never binds the root of a module path", () => {
      let check = (source, free, deps) => {
        let ty = parse_typ(source);
        let names = vars => List.map(vars, ~f=TyVar.written);
        Alcotest.(check(list(string)))(
          source,
          free,
          names(Typ.free_vars(ty)),
        );
        Alcotest.(check(list(string)))(
          source,
          deps,
          names(TypWalk.type_dependencies(ty)),
        );
      };
      check("{type A=M.T; type M=Int}", ["M"], []);
      check("{type A=(M,N,M.T); type M=Int}", ["N", "M"], ["N"]);
      check("{module M:{type T}; type A=M.T; type M=Int}", [], []);
      check("{module M:{type T}; type A=(M.T,M)}", ["M"], ["M"]);
    }),
    test("Checking and naming choose the same first later T", () => {
      switch (
        Test_Statics_ParameterizedTypes.parse_menhir_exp(
          "{ type A=T; type T=Int; type T=Bool }",
        ).
          term
      ) {
      | Module(items) =>
        let defs = TermBase.module_equations(items);
        let (tp, body) = List.hd_exn(defs);
        let heads = List.map(defs, ~f=fst);
        let first = TPat.rep_id(List.nth_exn(heads, 1));
        let check = (place, ctx) => {
          let t = Option.value_exn(Ctx.lookup_tvar_as_written(ctx, "T"));
          Alcotest.(check(bool))(
            place,
            true,
            TyVar.equal(t, TyVar.at("T", Binder(first))),
          );
        };
        check(
          "naming",
          Typ.forward_scope(~by_site=true, heads, Ctx.empty, body),
        );
        TypeDecl.with_module(
          Ctx.empty,
          items,
          (ctx, resolve) => {
            let decl = Option.value_exn(resolve(ctx, tp, body));
            check("checking", decl.peers);
          },
        );
      /* Only a module supplies the items compared here. Any other parse must fail. */
      | _ => Alcotest.fail("expected a module")
      }
    }),
    loop("One mark for two aliases", "{ type A = B; type B = A }"),
    loop(
      "A circle through a changing argument",
      "{ type A(a) = B([a]); type B(b) = A(b) }",
    ),
    test("The diagnostic names the type being defined", () =>
      error_says(
        "type S = {type A = [B]; type nonrec B = (Int,A)} in 1",
        "entry B depends on itself",
      )
    ),
    test("A member kind mismatch preserves the cycle diagnostic", () => {
      let source = "module M : {type B} = {type A(a)=B(a); type B(b)=A(b)} in ()";
      Alcotest.(check(list(string)))(
        source,
        ["HiddenType", "TypEntryDependsOnItself"],
        marks_of(source)
        |> List.map(~f=Mark.Variants.to_name)
        |> List.sort(~compare=String.compare),
      );
      error_says(source, "Type member B has kind");
      error_says(source, "entry B depends on itself");
    }),
    test("Two independent circles each get a mark", () => {
      let source = "{ type A = B; type C = D; type B = A; type D = C }";
      let errors = Haz3lcore.ErrorPrint.all(statics(parse_exp(source)));
      Alcotest.(check(int))(source, 2, List.length(errors));
      List.iter(errors, ~f=message =>
        Alcotest.(check(bool))(
          message,
          true,
          String.is_substring(message, ~substring="depends on itself"),
        )
      );
    }),
    loop(
      "One mark in a signature",
      "type S = { type A = B; type B = C; type C = A } in ()",
    ),
    loop(
      "The alias leading to a circle gets no mark",
      "{ type C = A; type A = B; type B = A }",
    ),
    loop(
      "An identity does not guard recursion",
      "type Id(a) = a in { type A = Id(B); type B = A }",
    ),
    good(
      "A nested module under a second name",
      "module M = { module I = { type A(a) = + X(a) + Y(B(a)); type B(b) = + Z(A(b)) } } in module N = M.I in (Y(Z(X(1))) : N.A(Int))",
    ),
    good(
      "Unequal arities",
      "module M = { type A = + X + Y(B(Int)); type B(b) = + Z(b, A) } in (Y(Z(0, X)) : M.A)",
    ),
    good(
      "A type leaving its module",
      "let x = (module M = "
      ++ two
      ++ " in (Y(Z(X)) : M.A)) in module N = "
      ++ reversed
      ++ " in (x : N.A)",
    ),
    good(
      "A new name and a new module",
      "module M = "
      ++ two
      ++ " in module N = M in module P = "
      ++ reversed
      ++ " in ((X : N.A) : P.A)",
    ),
    good(
      "Applying to an anonymous module",
      "type S = "
      ++ two
      ++ " in let f = fun (m : S) -> (Y(Z(X)) : m.A) in module M = "
      ++ reversed
      ++ " in (f("
      ++ two
      ++ ") : M.A)",
    ),
    Alcotest.test_case(
      "A returned group prints as definitions that read back",
      `Slow,
      () => {
        let readable = src => {
          let inspect = src => {
            let exp = parse_exp(src);
            let (map, elab) = StandaloneProgram.statics_and_elab(exp);
            Alcotest.(check(list(string)))(
              src,
              [],
              Haz3lcore.ErrorPrint.all(map),
            );
            let info =
              Statics.Map.lookup_exp(Exp.rep_id(exp), map)
              |> Option.value_exn;
            (elab, info.elab_syn_ty);
          };
          let (elab, original) = inspect(src);
          let value = Test_Evaluator_Prelude.evaluate(elab);
          let printed = QCheck_Util.show_core_exp(value);
          let (_, reread) = inspect(printed);
          Alcotest.(check(bool))(
            src ++ " printed as " ++ printed,
            true,
            Typ.equal_up_to_aliases(Ctx.empty, original, reread)
            && Typ.equal_up_to_aliases(Ctx.empty, reread, original),
          );
        };
        List.iter(
          [
            two,
            "typfun T -> {type nonrec T = [T]}",
            "typfun T -> {type nonrec A = [T]; type T = Bool}",
            "typfun T -> {type A = [T]; type T = Bool}",
            "typfun T -> {type T = T}",
            "{ type Tree = + Node(Int, Forest); type Forest = + Nil + Cons(Tree, Forest) }",
            "{ type A = [B]; type B = [A] }",
            "{ type Even = [Odd]; type Odd = [Even]; type U = [Odd] }",
            "{ type A = [B]; type B = (A, Int); type Old = B; type U = poly B -> (Old, B) }",
            "{ type A = [B]; type B = (A, Int); type Old = B; type U = {type B = Int; type V = Old} }",
            "module M = { type A = + X + Y(B); type B = + Z(A) } in {type Tree = M.A; type Forest = M.B}",
            "module M = { type A = [B]; type B = [A] } in {type B = M.A; type A = M.B}",
            "module M = { type A = + X + Y(B); type B = + Z(A) } in {type Elm = M.A; type Oak = M.A; type Forest = M.B}",
            "module M = {type A(a) = + X(a) + Y(B(a)); type B(b) = + Z(A(b))} in {type Tree = M.A; type Forest = M.B}",
            "{ type U = (Int,A); type A = [B]; type B = [A] }",
            "{ type A(a) = [B(a)]; type B(a) = [A(a)]; type U = [A(Int)] }",
            "{ type A = (Int,[B]); type B = [A]; type U = {type V = B} }",
            "{ type A(a) = [B(a)]; type B(b) = (b, [A(b)]) }",
            "{ type A = [B(Int)]; type B(b) = (b, [A]) }",
            "{ type A(a,b) = [B(a)]; type B(b) = (b, [A(b, Int)]) }",
            "{ type A = B; type B = [A] }",
            "{ type A(a) = + Done(a) + Step(B([a])); type B(b) = + Less(A(b)) }",
            "{ type a0(a) = [B(a)]; type B(a) = (a, [a0(a)]) }",
            "{ type B = Int; type A = [B]; type B = [C]; type C = (Int, [B]) }",
          ],
          ~f=readable,
        );
        /* Once a member is hidden or specialized its short name
           might stand for another type, or for no type at all. */
        List.iter(
          [
            "{ type A = [B]; type B = (A, Int); type B = Bool }",
            "module M = { type A(a) = (a, [B([a])]); type B(b) = (b, [A(b)]) } in { type A = M.A(Int); type B = M.B(Int) }",
            "module M = { type A = [B]; type B = (A, Int) } in { type A = M.A; type B = Bool }",
          ],
          ~f=readable,
        );
      },
    ),
    Alcotest.test_case(
      "A module returned as a value does not show the order of the equations",
      `Quick,
      () => {
        let result = text => {
          let (map, elab) =
            StandaloneProgram.statics_and_elab(parse_exp(text));
          Alcotest.(check(list(string)))(
            text,
            [],
            Haz3lcore.ErrorPrint.all(map),
          );
          /* A module value keeps its source order. Compare its members
             by name, without reordering any type inside a member. */
          switch (Test_Evaluator_Prelude.evaluate(elab).term) {
          | Module(items) =>
            List.map(items, ~f=item =>
              QCheck_Util.show_core_exp(Exp.fresh(Module([item])))
            )
            |> List.sort(~compare=String.compare)
          /* Only a module supplies the items compared here. Any other parse must fail. */
          | _ => Alcotest.fail("expected a module")
          };
        };
        Alcotest.(check(list(string)))(
          "same value",
          result(two),
          result(reversed),
        );
      },
    ),
    good(
      "A module type is independent of declaration order",
      "if true then " ++ two ++ " else " ++ reversed,
    ),
    good(
      "Two bindings with the same spelling on the cycle",
      "module M = { type A = + F(C); type B = + N + G(A); type A = + H(B); type C = + I(A) } in (H(G(F(I(H(N))))) : M.A)",
    ),
    good(
      "A hidden member in the group is closed",
      "module M = { type A = + Z + X(B); type B = + Y(A); type B = Bool } in ((X(Y(Z)) : M.A), (true : M.B))",
    ),
    good(
      "A type can depend on a later type which uses a previous module",
      "module M = { type First = Last; module P = {type T = Int}; type Last = P.T } in (2 : M.First)",
    ),
    good(
      "The same in a signature",
      "type S = { type First = Last; module P : {type T = Int}; type Last = P.T } in fun (m : S) -> (2 : m.First)",
    ),
    single_mark_test(
      "The earlier type has its final meaning before the module",
      "{ type A = B; let x : A = false; module P = { type T = Int }; type B = P.T }",
      Mark.is_expectationmismatch,
    ),
    single_mark_test(
      "An intervening module may itself refer to an earlier type",
      "{ type A = B; let x : A = false; type C = Int; module P = {type T = C}; type B = P.T }",
      Mark.is_expectationmismatch,
    ),
    single_mark_test(
      "Forward chains through more than one earlier module",
      "{ type A = B; let x : A = false; type C = D; module P = {type T = C}; type B = P.T; module Q = {type T = Int}; type D = Q.T }",
      Mark.is_expectationmismatch,
    ),
    good(
      "A type beside a path creates no dependency on a module of its name",
      "type X=Int in module V={type T=Int} in {type A=B; module X={let u:A=?}; type nonrec B=(V.T,X); let x:A=(1,2)}",
    ),
    good(
      "Intervening module shadows a path only on the later line",
      "module P = { type T = Bool } in { type A = (P.T,B); let x : A = (true,2); module P = {type T = Int}; type B = P.T }",
    ),
    good(
      "Intervening value is the second name of a module",
      "module P = {type T = Int} in { type A = B; let m = P; type B = m.T; let x : A = 1 }",
    ),
    good(
      "A recursive group can contain a path rooted between two declarations",
      "module M = { type A = + X + Y(B); module P = { type T = Int }; type B = + Z(P.T,A) } in (Y(Z(1,X)) : M.A)",
    ),
    single_mark_test(
      "An occurrence of self beside a sibling",
      "module M = { type A = + X + Y(B); type B = + N + S(A, B) } in (Y(S(X, false)) : M.A)",
      Mark.is_expectationmismatch,
    ),
    good(
      "A chain of family aliases in a group",
      "module M = {type A = B; type B = C; type C = D; type D(a) = + End(a) + Next(A(a))} in (Next(End(1)) : M.A(Int))",
    ),
    single_mark_test(
      "The kind of a family is known through several aliases",
      "module M = {type A = B; type B = C; type C = D; type D(a) = + End(a) + Next(A(a))} in (1 : M.A)",
      Mark.is_typkindmismatch,
    ),
    good(
      "A family alias within the group",
      "module M = { type A = B; type B(b) = + Z(b) + Y(A(b)) } in (Y(Z(1)) : M.A(Int))",
    ),
    good(
      "A type family through a curried alias",
      "module M = { type A(a) = abs b -> + X(a) + Y(B(b)); type B(c) = + Z(c,A(Int)(c)) } in (Y(Z(true,X(1))) : M.A(Int)(Bool))",
    ),
    good(
      "Type definitions in signatures see their surrounding group",
      "{ type A = { type Field = B }; type B = Int; let x : A = { type Field = Int } }",
    ),
    shows(
      "A signature can name an outer parameter hidden by the same line",
      "typfun T -> let it = {type nonrec T = [T]} in it",
      "{ type nonrec T = [T] }",
    ),
    shows(
      "A signature can name an outer parameter hidden by a later line",
      "typfun T -> let it = {type nonrec A = [T]; type T = Bool} in it",
      "{ type nonrec A = [T]; type T = Bool }",
    ),
    shows(
      "A nested signature still uses the outer parameter",
      "typfun T -> let it = {type nonrec A = {let y:T}; type T = Bool} in it",
      "{ type nonrec A = { let y:T }; type T = Bool }",
    ),
    shows(
      "A signature value names an outer parameter before it is hidden",
      "typfun T -> fun (m : {let x : T; type T = Int}) -> let it = m in it",
      "{ let x:T; type T = Int }",
    ),
    shows(
      "A value before a local type keeps the outer name",
      "type T = Int in let it = {let x : T = 1; type T = Bool} in it",
      "{ let x:T; type T = Bool }",
    ),
    shows(
      "A nonrec type can name both a previous sibling and the outer name",
      "typfun T -> let it = {type B = Bool; type nonrec A = (B,T); type T = Int} in it",
      "{ type B = Bool; type nonrec A = (B, T); type T = Int }",
    ),
    shows(
      "An earlier type still sees a later name that hides an outer one",
      "typfun T -> let it = {type A = [T]; type T = Bool} in it",
      "{ type A = [T]; type T = Bool }",
    ),
    shows(
      "The surrounding T is visible in a re-export",
      "type T = Int in let it = {type T = T} in it",
      "{ type T = T }",
    ),
    good(
      "A re-export behind an intervening binder remains the same type",
      "type T = Int in type S = {type T = T} in type T = Bool in module M : S = {type T = Int} in (1 : M.T)",
    ),
    good(
      "A re-export in a module leaves an intervening constructor alone",
      "type T = + X in type U = + X + Z in {type T = T; let x = X; let y : U = x}",
    ),
    shows(
      "The signature of a forward definition names its sibling",
      "let it = { type A = B; type B = Int } in it",
      "{ type A = B; type B = Int }",
    ),
    shows(
      "The signature of a component is written by name",
      "let it = " ++ two ++ " in it",
      "{ type A = + X + Y(B); type B = + Z(A) }",
    ),
    shows(
      "Called Tree inside",
      "{ type Tree = + Node(Int, Forest); type Forest = + Nil + Cons(Tree, Forest); let it : Tree = Node(0, Nil); let x = it }",
      "Tree",
    ),
    shows(
      "Called M.Tree outside",
      "module M = { type Tree = + Node(Int, Forest); type Forest = + Nil + Cons(Tree, Forest); let x : Tree = Node(0, Nil) } in let it = M.x in it",
      "M.Tree",
    ),
    shows(
      "An implicitly quantified function keeps its local family name",
      "{type A(a) = + L(a) + R(B(a)); type B(b) = [A(b)]; let f : a -> A(a) = fun x -> L(x); let it = f; let x = it}",
      "a -> A(a)",
    ),
    shows(
      "An implicitly quantified function keeps its exported family name",
      "module M = {type A(a) = + L(a) + R(B(a)); type B(b) = [A(b)]; let f : a -> A(a) = fun x -> L(x)} in let it = M.f in it",
      "a -> M.A(a)",
    ),
  ];
};

/* Both entries lead to the same module. Without sharing each extra
   equation doubles the work of guarding the cast to an unknown. */
let guard_cost = n => {
  let items =
    List.init(
      n,
      ~f=i => {
        let name = "T" ++ Int.to_string(i + 1);
        let body =
          i == n - 1
            ? "{let x:Int; let again:() -> T0}"
            : "(" ++ name ++ "," ++ name ++ ")";
        "type T" ++ Int.to_string(i) ++ "=" ++ body;
      },
    )
    |> String.concat(~sep="; ");
  let ctx = Ctx.empty;
  let ty = parse_typ("{" ++ items ++ "}..T0");
  let ty = TypeDecl.read(ctx, Typ.resolve_vars(ctx, ty));
  let ana = Typ.temp(Unknown(Internal));
  let x = parse_exp("x");
  let before = TypWalk.work^;
  let cast = StaticsBase.at_unknown(ctx, ~ana, x, ty);
  Alcotest.(check(bool))("guarded", true, Option.is_some(cast));
  TypWalk.work^ - before;
};

let guard_scaling =
  Alcotest.test_case(
    "Guarding repeated sibling projections",
    `Quick,
    () => {
      let small = guard_cost(5);
      let large = guard_cost(10);
      Alcotest.(check(bool))("walking", true, large <= 3 * small);
    },
  );

/* A tuple or module can share the same Known.parts across many entries.
   Comparing two copies across retry passes must stay linear in the shared
   graph, not exponential in the number of paths through it. */
let known_equal_scaling =
  Alcotest.test_case(
    "Comparing shared module knowledge stays linear",
    `Quick,
    () => {
      let build = (~leaf_name, n) => {
        let leaf = Known.at(Typ.temp(Var(TyVar.of_written(leaf_name))));
        let rec go = (k, depth) =>
          if (depth == 0) {
            k;
          } else {
            let parent = Known.entries([k, k]);
            go(
              {
                ...parent,
                at:
                  Some(
                    Typ.temp(
                      Var(TyVar.of_written("p" ++ Int.to_string(depth))),
                    ),
                  ),
              },
              depth - 1,
            );
          };
        go(leaf, n);
      };
      let count = n => {
        let a = build(~leaf_name="m", n);
        let b = build(~leaf_name="m", n);
        let steps = ref(0);
        let equal =
          Known.equal(
            ~typ=
              (x, y) => {
                incr(steps);
                Typ.equal(x, y);
              },
            a,
            b,
          );
        Alcotest.(check(bool))("equal", true, equal);
        steps^;
      };
      let small = count(6);
      let large = count(12);
      Alcotest.(check(bool))("linear", true, large <= 3 * small);
      Alcotest.(check(bool))(
        "distinct leaves differ",
        false,
        Known.equal(
          ~typ=Typ.equal,
          build(~leaf_name="m", 6),
          build(~leaf_name="n", 6),
        ),
      );
    },
  );

let cost = (shape, n) => {
  let items =
    List.init(
      n,
      ~f=i => {
        let next = (i + 1) mod n;
        let rhs =
          switch (shape) {
          | "independent" => "[Int]"
          | "chain" when next == 0 => "[Int]"
          | _ => "[T" ++ Int.to_string(next) ++ "]"
          };
        Printf.sprintf("type T%d = %s", i, rhs);
      },
    );
  let prog = read("{ " ++ String.concat(~sep="; ", items) ++ " }");
  let ctx = Builtins.ctx_init(Some(Int));
  let work = TypWalk.work^;
  let built = IdTagged.built^;
  let (m, _) = Statics.mk(CoreSettings.on, ctx, prog);
  let work = TypWalk.work^ - work;
  let built = IdTagged.built^ - built;
  if (!List.is_empty(errors(m))) {
    Alcotest.fail("bad type in the counts");
  };
  (work, built);
};
let costs =
  List.map(["independent", "chain", "ring"], ~f=shape =>
    Alcotest.test_case(
      shape,
      `Quick,
      () => {
        let (a, b) = cost(shape, 50);
        let (c, d) = cost(shape, 100);
        Alcotest.(check(bool))("walking", true, c <= 3 * a);
        Alcotest.(check(bool))("building", true, d <= 3 * b);
      },
    )
  );

let tests = (
  "Statics.TypeGroups",
  examples
  @ [guard_scaling, known_equal_scaling]
  @ costs
  @ [
    Test_Statics_Modules.no_marks_test(
      "A later abstract type supplies the identity of its alias",
      "fun (m : {type A = T; type T; let x : A}) -> let _ = (m.x : m.T) in 0",
    ),
    Test_Statics_Modules.single_mark_test(
      "A forward alias of a hidden type is still abstract",
      "fun (m : {type A = T; type T; let x : A}) -> (m.x : Bool)",
      Mark.is_expectationmismatch,
    ),
    Test_Statics_Modules.no_marks_test(
      "A recursive equation can refer to a later abstract type",
      "type S = {type A = B; type B = (A, T); type T; let x : B} in fun (m:S) -> let _ = (m.x : (m.A, m.T)) in 0",
    ),
    Test_Statics_Modules.no_marks_test(
      "A module path creates no cycle through a type with that name",
      "module T = {type X=Int} in {type A=T.X; type nonrec T=A}",
    ),
    Test_Statics_Modules.no_marks_test(
      "A forward alias retries when a path's module identity arrives later",
      "module r = { type S = Int } in module M = { type Want = D; module p : { type T; let mk : T; let read : T -> Bool } = { type T = Bool; let mk = true; let read = fun b -> !b }; type A = B; let x : A = p.mk; module r = { type S = () }; let f = fun (_ : Want) -> p; let q = f(); type B = q.T; type D = r.S; let result = p.read(x) } in M.result",
    ),
  ]
  @ QuickAndSlow.law(
      ~quick=2,
      ~count=20,
      "Putting in a literal re-export preserves types, marks and values",
      QCheck.make(reexports, ~print=print_variants),
      same_variants,
    )
  @ QuickAndSlow.law(
      ~quick=3,
      ~count=12,
      "A definition using only preceding names is the same with nonrec",
      QCheck.make(preceding, ~print=print_variants),
      same_variants,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=200,
      "Type items and paired entries give equal types, marks and values",
      rings(3),
      ~slow_cases=rings(5),
      same,
    )
  @ QuickAndSlow.law(
      ~quick=1,
      ~count=30,
      "Aliasing a module or reordering type equations preserves errors",
      chains(~most=1, _ => ("true", ["ExpectationMismatch"])),
      ~slow_cases=chains(~most=4, payload),
      same_chain_errors,
    ),
);
