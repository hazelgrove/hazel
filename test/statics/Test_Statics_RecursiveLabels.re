/* 2254/F204. A recursive labeled tuple is a tuple wherever a tuple is
   expected: at a projection, at an extension, and where a single value or
   pattern is lifted into one of one label, unless it is nothing but labels:
   that would not end. */

let evaluates_to = Test_Statics_EmbeddedTypes.evaluates_to;

let rose = "type R(a) = (hd = a, tl = [R(a)]) in let r : R(Int) = (hd = 1, tl = [(hd = 2, tl = [])]) in ";
let nest = "type B(a) = (v = [B(a)]) in ";

let with_errors = (count, name, program) =>
  Alcotest.(
    test_case(name, `Quick, () =>
      check(
        int,
        "static errors",
        count,
        List.length(Test_Statics_FamilyMeet.errors(program)),
      )
    )
  );

let one_error = with_errors(1);

let without_errors = (~speed_level=`Quick, name, program) =>
  Alcotest.(
    test_case(name, speed_level, () =>
      check(
        list(string),
        "no static errors",
        [],
        Test_Statics_FamilyMeet.errors(program),
      )
    )
  );

let omega = "(abs a -> (a(a), a(a)))(abs a -> (a(a), a(a)))";
let tree = "type T = (a = Int, b = [T]) in ";
let kids = "type R = (kids = [R]) in ";

/* [inner] inside [depth] pairs of [left] and [right]. */
let nested = (~depth, left, inner, right) =>
  String.concat(List.init(depth, ~f=_ => left))
  ++ inner
  ++ String.concat(List.init(depth, ~f=_ => right));

/* `type L1 = (next = …Int…) in type L2 = (next = …L1…) in …`. */
let levels = (~depth, field) =>
  String.concat(
    List.init(depth, ~f=i =>
      Printf.sprintf(
        "type L%d = (next = %s) in ",
        i + 1,
        field(i == 0 ? "Int" : Printf.sprintf("L%d", i)),
      )
    ),
  );

/* `fun (r : L30) -> case r | [[…1…]] => …`, and the same with `[] :: _`, each
   lifted at every level. The work is up to the cube of the depth, so a quick run
   compares that of two small depths: were a level gone through twice, the second
   would take sixty times that of the first. */
let list_patterns = {
  let program = (pattern, depth) =>
    levels(~depth, before => "[" ++ before ++ "]")
    ++ Printf.sprintf("fun (r : L%d) -> case r | ", depth)
    ++ pattern(depth)
    ++ " => 1 | _ => 2 end";
  let lifted = (name, pattern) => [
    Test_TypWalk.at_once(
      ~count=Language.IdTagged.built, ~n=4, ~growth=10, name, depth =>
      Alcotest.(
        check(
          list(string),
          "no static errors",
          [],
          Test_Statics_FamilyMeet.errors(program(pattern, depth)),
        )
      )
    ),
    without_errors(
      ~speed_level=`Slow,
      name ++ ", thirty of them",
      program(pattern, 30),
    ),
  ];
  lifted("list patterns lifted at many levels", depth =>
    nested(~depth, "[", "1", "]")
  )
  @ lifted("cons patterns at many levels", depth =>
      nested(~depth=depth - 1, "(", "[]", " :: _)")
    );
};

/* `type R1 = rec T1 -> (x = Int) in type R2 = rec T2 -> (x = R1) in …` */
let finite_chain = (~depth) =>
  String.concat(
    List.init(depth, ~f=i =>
      Printf.sprintf(
        "type R%d = rec T%d -> (x = %s) in ",
        i + 1,
        i + 1,
        i == 0 ? "Int" : Printf.sprintf("R%d", i),
      )
    ),
  );

let tests = (
  "Statics.RecursiveLabels",
  [
    evaluates_to("a projection", "1", rose ++ "r.hd"),
    evaluates_to(
      "a projection from a list of them",
      "[2]",
      rose ++ "r.tl.hd",
    ),
    evaluates_to("an extension", "3", rose ++ "(r ... (y = 3)).y"),
    evaluates_to("an extended field", "1", rose ++ "((y = 3) ... r).hd"),
    evaluates_to(
      "a type without parameters",
      "1",
      "type R = (hd = Int, tl = [R]) in let r : R = (hd = 1, tl = []) in r.hd",
    ),
    evaluates_to(
      "a recursive function over a rose tree",
      "3",
      "type Rose(a) = (value = a, children = [Rose(a)]) in let sum : Rose(Int) -> Int = fun t -> t.value + (case t.children | [] => 0 | c :: _ => sum(c) end) in sum((value = 1, children = [(value = 2, children = [])]))",
    ),
    evaluates_to(
      "a tuple of one label, written out",
      "1",
      nest
      ++ "let b : B(Int) = (v = [(v = [])]) in case b.v | [_] => 1 | _ => 2 end",
    ),
    evaluates_to(
      "a value is lifted into it",
      "1",
      nest ++ "let b : B(Int) = [] in case b.v | [] => 1 | _ => 2 end",
    ),
    evaluates_to(
      "and into one without parameters",
      "[]",
      kids ++ "let r : R = [] in r.kids",
    ),
    evaluates_to(
      "and at each level",
      "[(v = []), (v = [(v = [])])]",
      nest ++ "let b : B(Int) = [[], [[]]] in b.v",
    ),
    evaluates_to(
      "and where its type is not known",
      "(v = [(v = [])])",
      nest ++ "let u : Any = (v=[(v=[])]) in (u : B(Int))",
    ),
    evaluates_to(
      "and a pattern",
      "1",
      nest ++ "let b : B(Int) = (v = []) in case b | [] => 1 | _ :: _ => 2 end",
    ),
    evaluates_to(
      "a pattern lifted inside a lifted pattern, without recursion",
      "1",
      "let p : (a = (b = Int)) = 1 in case p | 1 => 1 | _ => 2 end",
    ),
    evaluates_to(
      "an argument that has the type is not lifted again",
      "0",
      nest
      ++ "let b : B(Int) = (v = []) in let f : B(Int) -> Int = fun x -> case x.v | [] => 0 | _ => 1 end in f(b)",
    ),
    /* A lift at every level, or a list. Were any to analyze what is in it
       twice at one type, these would not finish. */
    without_errors(
      "patterns lifted at many levels",
      levels(~depth=30, before => "Option(" ++ before ++ ")")
      ++ "fun (l : L30) -> case l | "
      ++ nested(~depth=30, "Some(", "1", ")")
      ++ " => 1 | _ => 2 end",
    ),
    without_errors(
      "values lifted at many levels",
      levels(~depth=30, before => "[" ++ before ++ "]")
      ++ "let r : L30 = "
      ++ nested(~depth=30, "[", "1", "]")
      ++ " in 1",
    ),
    without_errors(
      "values lifted at many levels, by a constructor",
      levels(~depth=30, before => "Option(" ++ before ++ ")")
      ++ "let l : L30 = "
      ++ nested(~depth=30, "Some(", "1", ")")
      ++ " in 1",
    ),
    without_errors(
      "list patterns at many levels, their type unknown",
      "fun r -> case r | "
      ++ nested(~depth=30, "[", "1", "]")
      ++ " => 1 | _ => 2 end",
    ),
    /* Marked at both, as where neither is lifted. */
    with_errors(
      2,
      "a variable bound twice, once lifted",
      "let f : (Int, (x = Int)) -> Int = fun (x, x) -> x in f",
    ),
    /* 2254/F216. A recursive type that unfolds to another. */
    evaluates_to(
      "a projection through a recursive type function",
      "[]",
      "type R(a) = (hd = a, tl = [R(a)]) in type D = R([D]) in let r : D = (hd = [], tl = []) in r.hd",
    ),
    one_error(
      "a wrong argument, through a recursive type function",
      "type S(a) = a -> S(a) in type D = S([D]) in fun (g : D) -> g(true)",
    ),
    /* 2254/F217. */
    evaluates_to(
      "a partly applied curried type that is recursive",
      "1",
      "type F = abs a -> abs b -> + End(b) + More(a, F(a)(b)) in type T = F(T(Int)) in let x : T(Bool) = End(true) in case x | End(b) => if b then 1 else 2 | More(_, _) => 3 end",
    ),
    /* 2254/F222. The type of an entry, and an extension, of a recursive
       tuple. */
    evaluates_to("an entry's type", "1", tree ++ "(1 : T..a)"),
    with_errors(1, "not of an entry's type", tree ++ "(true : T..a)"),
    evaluates_to(
      "an entry's type that is recursive",
      "1",
      tree
      ++ "let x : T..b = [(a = 1, b = [])] in case x | [t] => t.a | _ => 0 end",
    ),
    evaluates_to(
      "an entry's type, of a recursive type function",
      "1",
      "type F(x) = (a = x, b = [F([x])]) in (1 : F(Int)..a)",
    ),
    evaluates_to(
      "an extension of the type",
      "3",
      tree ++ "let x : T ... (c = Int) = (a = 1, b = [], c = 3) in x.c",
    ),
    /* A projection from a type in its own definition has no end. */
    without_errors(
      "an entry's type inside itself",
      "type T = (a = (T..a, T..a)) in type S = (a = (S..a, S..a)) in let x : T..a = ? in let y : S..a = x in 1",
    ),
    /* 2254/F215. A type function applied to itself has no normal form. Where it
       is written it is marked, and nothing normalizes it. */
    with_errors(
      5,
      "an ill-kinded type in a projection",
      "let x : (l = " ++ omega ++ ")..l = ? in x",
    ),
    with_errors(
      5,
      "an ill-kinded type in an extension",
      "let x : (l = " ++ omega ++ ") ... (m = Int) = ? in x",
    ),
    with_errors(
      5,
      "an ill-kinded type in a signature",
      "let x : { let l : " ++ omega ++ " } = ? in x",
    ),
    with_errors(
      5,
      "an ill-kinded type in a recursive type",
      "let x : Option((rec T -> (l = (" ++ omega ++ ", T)))..l) = ? in x",
    ),
    with_errors(
      6,
      "an ill-kinded type held by another",
      "let x : (abs z -> " ++ omega ++ ")(Int, Int) = ? in x",
    ),
    with_errors(
      1,
      "one wrong number of arguments, in a projection",
      "let x : (l = Option(Int, Int), m = Int)..l = Some(1) in case x | Some(n) => n | None => 0 end",
    ),
    /* Many labels, but an end to them. */
    one_error(
      "a reference to a recursive value needs an explicit wrapper",
      finite_chain(~depth=40)
      ++ "fun (v : R40) -> let w : (a = R40) = v in w.a",
    ),
    evaluates_to(
      "a value lifted into each of a chain of recursive types",
      "1",
      finite_chain(~depth=20)
      ++ "let w : R20 = 1 in w"
      ++ String.concat(List.init(20, ~f=_ => ".x")),
    ),
    evaluates_to(
      "and where its type is not known",
      "1",
      finite_chain(~depth=20)
      ++ "let u : ? = "
      ++ nested(~depth=20, "(x=", "1", ")")
      ++ " in let w : R20 = u in w"
      ++ String.concat(List.init(20, ~f=_ => ".x")),
    ),
    /* It calls itself, in an argument that K does not need. */
    evaluates_to(
      "a value lifted into one recursive type function twenty times over",
      "1",
      "type K(a, b) = a in type F(a) = (x = K(a, F(a))) in let w : "
      ++ nested(~depth=20, "F(", "Int", ")")
      ++ " = 1 in w"
      ++ String.concat(List.init(20, ~f=_ => ".x")),
    ),
    /* No number of labels lifts a value into these. */
    one_error(
      "nothing but labels, by two types in turn",
      "type R(a) = (x = rec S -> (y = R([a]))) in let r : R(Int) = 1 in r",
    ),
    one_error(
      "nothing but labels, around a value of the type",
      "type R(a) = (x = R([a])) in fun (v : R(Int)) -> let w : (a = R(Int)) = v in w",
    ),
    one_error("nothing but labels", "type R = (x = R) in let r : R = 1 in r"),
    one_error(
      "nothing but labels, at growing arguments",
      "type R(a) = (x = R([a])) in let r : R(Int) = 1 in r",
    ),
    one_error(
      "nothing but labels, at arguments that double",
      "type R(a) = (x = R((a, a))) in let r : R(Int) = 1 in r",
    ),
    one_error(
      "nothing but labels, for a pattern",
      "type R = (x = R) in let f : R -> Int = fun 1 -> 2 in f",
    ),
    ...list_patterns,
  ],
);
