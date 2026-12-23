open Alcotest;
open Haz3lcore;
open Language;

/* What an item's check read of its ctx (Ctx.reads) is what it depends on:
   an edit re-checks an item when an answer changed, and nothing it did not
   read can change its result. */

let settings = CoreSettings.on;

/* === each edit of a program gives what checking it from nothing gives === */

let edited = (~keep_id=true, ~at=`First, needle, repl, seg) =>
  switch (CorpusUtil.edit_token(~at, ~keep_id, ~needle, ~repl, seg)) {
  | (seg, true) => seg
  | (_, false) => fail("no token " ++ needle)
  };

/* the aliases a program's elaboration names: none, as elaboration writes its
   types out. A name bound nowhere has no site */
let named_aliases = (t: DefStatics.t): list(string) =>
  Option.value_map(t.program_elab, ~default=[], ~f=elab =>
    EmbeddedTypes.unresolved(elab)
    |> List.filter(~f=x => Option.is_some(TyVar.site(x)))
    |> List.map(~f=x => "the elaboration names " ++ TyVar.written(x))
  );

/* [term]: from the program's, for syntax that has no concrete form */
let same_as_fresh =
    (
      ~at=?,
      ~keep_id=?,
      ~term=Fn.id,
      ~analyzed=?,
      src,
      needle,
      repl,
      errors,
      (),
    ) => {
  let calc = (~prev=?, seg) =>
    DefStatics.calc(~settings, ~prev?, term(MakeTerm.Incr.term_of(seg)));
  let seg = CorpusUtil.seg_of(src);
  let before = calc(seg);
  let after = calc(~prev=before, edited(~at?, ~keep_id?, needle, repl, seg));
  Option.iter(analyzed, ~f=n =>
    check(int, "items checked", n, DefStatics.last_analyzed^)
  );
  let (was, is) = errors;
  let count = t => List.length(DefStatics.all_error_ids(t));
  check(int, "errors before", was, count(before));
  check(int, "errors after", is, count(after));
  check(
    list(string),
    "as from nothing",
    [],
    DefStaticsCheck.delta_diffs(~settings, ~prev=before, after)
    @ DefStaticsCheck.divergences(~settings, after)
    @ named_aliases(after),
  );
};

/* derivations have no concrete form here: quoted_p stands for one that
   quotes p, quoted_hole for one that quotes nothing yet. Made once: a quote
   with new ids at each parse would be an edit of its item */
let (quotes_p, quotes_hole) = (
  Drv.Exp.fresh(Quote("p")),
  Drv.Exp.fresh(ExpHole),
);
let quoting = (term: Exp.t): Exp.t =>
  Exp.map_term(
    ~f_exp=
      (cont, e: Exp.t) =>
        switch (e.term) {
        | Var("quoted_p") => {
            ...e,
            term: DrvQuote(Exp(quotes_p), Exp),
          }
        | Var("quoted_hole") => {
            ...e,
            term: DrvQuote(Exp(quotes_hole), Exp),
          }
        | _ => cont(e)
        },
    term,
  );

let edit_case = (name, test) => test_case(name, `Quick, test);
/* a name deleted and written again: another place declares it */
let retyped = (~at=?, ~analyzed, src, name) =>
  same_as_fresh(~at?, ~keep_id=false, ~analyzed, src, name, name, (0, 0));
let edits = [
  /* the words of what is no type */
  edit_case(
    "an unknown operator in an alias",
    same_as_fresh(
      ~analyzed=3,
      "type T = @@ in let x : T = ? in x",
      "@@",
      "@@@",
      (1, 1),
    ),
  ),
  edit_case(
    "an unknown operator in a proof type",
    same_as_fresh(
      ~analyzed=3,
      "type P = proof_of 1 @@ 2 end in let x : P = ? in x",
      "@@",
      "@@@",
      (1, 1),
    ),
  ),
  edit_case(
    "how a number in a proof type is written",
    same_as_fresh(
      ~analyzed=3,
      "type P = proof_of 1.0 == 1. end in let x : P = ? in x",
      "1.0",
      "1.00",
      (0, 0),
    ),
  ),
  /* where what a type declares is */
  edit_case(
    "a type member written again",
    retyped(
      ~at=`First,
      ~analyzed=4,
      "module M = { type T = Int } in let x : M.T = 1 in x",
      "T",
    ),
  ),
  edit_case(
    "a module in a module written again",
    retyped(
      ~at=`First,
      ~analyzed=4,
      "module M = { module N = { type T = Int } } in let x : M.N.T = 1 in x",
      "N",
    ),
  ),
  edit_case(
    "a type member of a sealed module written again",
    retyped(
      ~at=`First,
      ~analyzed=3,
      "module M : { type T = Int; let y : T } = { type T = Int; let y = 1 } in let x : M.T = 1 in x",
      "T",
    ),
  ),
  edit_case(
    "a label written again",
    retyped(
      ~at=`First,
      ~analyzed=3,
      "type R = (a=Int, b=Bool) in let x : R.a = 1 in x",
      "a",
    ),
  ),
  edit_case(
    "a constructor in a module written again",
    retyped(
      ~at=`First,
      ~analyzed=4,
      "module M = { type T = + A + B } in let x : M.T = A in x",
      "A",
    ),
  ),
  /* it declares the same, but another place does: who uses it by name */
  edit_case(
    "a value written again",
    retyped(~at=`First, ~analyzed=2, "let x = 1 in let y = 2 in x", "x"),
  ),
  /* a type two modules away */
  edit_case(
    "the alias inside a module's type member",
    same_as_fresh(
      "type A = Int in module M = { type T = A } in let x : M.T = 1 in x",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "an alias of the member",
    same_as_fresh(
      "type A = Int in module M = { type T = A } in type B = M.T in let x : B = 1 in x",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "an alias of the module",
    same_as_fresh(
      "type A = Int in module M = { type T = A } in module N = M in let x : N.T = 1 in x",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "the labels a member's type gives a tuple",
    same_as_fresh(
      "type A = (a = Int) in module M = { type U = A } in let x : M.U = 1 in x",
      "a",
      "b",
      (0, 0),
    ),
  ),
  edit_case(
    "the mode a member's type gives operators",
    same_as_fresh(
      "type A = Int in module M = { type T = A } in use M.T in 1 + 2",
      "Int",
      "Float",
      (0, 0),
    ),
  ),
  edit_case(
    "a module in a module",
    same_as_fresh(
      "type T = Int in module M = { module N = { type X = T } } in let x : M.N.X = 1 in let y = x + 1 in y",
      "Int",
      "Bool",
      (0, 2),
    ),
  ),
  /* a value whose type names a module its user does not */
  edit_case(
    "a value of a module's type",
    same_as_fresh(
      "module M = { type T = Int } in let x : M.T = 1 in let y = x + 1 in y",
      "Int",
      "String",
      (0, 2),
    ),
  ),
  edit_case(
    "a value of a shadowed module's type",
    same_as_fresh(
      "module M = { type T = Int } in let x : M.T = 1 in module M = { let z = 0 } in let y = x + 1 in y",
      "Int",
      "String",
      (0, 2),
    ),
  ),
  /* what a signature expects of a member */
  edit_case(
    "a type the signature gives a member's type",
    same_as_fresh(
      "type A = Int in module M : { type T = A } = { type T = Int } in M",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "a type the signature gives a member",
    same_as_fresh(
      "type A = (Int, ?) in module M : { let x : A } = { let x = (1, 2) } in M",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "labels the signature gives a member",
    same_as_fresh(
      "type A = (a = Int, b = ?) in module M : { let x : A } = { let x = (1, \"hi\") } in M",
      "a",
      "c",
      (0, 0),
    ),
  ),
  /* look-ups no free variable tells of */
  edit_case(
    "a variable in a proof type",
    same_as_fresh(
      "let x = 1 in type P = proof_of x == 1 end in 0",
      "1",
      "true",
      (0, 1),
    ),
  ),
  edit_case(
    "a variable in an annotation's proof type",
    same_as_fresh(
      "let x = 1 in let f : proof_of x == 1 end -> Int = fun p -> 0 in f",
      "1",
      "true",
      (0, 1),
    ),
  ),
  edit_case(
    "a variable in a proof object",
    same_as_fresh(
      "let x = 1 in let p = proof_object x + 1 == 2 end in p",
      "1",
      "true",
      (0, 1),
    ),
  ),
  edit_case(
    "a variable in a derivation's quote",
    same_as_fresh(
      ~term=quoting,
      "let p = 1 in quoted_p",
      "1",
      "quoted_hole",
      (1, 0),
    ),
  ),
  /* the root and a signature's odd names */
  edit_case(
    "a module literal in parentheses",
    same_as_fresh("({ let x = 1 })", "1", "true", (0, 0)),
  ),
  edit_case(
    "a type member with a base type's name",
    same_as_fresh(
      "module M : { type Int = String } = { type Int = String } in M",
      "String",
      "Bool",
      (3, 3),
    ),
  ),
  /* type functions, recursive families and their modules */
  edit_case(
    "a parameter that starts to matter",
    same_as_fresh(
      ~at=`First,
      "type F(a) = Int in type L(a) = + Z + C(F(a), L(a)) in let x : L(Int) = C(1, Z) in let y : L(Bool) = x in y",
      "Int",
      "a",
      (0, 1),
    ),
  ),
  edit_case(
    "a parameter that starts to matter, in a module",
    same_as_fresh(
      ~at=`First,
      "module M = { type F(a) = Int; module N = { type L(a) = + Z + C(F(a), L(a)) } } in let x : M.N.L(Int) = C(1, Z) in let y : M.N.L(Bool) = x in y",
      "Int",
      "a",
      (0, 1),
    ),
  ),
  edit_case(
    "a value two modules away, at a parameter that does not matter",
    same_as_fresh(
      ~at=`First,
      "module A = { type T = Int; let start = 7 } in module P = { module Inner = A; type Box(a, b) = + E + K(a, Box(a, b)) } in let b : P.Box(A.T, Int) = K(P.Inner.start, E) in let c : P.Box(P.Inner.T, Bool) = b in c",
      "7",
      "true",
      (0, 1),
    ),
  ),
  edit_case(
    "the type a member applies a family to",
    same_as_fresh(
      ~at=`First,
      "module M = { type T = Int; type Box(a, b) = + E + K(a, Box(a, b)); let start = 1 } in let b : M.Box(M.T, Int) = K(M.start, E) in b",
      "Int",
      "String",
      (0, 1),
    ),
  ),
  edit_case(
    "a family's module renamed",
    same_as_fresh(
      ~at=`First,
      "module M = { type T = Int; type Box(a, b) = (a, b) } in let b : M.Box(M.T, Int) = (1, 2) in b",
      "M",
      "N",
      (0, 2),
    ),
  ),
  edit_case(
    "the kind of a name for a family",
    same_as_fresh(
      ~at=`Last,
      "type F(a) = a in type I = Int in type G = F in let x : G(Int) = 1 in x",
      "F",
      "I",
      (0, 1),
    ),
  ),
  edit_case(
    "a member's type declared again below it",
    same_as_fresh(
      ~at=`First,
      "module M = { type T = Int; let x : T = 1; type U = Bool } in let z : M.T = M.x in z",
      "U",
      "T",
      (0, 1),
    ),
  ),
  edit_case(
    "an older constructor of the name",
    same_as_fresh(
      ~at=`First,
      "type A = + K(Int) in type B = + K(Bool) in let x : A = K(1) in x",
      "K",
      "J",
      (0, 2),
    ),
  ),
  edit_case(
    "a constructor bound where a pattern found none",
    same_as_fresh(
      ~at=`First,
      "type A = + J(Int) in let f = fun x -> case x | K(z) => z | _ => 0 end in f",
      "J",
      "K",
      (1, 0),
    ),
  ),
  edit_case(
    "a signature's sum for a member that leaves it open",
    same_as_fresh(
      ~at=`First,
      "module M : { type B = + E + K(B); let x : B } = { type B = Int; let x = E } in M",
      "Int",
      "String",
      /* The definition of `B`, and `E`, which is in no type that the module
         defines: that `x` is a `B` says nothing once `B` is defined otherwise. */
      (2, 2),
    ),
  ),
  /* hidden types, and names that stand for a module */
  edit_case(
    "the module a name stands for",
    same_as_fresh(
      ~at=`Last,
      "type S = { type T; let x : T } in module A : S = { type T = Int; let x = 1 } in module O : S = { type T = Int; let x = 2 } in module C = A in module B = C in let y : A.T = B.x in y",
      "C",
      "O",
      (0, 1),
    ),
  ),
  edit_case(
    "the module a part of a tuple is",
    same_as_fresh(
      ~at=`Last,
      "type S = { type T; let x : T } in module A : S = { type T = Int; let x = 1 } in module O : S = { type T = Int; let x = 2 } in module C = A in let ((b, j), k) = ((C, 2), 1) in let y : A.T = b.x in (y, j, k)",
      "C",
      "O",
      (0, 1),
    ),
  ),
  edit_case(
    "the module a part of a tuple is, in a case",
    same_as_fresh(
      ~at=`Last,
      "type S = { type T; let x : T } in module A : S = { type T = Int; let x = 1 } in module O : S = { type T = Int; let x = 2 } in module C = A in let y : A.T = case (C, 1) | (b, 0) => A.x | (b, _) => b.x end in y",
      "C",
      "O",
      (0, 1),
    ),
  ),
  edit_case(
    "a type that a signature shows, hidden",
    same_as_fresh(
      ~at=`Last,
      "type Shown = { type T = Int; let x : T } in type Hidden = { type T; let x : T } in module A : Shown = { type T = Int; let x = 1 } in let y : Int = A.x in y",
      "Shown",
      "Hidden",
      (0, 1),
    ),
  ),
  edit_case(
    "a type that a signature hides, shown",
    same_as_fresh(
      ~at=`Last,
      "type Shown = { type T = Int; let x : T } in type Hidden = { type T; let x : T } in module A : Hidden = { type T = Int; let x = 1 } in let y : Int = A.x in y",
      "Hidden",
      "Shown",
      (1, 0),
    ),
  ),
  edit_case(
    "a hidden type's definition, for the members of that type",
    same_as_fresh(
      "module A : { type T; let x : T } = { type T = Int; let x = 1 } in A.x",
      "Int",
      "Bool",
      (0, 1),
    ),
  ),
  edit_case(
    "a hidden type's definition declared again below a member of it",
    same_as_fresh(
      "module A : { type T; let x : T } = { type U = Bool; let x = 1; type T = Int } in A.x",
      "U",
      "T",
      (0, 0),
    ),
  ),
  /* `x` is Int by its own annotation, and T by the signature: which T, only
     the signature asks */
  edit_case(
    "a hidden type's definition declared again above an annotated member",
    same_as_fresh(
      ~at=`Last,
      "module M : { type T; let x : T } = { type T = Int; type U = Int; let x : Int = 1 } in M.x",
      "U",
      "T",
      (0, 0),
    ),
  ),
  edit_case(
    "a hidden type's definition declared again above a module in the module",
    same_as_fresh(
      ~at=`Last,
      "module M : { type T; module N : { let x : T } } = { type T = Bool; type U = Int; module N = { let x = 1 } } in M.N.x",
      "U",
      "T",
      (1, 0),
    ),
  ),
  edit_case(
    "a signature that its module does not fit",
    same_as_fresh(
      ~at=`Last,
      "type A = { type T; let x : T } in type F = { type T(a); let x : T } in module M : F = { type T(a) = Int; let x = 1 } in M.x",
      "F",
      "A",
      (1, 2),
    ),
  ),
  edit_case(
    "a hidden type without the argument it takes",
    same_as_fresh(
      "fun (m : { type T(a); let x : T(Int) }) -> (m.x : m.T)",
      "Int",
      "Bool",
      (1, 1),
    ),
  ),
  /* `fun` at a `poly` type is a type function: the `x` in it is its own */
  edit_case(
    "a binding above a recursive definition at a polymorphic type",
    same_as_fresh(
      ~at=`First,
      "let x = 1 in let x : poly a -> a -> a = fun z -> x(z) in x",
      "1",
      "2",
      (2, 2),
    ),
  ),
  /* a type that nothing names but what shows it: the item that does is checked
     again when its name comes to mean another type */
  edit_case(
    "a type only a message names, shadowed",
    same_as_fresh(
      ~at=`First,
      ~analyzed=2,
      "type T = (Int, Int) in let x : T = (1, 2) in type U = Bool in let y = x + 1 in y",
      "U",
      "T",
      (1, 1),
    ),
  ),
  edit_case(
    "a type only a result names, renamed",
    same_as_fresh(
      ~at=`First,
      "type T = Int in type U = T in let f = fun (x : ?) -> (x : U) in let y = f(1) in y",
      "U",
      "V",
      (0, 1),
    ),
  ),
  edit_case(
    "the name of a type written out, shadowed",
    same_as_fresh(
      ~at=`First,
      "type Tag(a) = Int in let x : Tag(Bool) = 1 in type U(a) = Bool in let y = x in (y, y)",
      "U",
      "Tag",
      (0, 0),
    ),
  ),
  edit_case(
    "another name of a shadowed type, shadowed",
    same_as_fresh(
      ~at=`Last,
      "type T = + A + B in type U = T in let x : T = A in type T = Bool in type V = Bool in let y = x in (y, y)",
      "V",
      "U",
      (0, 0),
    ),
  ),
  edit_case(
    "a type with no name to read gets one",
    same_as_fresh(
      ~at=`First,
      "type T = + A + B in type U = Bool in let x : T = A in type T = Bool in let y = x in (y, y)",
      "Bool",
      "T",
      (0, 0),
    ),
  ),
  edit_case(
    "the module of a hidden type, shadowed",
    same_as_fresh(
      ~at=`Last,
      "module A : { type T; let x : T } = { type T = Int; let x = 1 } in let y = A.x in module B = { let z = 0 } in let w = y in (w, w)",
      "B",
      "A",
      (0, 0),
    ),
  ),
  edit_case(
    "the module of a member's type, shadowed inside a module",
    same_as_fresh(
      ~at=`Last,
      "module A = { type T = + K; let x : T = K } in let y = A.x in module P = { module B = { let z = 0 }; let w = y; let v = (w, w) } in P.v",
      "B",
      "A",
      (0, 0),
    ),
  ),
  /* the answer "nothing" */
  edit_case(
    "a name bound where there was none",
    same_as_fresh("let y = 1 in let z = x in z", "y", "x", (1, 0)),
  ),
  edit_case(
    "a constructor bound where there was none",
    same_as_fresh("type T = +A in let z = B in z", "A", "B", (1, 0)),
  ),
];

/* === and no more is checked again than has to be === */

let counts = [
  edit_case(
    "a new use of an old name leaves the others alone",
    same_as_fresh(
      ~analyzed=1,
      "type A = Int in type B = Bool in let x : A = 1 in let y : B = true in 0",
      ~at=`Last,
      "0",
      "x",
      (0, 0),
    ),
  ),
  /* a label that statics gives a type is nobody's: the type is the same one
     when it is made again */
  edit_case(
    "a value in a tuple that is extended leaves the tuple's users alone",
    same_as_fresh(
      ~analyzed=1,
      "let a = (x=1) ... (y=2) in let b = a.y in b",
      "2",
      "3",
      (0, 0),
    ),
  ),
  edit_case(
    "a value among a tuple's labels and values leaves their users alone",
    same_as_fresh(
      ~analyzed=1,
      "let a = to_lvs((x=1, y=2)) in let b = a in b",
      "2",
      "3",
      (0, 0),
    ),
  ),
  edit_case(
    "another name for a type leaves the users of one it extends alone",
    same_as_fresh(
      ~analyzed=1,
      "let n = 1 in type T = (x=Int) ... (y=Int) in let a : T = (x=1, y=n) in a",
      "1",
      "2",
      (0, 0),
    ),
  ),
  edit_case(
    "a type's users, and theirs, but nobody else",
    same_as_fresh(
      ~analyzed=3,
      "type A = Int in let x : A = 1 in let y = 2 in let z = x in 0",
      "Int",
      "Bool",
      (0, 1),
    ),
  ),
];

/* What hiding is for: another definition of a hidden type, and only the module
   it is in is checked again, of its members the ones that mention the type.
   [checked] items are, the module and the members of modules counted; every
   top-level item but [item] is as it was. */
let only_inside = (~item=0, src, needle, repl, ~checked, ()) => {
  let calc = (~prev=?, seg) =>
    DefStatics.calc(~settings, ~prev?, MakeTerm.Incr.term_of(seg));
  let seg = CorpusUtil.seg_of(src);
  let before = calc(seg);
  check(
    int,
    "errors before",
    0,
    List.length(DefStatics.all_error_ids(before)),
  );
  let after = calc(~prev=before, edited(~at=`Last, needle, repl, seg));
  check(int, "items checked", checked, DefStatics.last_analyzed^);
  let changed =
    List.zip_exn(before.items, after.items)
    |> List.filter_mapi(~f=(i, (a: DefStatics.item, b: DefStatics.item)) =>
         phys_equal(a.d_map, b.d_map) ? None : Some(i)
       );
  check(list(int), "top-level items checked", [item], changed);
};
let counter = "module A : { type T; let start : T; let next : T -> T; let n : Int } = { type T = Int; let start : T = ?; let next = fun (z : T) -> z; let n = 1 } in ";
let inside = [
  edit_case(
    "a hidden type's definition: uses of the type and of values",
    only_inside(
      ~checked=4,
      counter
      ++ "let y : A.T = A.next(A.start) in type U = A.T in let z : U = y in z",
      "Int",
      "Bool",
    ),
  ),
  edit_case(
    "a hidden type's definition: another name for the module",
    only_inside(
      ~checked=4,
      counter
      ++ "module B = A in let y : A.T = B.start in module C : { type T = B.T } = { type T = A.T } in let z : C.T = y in z",
      "Int",
      "Bool",
    ),
  ),
  edit_case(
    "a hidden type's definition: a function on modules",
    only_inside(
      ~checked=4,
      counter
      ++ "let f = fun (m : { type T; let start : T }) -> m.start in let y = f(A : { type T; let start : T }) in let g = fun (z : A.T) -> z in (y, g(A.start))",
      "Int",
      "Bool",
    ),
  ),
  edit_case(
    "a hidden type's definition: with a parameter",
    only_inside(
      ~checked=3,
      "module A : { type F(a); let x : F(Int); let n : Int } = { type F(a) = (a, Bool); let x : F(Int) = ?; let n = 1 } in let y : A.F(Int) = A.x in y",
      "Bool",
      "String",
    ),
  ),
  /* a name for the module inside another, a recursive family that takes the
     hidden type, and a use that needs both */
  edit_case(
    "a hidden type's definition: a recursive family of a module",
    only_inside(
      ~checked=3,
      "module A : { type T; let start : T } = { type T = String; let start : T = ? } in module P = { module Inner = A; type Box(a, b) = + E + K(a, Box(a, b)) } in let b : P.Box(A.T, Int) = K(P.Inner.start, E) in (b : P.Box(P.Inner.T, Bool))",
      "String",
      "Float",
    ),
  ),
  edit_case(
    "a hidden type's definition: in a module of a module",
    only_inside(
      ~checked=4,
      "module P = { module A : { type T; let x : T } = { type T = Bool; let x : T = ? }; let y : A.T = A.x; type F(a) = (a, A.T) } in let z : P.F(P.A.T) = (P.y, P.A.x) in z",
      "Bool",
      "String",
    ),
  ),
];

/* === a definition is checked as if its probe had never been === */

/* a proof type that mentions the definition it is in: the recursion probe
   reads it at an unknown type */
let probes = () => {
  let errors = src => {
    let (map, _) =
      Statics.mk_unmemoized(
        settings,
        DefStatics.ctx0,
        EditSession.parse(src),
      );
    List.length(Statics.Map.error_ids(map));
  };
  let with_ = extra =>
    "let m = fun (x : Int) -> "
    ++ extra
    ++ "type P = proof_of m == 2 end in x in m";
  check(
    bool,
    "a function compared with a number",
    true,
    errors(with_("")) > 0,
  );
  check(
    int,
    "with and without a use of it beside",
    errors(with_("let _ = m in ")),
    errors(with_("")),
  );
};

/* === what an item did not read changes nothing === */

/* [f] with every item it computes computed again among poisoned entries;
   how many there were, and how the results differ */
let poisoning = (f: unit => unit): (int, list(string)) => {
  let n = ref(0);
  let out = ref([]);
  DefStatics.check_reads :=
    Some(
      (it, again) => {
        incr(n);
        let note = s => out := [Id.str8(it.d_id) ++ ": " ++ s, ...out^];
        if (!Ctx.repeatable(it.d_reads)) {
          note("read a whole ctx");
        };
        let own = DefStaticsCheck.ids_in(it.d_node);
        let mine = ids =>
          List.filter(~f=Stdlib.Hashtbl.mem(own), ids)
          |> List.sort(~compare=Id.compare);
        if (!List.equal(Ctx.entry_equal, it.d_exports, again.d_exports)) {
          note("other exports");
        };
        if (!
              List.equal(
                Id.equal,
                mine(it.d_error_ids),
                mine(again.d_error_ids),
              )) {
          note("other errors");
        };
        Id.Map.iteri(it.d_map, ~f=(~key as id, ~data as a) =>
          if (Stdlib.Hashtbl.mem(own, id)) {
            switch (Id.Map.find(again.d_map, id)) {
            | None => note("no info " ++ Id.str8(id))
            | Some(b) =>
              let at = d => note(d ++ " at " ++ Cls.show(Info.cls_of(a)));
              Option.iter(
                Ctx.untraced(() =>
                  DefStaticsCheck.differ(
                    ~exact=true,
                    ~own=Stdlib.Hashtbl.mem(own),
                    ~a_map=it.d_map,
                    a,
                    ~b_map=again.d_map,
                    b,
                  )
                ),
                ~f=at,
              );
              Option.iter(
                Ctx.untraced(() => DefStaticsCheck.shown_differs(b, a)),
                ~f=at,
              );
            };
          }
        );
      },
    );
  Exn.protect(~f, ~finally=() => DefStatics.check_reads := None);
  (n^, List.rev(out^));
};
let unread_is_unused = (~min, name, f) => {
  let (n, diffs) = poisoning(f);
  check(list(string), name, [], List.take(diffs, 8));
  check(bool, name ++ ": some items", true, n >= min);
};

let cold = (term): unit => ignore(DefStatics.calc(~settings, term));
let poisoned_corpus = (part, ()) =>
  List.iteri(CorpusUtil.slide_corpus(), ~f=(i, (path, src)) =>
    if (i mod 4 == part) {
      Option.iter(CorpusUtil.parse(src), ~f=seg =>
        unread_is_unused(~min=1, path, () =>
          cold(MakeTerm.Incr.term_of(seg))
        )
      );
    }
  );
let poisoned_mega = () =>
  unread_is_unused(~min=100, "mega-1k", () =>
    cold(MakeTerm.Incr.term_of(CorpusUtil.mega_seg("mega-1k.hz")))
  );

/* the check itself: a read that goes unrecorded is found */
let poison_is_found = () => {
  let read = ref(true);
  let ctx =
    Typ.bind_var(
      DefStatics.ctx0,
      ~name="x",
      ~id=Id.mk(),
      ~typ=Typ.temp(Atom(Int)),
      (),
    )
    |> fst;
  let ask = ctx => {
    let look = () => Ctx.lookup_var(ctx, "x");
    let look = read^ ? look() : Ctx.untraced(look);
    Option.map(look, ~f=(v: Ctx.var_entry) => Typ.show(v.typ));
  };
  let unchanged = () => {
    let (was, reads) = Ctx.recording(ctx, () => ask(ctx));
    let poisoned = Ctx.poisoned(ctx, reads, ~decoys=["x"]);
    Option.equal(String.equal, was, ask(poisoned));
  };
  check(bool, "recorded: the same", true, unchanged());
  read := false;
  check(bool, "unrecorded: another", false, unchanged());
};

/* an answer is the same only while all it tells is */
let entries_differ = () => {
  let entry: Ctx.tvar_entry = {
    name: TyVar.of_written("T"),
    in_term: TyVar.of_written("T"),
    id: Id.mk(),
    kind: Abstract,
    typ_kind: Type,
  };
  let ctx = entry => Ctx.of_entries([TVarEntry(entry)]);
  let base = ctx(entry);
  let (_, reads) =
    Ctx.recording(base, () => Ctx.newest_type_written(base, "T"));
  let same = entry => Ctx.same_answers(ctx(entry), reads);
  check(bool, "the same", true, same(entry));
  List.iter(
    [
      (
        "its name in terms",
        {
          ...entry,
          in_term: TyVar.of_written("U"),
        },
      ),
      (
        "its definition",
        {
          ...entry,
          kind: Singleton(Typ.temp(Atom(Int))),
        },
      ),
      (
        "its kind",
        {
          ...entry,
          typ_kind: Arrow([Type], Type),
        },
      ),
      (
        "its binder",
        {
          ...entry,
          id: Id.mk(),
        },
      ),
    ],
    ~f=((what, entry)) =>
    check(bool, what, false, same(entry))
  );
  let entry: Ctx.var_entry = {
    name: TyVar.of_written("B"),
    id: Id.mk(),
    typ: Typ.temp(Atom(Int)),
    custom_statics: None,
    stands_for: Some(Typ.temp(Var(TyVar.of_written("A")))),
  };
  let ctx = entry => Ctx.of_entries([VarEntry(entry)]);
  let base = ctx(entry);
  let (_, reads) = Ctx.recording(base, () => Ctx.lookup_var(base, "B"));
  let same = entry => Ctx.same_answers(ctx(entry), reads);
  check(bool, "the same", true, same(entry));
  List.iter(
    [
      (
        "its type",
        {
          ...entry,
          typ: Typ.temp(Atom(Bool)),
        },
      ),
      (
        "the module it stands for",
        {
          ...entry,
          stands_for: Some(Typ.temp(Var(TyVar.of_written("O")))),
        },
      ),
      (
        "that it stands for one",
        {
          ...entry,
          stands_for: None,
        },
      ),
      (
        "its binder",
        {
          ...entry,
          id: Id.mk(),
        },
      ),
    ],
    ~f=((what, entry)) =>
    check(bool, what, false, same(entry))
  );
};

/* a read of a whole ctx is one of every entry, and of there being no other:
   also where nothing is in scope but the builtins, as for a program's first
   item */
let whole_reads = () => {
  let (ctx, _) =
    Typ.bind_var(
      DefStatics.ctx0,
      ~name="x",
      ~id=Id.mk(),
      ~typ=Typ.temp(Atom(Int)),
      (),
    );
  List.iter(
    [("the builtins", DefStatics.ctx0), ("a ctx with a binding", ctx)],
    ~f=((what, ctx)) => {
      let (above, _) =
        Typ.bind_var(
          ctx,
          ~name="y",
          ~id=Id.mk(),
          ~typ=Typ.temp(Atom(Int)),
          (),
        );
      let read = f => Ctx.recording(ctx, () => ignore(f(ctx))) |> snd;
      let one = read(ctx => Ctx.lookup_var(ctx, "x"));
      check(
        bool,
        what ++ ", a name read",
        true,
        Ctx.same_answers(above, one),
      );
      check(
        bool,
        what ++ ", another's entry is no answer",
        false,
        Ctx.answered_by(one, Ctx.added(above, ctx)),
      );
      List.iter(
        [
          ("every entry", ctx => List.length(Ctx.entries(ctx))),
          (
            "every one not shadowed",
            ctx => List.length(Ctx.entries(Ctx.filter_shadowed(ctx))),
          ),
        ],
        ~f=((how, f)) => {
          let all = read(f);
          let what = what ++ ", " ++ how ++ " read";
          check(bool, what, false, Ctx.same_answers(above, all));
          check(
            bool,
            what ++ ": any entry can be an answer",
            true,
            Ctx.answered_by(all, Ctx.added(above, ctx)),
          );
        },
      );
    },
  );
};

/* === random sessions of edits === */

exception Differs(string);

let session = (~edits, ~poison, seed): unit => {
  let r = Random.State.make([|seed|]);
  let compare_to_fresh = (~prev=?, was, p: EditSession.program) => {
    let differs = why =>
      raise(
        Differs(
          Printf.sprintf(
            "seed %d\n  before: %s\n  after:  %s\n  %s",
            seed,
            was,
            EditSession.show(p),
            why,
          ),
        ),
      );
    switch (
      {
        let t = DefStatics.calc(~settings, ~prev?, EditSession.term(p));
        (
          t,
          DefStaticsCheck.delta_diffs(~settings, ~prev?, t)
          @ DefStaticsCheck.divergences(~settings, ~cold=false, t)
          @ named_aliases(t),
        );
      }
    ) {
    | (t, []) => t
    | (_, diffs) =>
      differs(String.concat(~sep="\n  ", List.take(diffs, 6)))
    | exception Stack_overflow => differs("a check without an end")
    };
  };
  let run = () => {
    let p = EditSession.program(r);
    let t = compare_to_fresh("", p);
    ignore(
      List.fold_left(
        List.init(edits, ~f=Fn.id),
        ~init=(p, t),
        ~f=((p, prev), _) => {
          let p' = EditSession.edit(r, p);
          (p', compare_to_fresh(~prev, EditSession.show(p), p'));
        },
      ),
    );
  };
  if (poison) {
    let (_, diffs) = poisoning(run);
    if (!List.is_empty(diffs)) {
      raise(
        Differs(
          Printf.sprintf(
            "seed %d, poisoned\n  %s",
            seed,
            String.concat(~sep="\n  ", List.take(diffs, 8)),
          ),
        ),
      );
    };
  } else {
    run();
  };
};

/* EDIT_SESSIONS=from-to runs those seeds instead, reporting every failure */
let sessions = (~poison, from, upto, ()) => {
  let (from, upto) =
    switch (
      Option.map(
        Stdlib.Sys.getenv_opt("EDIT_SESSIONS"),
        ~f=String.split(~on='-'),
      )
    ) {
    | Some([a, b]) => (Int.of_string(a), Int.of_string(b))
    | Some(_)
    | None => (from, upto)
    };
  let failed =
    List.range(from, upto, ~stop=`inclusive)
    |> List.filter_map(~f=seed =>
         switch (session(~edits=10, ~poison, seed)) {
         | () => None
         | exception (Differs(s)) => Some(s)
         }
       );
  List.iter(~f=s => Stdlib.print_endline(s), failed);
  check(int, "sessions that differ", 0, List.length(failed));
};

let tests = [
  ("DefStaticsReads", edits @ counts @ inside),
  (
    "DefStaticsReads.Complete",
    [
      test_case("a definition in its own proof type", `Quick, probes),
      test_case("an unrecorded read is found", `Quick, poison_is_found),
      test_case("what an answer tells", `Quick, entries_differ),
      test_case("everything in scope read", `Quick, whole_reads),
      test_case("slides, 1 of 4", `Slow, poisoned_corpus(0)),
      test_case("slides, 2 of 4", `Slow, poisoned_corpus(1)),
      test_case("slides, 3 of 4", `Slow, poisoned_corpus(2)),
      test_case("slides, 4 of 4", `Slow, poisoned_corpus(3)),
      test_case("a 1,000-line program", `Slow, poisoned_mega),
    ],
  ),
  (
    "DefStaticsReads.Sessions",
    [
      test_case("random edits", `Quick, sessions(~poison=false, 1, 15)),
      test_case(
        "random edits, every item poisoned",
        `Quick,
        sessions(~poison=true, 101, 110),
      ),
      test_case(
        "more random edits",
        `Slow,
        sessions(~poison=false, 1000, 1100),
      ),
    ],
  ),
];
