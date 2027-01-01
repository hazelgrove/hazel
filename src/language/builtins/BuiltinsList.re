module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;
open BuiltinsUtil;
open BuiltinsADT;

// These are not elaborated, and nothing casts their results (BuiltinsUtil.imp_of_builtin).
// So a list that one makes is given the element type that `ret` declares, if not `?`.

/* A pair, as `zip` puts it into a list. A function, so each use mints its own
   ids. */
let pair_typ = () => prod([unknown(Internal), unknown(Internal)]);

/* A group of `group_on_key`: the key and its elements. A function, so each use
   mints its own ids. */
let group_typ = () => prod([unknown(Internal), list(unknown(Internal))]);

/* Other names for some of the builtins below, and those builtins. */
let aliases = [
  ("contains", "any"),
  ("flatten", "concat"),
  ("rev", "reverse"),
  ("exists", "any"),
  ("for_all", "all"),
  ("exists2", "any2"),
  ("for_all2", "all2"),
  ("concat_map", "flat_map"),
  ("split", "unzip"),
  ("combine", "zip"),
];

/* These evaluator forms are reached only in the empty arm of a list
   function. Its public binding remains the Hazel function, so looking for
   an element still evaluates the predicate exactly once per candidate. */
let failures: forms =
  List.map(
    [
      ("head", InvalidOperationError.EmptyList),
      ("tail", EmptyList),
      ("nth", ListIndexOutOfBounds),
      ("find", NoMatchingElement),
      ("assoc", MissingKey),
    ],
    ~f=((name, reason)) =>
    (name, arg => undefined_call(name, arg, reason))
  );

let builtins =
  [
    {
      str: {|fix length -> fun xs -> case xs
               | [] => 0
               | x :: xs => 1 + length(xs)
             end|},
      name: "length",
      arg: List(unknown(Internal)),
      ret: Atom(Int),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "length",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), int(0)),
                    (
                      Pat.cons(Pat.wild(), Pat.var("xs")),
                      bin_op(
                        Int(Plus),
                        int(1),
                        ap(Forward, var("length"), var("xs")),
                      ),
                    ),
                  ],
                ),
                None,
                Some("length+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix map -> fun xs f -> case xs
               | [] => []
               | x :: xs => f(x) :: map(f, xs)
             end|},
      name: "map",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "map",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      cons(
                        ~ty=unknown(Internal),
                        ap(Forward, var("f"), var("x")),
                        ap(
                          Forward,
                          var("map"),
                          tuple([var("xs"), var("f")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix filter -> fun xs f -> case xs
             | [] => []
             | x :: xs => if f(x) then x :: filter(f, xs) else filter(f, xs)
           end|},
      name: "filter",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "filter",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("f"), var("x")),
                        cons(
                          ~ty=unknown(Internal),
                          var("x"),
                          ap(
                            Forward,
                            var("filter"),
                            tuple([var("xs"), var("f")]),
                          ),
                        ),
                        ap(
                          Forward,
                          var("filter"),
                          tuple([var("xs"), var("f")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("filter+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix fold_left -> fun xs f acc -> case xs
             | [] => acc
             | x :: xs => fold_left(xs, f, f(acc, x))
           end|},
      name: "fold_left",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(
              prod([unknown(Internal), unknown(Internal)]),
              unknown(Internal),
            ),
          ),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Typ.written_term(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "fold_left",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f"), Pat.var("acc")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), var("acc")),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      ap(
                        Forward,
                        var("fold_left"),
                        tuple([
                          var("xs"),
                          var("f"),
                          ap(
                            Forward,
                            var("f"),
                            tuple([var("acc"), var("x")]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("fold_left+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix flat_map -> fun (xs, f) -> fold_left(xs, fun (acc,x) -> acc @ f(x), []))|},
      name: "flat_map",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), list(unknown(Internal)))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "flat_map",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                ap(
                  Forward,
                  var("fold_left"),
                  tuple([
                    var("xs"),
                    fn(
                      Pat.tuple([Pat.var("acc"), Pat.var("x")]),
                      Exp.list_concat(
                        ~ty=unknown(Internal),
                        var("acc"),
                        ap(Forward, var("f"), var("x")),
                      ),
                      None,
                      None,
                    ),
                    list_lit(~ty=unknown(Internal), []),
                  ]),
                ),
                None,
                Some("flat_map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix zip -> fun (xs, ys) -> case (xs, ys)
             | [], _ => []
             | _, [] => []
             | (x :: xs, y :: ys) => (x,y) :: zip(xs,ys)
           end|},
      name: "zip",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(prod([unknown(Internal), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "zip",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys")]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      list_lit(~ty=pair_typ(), []),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      list_lit(~ty=pair_typ(), []),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      cons(
                        ~ty=pair_typ(),
                        tuple([var("x"), var("y")]),
                        ap(
                          Forward,
                          var("zip"),
                          tuple([var("xs"), var("ys")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("zip+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix unzip -> fun xs -> case xs
             |[]=> ([], [])
             | ((a,b) :: xs) => let (as, bs) = unzip(xs) in ((a :: as), (b ::bs))
           end|},
      name: "unzip",
      arg: List(prod([unknown(Internal), unknown(Internal)])),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "unzip",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([
                        list_lit(~ty=unknown(Internal), []),
                        list_lit(~ty=unknown(Internal), []),
                      ]),
                    ),
                    (
                      Pat.cons(
                        Pat.tuple([Pat.var("a"), Pat.var("b")]),
                        Pat.var("xs"),
                      ),
                      let_(
                        Pat.tuple([Pat.var("as"), Pat.var("bs")]),
                        ap(Forward, var("unzip"), var("xs")),
                        tuple([
                          cons(~ty=unknown(Internal), var("a"), var("as")),
                          cons(~ty=unknown(Internal), var("b"), var("bs")),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("unzip+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix reverse -> fun xs -> case xs
             | [] => []
             | x :: xs => reverse(xs) @ [x]
           end|},
      /* Faster (possibly) than tail-rec variant in medium-length cases since @ is builtin */
      name: "reverse",
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "reverse",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      list_concat(
                        ~ty=unknown(Internal),
                        ap(Forward, var("reverse"), var("xs")),
                        list_lit(~ty=unknown(Internal), [var("x")]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("reverse+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix take -> fun (xs, n) ->
             if n <= 0 then []
             else case xs
             | [] => []
             | x :: xs => x :: take(xs, n - 1)
           end|},
      name: "take",
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "take",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("n")]),
                if_(
                  bin_op(Int(LessThanOrEqual), var("n"), int(0)),
                  list_lit(~ty=unknown(Internal), []),
                  match(
                    var("xs"),
                    [
                      (
                        Pat.list_lit([]),
                        list_lit(~ty=unknown(Internal), []),
                      ),
                      (
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        cons(
                          ~ty=unknown(Internal),
                          var("x"),
                          ap(
                            Forward,
                            var("take"),
                            tuple([
                              var("xs"),
                              bin_op(Int(Minus), var("n"), int(1)),
                            ]),
                          ),
                        ),
                      ),
                    ],
                  ),
                ),
                None,
                Some("take+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix drop -> fun (xs, n) ->
             if n <= 0 then xs else case xs
             | [] => []
             | x :: xs => drop(xs, n - 1)
           end|},
      name: "drop",
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "drop",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("n")]),
                if_(
                  bin_op(Int(LessThanOrEqual), var("n"), int(0)),
                  var("xs"),
                  match(
                    var("xs"),
                    [
                      (
                        Pat.list_lit([]),
                        list_lit(~ty=unknown(Internal), []),
                      ),
                      (
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        ap(
                          Forward,
                          var("drop"),
                          tuple([
                            var("xs"),
                            bin_op(Int(Minus), var("n"), int(1)),
                          ]),
                        ),
                      ),
                    ],
                  ),
                ),
                None,
                Some("drop+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix range -> fun (start, end) -> if start > end then [] else start :: range(start + 1, end)|},
      name: "range",
      arg: Prod([Unlabeled(int()), Unlabeled(int())]),
      ret: List(int()),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "range",
              fn(
                Pat.tuple([Pat.var("start"), Pat.var("stop")]),
                if_(
                  bin_op(Int(GreaterThan), var("start"), var("stop")),
                  list_lit(~ty=Typ.int(), []),
                  cons(
                    ~ty=Typ.int(),
                    var("start"),
                    ap(
                      Forward,
                      var("range"),
                      tuple([
                        bin_op(Int(Plus), var("start"), int(1)),
                        var("stop"),
                      ]),
                    ),
                  ),
                ),
                None,
                Some("range+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix enumerate ->
             fun xs -> (fix enumerate_helper -> fun (xs, index) -> case xs
             | [] => []
             | x :: xs => (index, x) :: enumerate_helper((xs, index + 1))
           end)((xs, 0))
           |},
      name: "enumerate",
      arg: List(unknown(Internal)),
      ret: List(prod([int(), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "enumerate",
              fn(
                Pat.var("xs"),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("enumerate_helper"),
                    fn(
                      Pat.tuple([Pat.var("xs"), Pat.var("index")]),
                      match(
                        var("xs"),
                        [
                          (
                            Pat.list_lit([]),
                            list_lit(
                              ~ty=
                                Typ.prod([Typ.int(), Typ.unknown(Internal)]),
                              [],
                            ),
                          ),
                          (
                            Pat.cons(Pat.var("x"), Pat.var("xs")),
                            cons(
                              ~ty=
                                Typ.prod([Typ.int(), Typ.unknown(Internal)]),
                              tuple([var("index"), var("x")]),
                              ap(
                                Forward,
                                var("enumerate_helper"),
                                tuple([
                                  var("xs"),
                                  bin_op(Int(Plus), var("index"), int(1)),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      None,
                    ),
                    None,
                  ),
                  tuple([var("xs"), int(0)]),
                ),
                None,
                Some("enumerate+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix any -> fun (xs, pred) -> case xs
             | [] => false
             | x :: xs => if pred(x) then true else any(xs, pred)
           end|},
      name: "any",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "any",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), bool(false)),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        bool(true),
                        ap(
                          Forward,
                          var("any"),
                          tuple([var("xs"), var("pred")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("any+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix all -> fun (xs, pred) -> case xs
             | [] => true
             | x :: xs => if pred(x) then all(xs, pred) else false
           end|},
      name: "all",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "all",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), bool(true)),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        ap(
                          Forward,
                          var("all"),
                          tuple([var("xs"), var("pred")]),
                        ),
                        bool(false),
                      ),
                    ),
                  ],
                ),
                None,
                Some("all+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix intersperse -> fun (xs, sep) -> case xs
             | [] => []
             | [x] => [x]
             | x :: xs => x :: sep :: intersperse(xs, sep)
           end|},
      name: "intersperse",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "intersperse",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("sep")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.list_lit([Pat.var("x")]),
                      list_lit(~ty=unknown(Internal), [var("x")]),
                    ),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      cons(
                        ~ty=unknown(Internal),
                        var("x"),
                        cons(
                          ~ty=unknown(Internal),
                          var("sep"),
                          ap(
                            Forward,
                            var("intersperse"),
                            tuple([var("xs"), var("sep")]),
                          ),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("intersperse+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix cons -> fun (x, xs) -> x :: xs|},
      name: "cons",
      arg:
        Prod([
          Unlabeled(unknown(Internal)),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "cons",
              fn(
                Pat.tuple([Pat.var("x"), Pat.var("xs")]),
                cons(~ty=unknown(Internal), var("x"), var("xs")),
                None,
                Some("cons+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix head -> fun xs -> case xs
             | [] => error("head: empty list")
             | x :: _ => x
           end|},
      name: "head",
      arg: List(unknown(Internal)),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "head",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      ap(Forward, builtin_fun("head"), var("xs")),
                    ),
                    (Pat.cons(Pat.var("x"), Pat.wild()), var("x")),
                  ],
                ),
                None,
                Some("head+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix tail -> fun xs -> case xs
             | [] => error("tail: empty list")
             | _ :: xs => xs
           end|},
      name: "tail",
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "tail",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      ap(Forward, builtin_fun("tail"), var("xs")),
                    ),
                    (Pat.cons(Pat.wild(), Pat.var("xs")), var("xs")),
                  ],
                ),
                None,
                Some("tail+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix is_empty -> fun xs -> case xs
             | [] => true
             | _ => false
           end|},
      name: "is_empty",
      arg: List(unknown(Internal)),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "is_empty",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), bool(true)),
                    (Pat.wild(), bool(false)),
                  ],
                ),
                None,
                Some("is_empty+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix nth -> fun (xs, n) -> case xs
             | [] => error("nth: index out of bounds")
             | x :: xs => if n == 0 then x else nth(xs, n - 1)
           end|},
      name: "nth",
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "nth",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("n")]),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      ap(
                        Forward,
                        builtin_fun("nth"),
                        tuple([var("xs"), var("n")]),
                      ),
                    ),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        bin_op(Poly(Equals), var("n"), int(0)),
                        var("x"),
                        ap(
                          Forward,
                          var("nth"),
                          tuple([
                            var("xs"),
                            bin_op(Int(Minus), var("n"), int(1)),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("nth+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix fold_right -> fun (xs, f, acc) -> case xs
             | [] => acc
             | x :: xs => f(x, fold_right(xs, f, acc))
           end|},
      name: "fold_right",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(
              prod([unknown(Internal), unknown(Internal)]),
              unknown(Internal),
            ),
          ),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "fold_right",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f"), Pat.var("acc")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), var("acc")),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      ap(
                        Forward,
                        var("f"),
                        tuple([
                          var("x"),
                          ap(
                            Forward,
                            var("fold_right"),
                            tuple([var("xs"), var("f"), var("acc")]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("fold_right+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix append -> fun (xs, ys) -> xs @ ys|},
      name: "append",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "append",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys")]),
                list_concat(~ty=unknown(Internal), var("xs"), var("ys")),
                None,
                Some("append+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix concat -> fun xss -> case xss
             | [] => []
             | xs :: xss => xs @ concat(xss)
           end|},
      name: "concat",
      arg: List(list(unknown(Internal))),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "concat",
              fn(
                Pat.var("xss"),
                match(
                  var("xss"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("xs"), Pat.var("xss")),
                      list_concat(
                        ~ty=unknown(Internal),
                        var("xs"),
                        ap(Forward, var("concat"), var("xss")),
                      ),
                    ),
                  ],
                ),
                None,
                Some("concat+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix mapi -> fun xs f -> mapi_helper(xs, f, 0)
           fix mapi_helper -> fun (xs, f, i) -> case xs
             | [] => []
             | x :: xs => f(i, x) :: mapi_helper(xs, f, i + 1)
           end|},
      name: "mapi",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(prod([int(), unknown(Internal)]), unknown(Internal)),
          ),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "mapi",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("mapi_helper"),
                    fn(
                      Pat.tuple([
                        Pat.var("xs"),
                        Pat.var("f"),
                        Pat.var("i"),
                      ]),
                      match(
                        var("xs"),
                        [
                          (
                            Pat.list_lit([]),
                            list_lit(~ty=unknown(Internal), []),
                          ),
                          (
                            Pat.cons(Pat.var("x"), Pat.var("xs")),
                            cons(
                              ~ty=unknown(Internal),
                              ap(
                                Forward,
                                var("f"),
                                tuple([var("i"), var("x")]),
                              ),
                              ap(
                                Forward,
                                var("mapi_helper"),
                                tuple([
                                  var("xs"),
                                  var("f"),
                                  bin_op(Int(Plus), var("i"), int(1)),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      None,
                    ),
                    None,
                  ),
                  tuple([var("xs"), var("f"), int(0)]),
                ),
                None,
                Some("mapi+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix filteri -> fun xs f -> filteri_helper(xs, f, 0)
           fix filteri_helper -> fun (xs, f, i) -> case xs
             | [] => []
             | x :: xs => if f(i, x) then x :: filteri_helper(xs, f, i + 1) else filteri_helper(xs, f, i + 1)
           end|},
      name: "filteri",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(prod([int(), unknown(Internal)]), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "filteri",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("filteri_helper"),
                    fn(
                      Pat.tuple([
                        Pat.var("xs"),
                        Pat.var("f"),
                        Pat.var("i"),
                      ]),
                      match(
                        var("xs"),
                        [
                          (
                            Pat.list_lit([]),
                            list_lit(~ty=unknown(Internal), []),
                          ),
                          (
                            Pat.cons(Pat.var("x"), Pat.var("xs")),
                            if_(
                              ap(
                                Forward,
                                var("f"),
                                tuple([var("i"), var("x")]),
                              ),
                              cons(
                                ~ty=unknown(Internal),
                                var("x"),
                                ap(
                                  Forward,
                                  var("filteri_helper"),
                                  tuple([
                                    var("xs"),
                                    var("f"),
                                    bin_op(Int(Plus), var("i"), int(1)),
                                  ]),
                                ),
                              ),
                              ap(
                                Forward,
                                var("filteri_helper"),
                                tuple([
                                  var("xs"),
                                  var("f"),
                                  bin_op(Int(Plus), var("i"), int(1)),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some("filteri_helper+"),
                    ),
                    None,
                  ),
                  tuple([var("xs"), var("f"), int(0)]),
                ),
                None,
                Some("filteri+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix mem -> fun (xs, x) -> any(xs, fun t -> x == t)|},
      name: "mem",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "mem",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("x")]),
                ap(
                  Forward,
                  var("any"),
                  tuple([
                    var("xs"),
                    fn(
                      Pat.var("t"),
                      bin_op(Poly(Equals), var("x"), var("t")),
                      None,
                      None,
                    ),
                  ]),
                ),
                None,
                Some("mem+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix partition -> fun (xs, pred) -> case xs
             | [] => ([], [])
             | x :: xs => let (trues, falses) = partition(xs, pred) in
               if pred(x) then (x :: trues, falses) else (trues, x :: falses)
           end|},
      name: "partition",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "partition",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([
                        list_lit(~ty=unknown(Internal), []),
                        list_lit(~ty=unknown(Internal), []),
                      ]),
                    ),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      let_(
                        Pat.tuple([Pat.var("trues"), Pat.var("falses")]),
                        ap(
                          Forward,
                          var("partition"),
                          tuple([var("xs"), var("pred")]),
                        ),
                        if_(
                          ap(Forward, var("pred"), var("x")),
                          tuple([
                            cons(
                              ~ty=unknown(Internal),
                              var("x"),
                              var("trues"),
                            ),
                            var("falses"),
                          ]),
                          tuple([
                            var("trues"),
                            cons(
                              ~ty=unknown(Internal),
                              var("x"),
                              var("falses"),
                            ),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("partition+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix rev_append -> fun (xs, ys) -> case xs
             | [] => ys
             | x :: xs => rev_append(xs, x :: ys)
           end|},
      name: "rev_append",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "rev_append",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), var("ys")),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      ap(
                        Forward,
                        var("rev_append"),
                        tuple([
                          var("xs"),
                          cons(~ty=unknown(Internal), var("x"), var("ys")),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("rev_append+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix fold_left2 -> fun (xs, ys, f, acc) -> case (xs, ys)
             | ([], _) => acc
             | (_, []) => acc
             | (x :: xs, y :: ys) => fold_left2(xs, ys, f, f(acc, x, y))
           end|},
      name: "fold_left2",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(
              prod([
                unknown(Internal),
                unknown(Internal),
                unknown(Internal),
              ]),
              unknown(Internal),
            ),
          ),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "fold_left2",
              fn(
                Pat.tuple([
                  Pat.var("xs"),
                  Pat.var("ys"),
                  Pat.var("f"),
                  Pat.var("acc"),
                ]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (Pat.tuple([Pat.list_lit([]), Pat.wild()]), var("acc")),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      var("acc"),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      ap(
                        Forward,
                        var("fold_left2"),
                        tuple([
                          var("xs"),
                          var("ys"),
                          var("f"),
                          ap(
                            Forward,
                            var("f"),
                            tuple([var("acc"), var("x"), var("y")]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("fold_left2+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix fold_right2 -> fun (xs, ys, f, acc) -> case (xs, ys)
             | ([], _) => acc
             | (_, []) => acc
             | (x :: xs, y :: ys) => f(x, y, fold_right2(xs, ys, f, acc))
           end|},
      name: "fold_right2",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(
              prod([
                unknown(Internal),
                unknown(Internal),
                unknown(Internal),
              ]),
              unknown(Internal),
            ),
          ),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "fold_right2",
              fn(
                Pat.tuple([
                  Pat.var("xs"),
                  Pat.var("ys"),
                  Pat.var("f"),
                  Pat.var("acc"),
                ]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (Pat.tuple([Pat.list_lit([]), Pat.wild()]), var("acc")),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      var("acc"),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      ap(
                        Forward,
                        var("f"),
                        tuple([
                          var("x"),
                          var("y"),
                          ap(
                            Forward,
                            var("fold_right2"),
                            tuple([
                              var("xs"),
                              var("ys"),
                              var("f"),
                              var("acc"),
                            ]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some("fold_right2+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix map2 -> fun (xs, ys, f) -> case (xs, ys)
             | ([], _) => []
             | (_, []) => []
             | (x :: xs, y :: ys) => f(x, y) :: map2(xs, ys, f)
           end|},
      name: "map2",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(
              prod([unknown(Internal), unknown(Internal)]),
              unknown(Internal),
            ),
          ),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "map2",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys"), Pat.var("f")]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      list_lit(~ty=unknown(Internal), []),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      list_lit(~ty=unknown(Internal), []),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      cons(
                        ~ty=unknown(Internal),
                        ap(
                          Forward,
                          var("f"),
                          tuple([var("x"), var("y")]),
                        ),
                        ap(
                          Forward,
                          var("map2"),
                          tuple([var("xs"), var("ys"), var("f")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("map2+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix all2 -> fun (xs, ys, pred) -> case (xs, ys)
             | ([], _) => true
             | (_, []) => true
             | (x :: xs, y :: ys) => if pred(x, y) then all2(xs, ys, pred) else false
           end|},
      name: "all2",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(prod([unknown(Internal), unknown(Internal)]), bool()),
          ),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "all2",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys"), Pat.var("pred")]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (Pat.tuple([Pat.list_lit([]), Pat.wild()]), bool(true)),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      bool(true),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      if_(
                        ap(
                          Forward,
                          var("pred"),
                          tuple([var("x"), var("y")]),
                        ),
                        ap(
                          Forward,
                          var("all2"),
                          tuple([var("xs"), var("ys"), var("pred")]),
                        ),
                        bool(false),
                      ),
                    ),
                  ],
                ),
                None,
                Some("all2+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix any2 -> fun (xs, ys, pred) -> case (xs, ys)
             | ([], _) => false
             | (_, []) => false
             | (x :: xs, y :: ys) => if pred(x, y) then true else any2(xs, ys, pred)
           end|},
      name: "any2",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(prod([unknown(Internal), unknown(Internal)]), bool()),
          ),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "any2",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("ys"), Pat.var("pred")]),
                match(
                  tuple([var("xs"), var("ys")]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      bool(false),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      bool(false),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(Pat.var("x"), Pat.var("xs")),
                        Pat.cons(Pat.var("y"), Pat.var("ys")),
                      ]),
                      if_(
                        ap(
                          Forward,
                          var("pred"),
                          tuple([var("x"), var("y")]),
                        ),
                        bool(true),
                        ap(
                          Forward,
                          var("any2"),
                          tuple([var("xs"), var("ys"), var("pred")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("any2+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix find -> fun (xs, pred) -> case xs
             | [] => error("find: element not found")
             | x :: xs => if pred(x) then x else find(xs, pred)
           end|},
      name: "find",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "find",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      ap(
                        Forward,
                        builtin_fun("find"),
                        tuple([var("xs"), var("pred")]),
                      ),
                    ),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        var("x"),
                        ap(
                          Forward,
                          var("find"),
                          tuple([var("xs"), var("pred")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("find+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix take_while -> fun (xs, pred) -> case xs
             | [] => []
             | x :: xs => if pred(x) then x :: take_while(xs, pred) else []
           end|},
      name: "take_while",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "take_while",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        cons(
                          ~ty=unknown(Internal),
                          var("x"),
                          ap(
                            Forward,
                            var("take_while"),
                            tuple([var("xs"), var("pred")]),
                          ),
                        ),
                        list_lit(~ty=unknown(Internal), []),
                      ),
                    ),
                  ],
                ),
                None,
                Some("take_while+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix drop_while -> fun (xs, pred) -> case xs
             | [] => []
             | x :: xs => if pred(x) then drop_while(xs, pred) else xs
           end|},
      name: "drop_while",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "drop_while",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        ap(
                          Forward,
                          var("drop_while"),
                          tuple([var("xs"), var("pred")]),
                        ),
                        cons(~ty=unknown(Internal), var("x"), var("xs")),
                      ),
                    ),
                  ],
                ),
                None,
                Some("drop_while+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix filter_map -> fun (xs, f) -> case xs
             | [] => []
             | x :: xs => case f(x)
               | None => filter_map(xs, f)
               | Some(y) => y :: filter_map(xs, f)
             end
           end|},
      name: "filter_map",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "filter_map",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=unknown(Internal), [])),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      match(
                        ap(Forward, var("f"), var("x")),
                        [
                          (
                            Option.pat_none,
                            ap(
                              Forward,
                              var("filter_map"),
                              tuple([var("xs"), var("f")]),
                            ),
                          ),
                          (
                            Pat.ap(Option.pat_some, Pat.var("y")),
                            cons(
                              ~ty=unknown(Internal),
                              var("y"),
                              ap(
                                Forward,
                                var("filter_map"),
                                tuple([var("xs"), var("f")]),
                              ),
                            ),
                          ),
                        ],
                      ),
                    ),
                  ],
                ),
                None,
                Some("filter_map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix nth_opt -> fun (xs, n) -> case xs
             | [] => None
             | x :: xs => if n == 0 then Some(x) else nth_opt(xs, n - 1)
           end|},
      name: "nth_opt",
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "nth_opt",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("n")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        bin_op(Poly(Equals), var("n"), int(0)),
                        ap(Forward, Option.some, var("x")),
                        ap(
                          Forward,
                          var("nth_opt"),
                          tuple([
                            var("xs"),
                            bin_op(Int(Minus), var("n"), int(1)),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("nth_opt+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix find_opt -> fun (xs, pred) -> case xs
             | [] => None
             | x :: xs => if pred(x) then Some(x) else find_opt(xs, pred)
           end|},
      name: "find_opt",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "find_opt",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      if_(
                        ap(Forward, var("pred"), var("x")),
                        ap(Forward, Option.some, var("x")),
                        ap(
                          Forward,
                          var("find_opt"),
                          tuple([var("xs"), var("pred")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("find_opt+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix find_index -> fun (xs, pred) -> find_index_helper(xs, pred, 0)
           fix find_index_helper -> fun (xs, pred, i) -> case xs
             | [] => None
             | x :: xs => if pred(x) then Some(i) else find_index_helper(xs, pred, i + 1)
           end|},
      name: "find_index",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "find_index",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("pred")]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("find_index_helper"),
                    fn(
                      Pat.tuple([
                        Pat.var("xs"),
                        Pat.var("pred"),
                        Pat.var("i"),
                      ]),
                      match(
                        var("xs"),
                        [
                          (Pat.list_lit([]), Option.none),
                          (
                            Pat.cons(Pat.var("x"), Pat.var("xs")),
                            if_(
                              ap(Forward, var("pred"), var("x")),
                              ap(Forward, Option.some, var("i")),
                              ap(
                                Forward,
                                var("find_index_helper"),
                                tuple([
                                  var("xs"),
                                  var("pred"),
                                  bin_op(Int(Plus), var("i"), int(1)),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some("find_index_helper+"),
                    ),
                    None,
                  ),
                  tuple([var("xs"), var("pred"), int(0)]),
                ),
                None,
                Some("find_index+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix find_map -> fun (xs, f) -> case xs
             | [] => None
             | x :: xs => case f(x)
               | None => find_map(xs, f)
               | Some(y) => Some(y)
             end
           end|},
      name: "find_map",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), Option.applied)),
        ]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "find_map",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      match(
                        ap(Forward, var("f"), var("x")),
                        [
                          (
                            Option.pat_none,
                            ap(
                              Forward,
                              var("find_map"),
                              tuple([var("xs"), var("f")]),
                            ),
                          ),
                          (
                            Pat.ap(Option.pat_some, Pat.var("y")),
                            ap(Forward, Option.some, var("y")),
                          ),
                        ],
                      ),
                    ),
                  ],
                ),
                None,
                Some("find_map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix find_mapi -> fun (xs, f) -> find_mapi_helper(xs, f, 0)
           fix find_mapi_helper -> fun (xs, f, i) -> case xs
             | [] => None
             | x :: xs => case f(i, x)
               | None => find_mapi_helper(xs, f, i + 1)
               | Some(y) => Some(y)
             end
           end|},
      name: "find_mapi",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(prod([int(), unknown(Internal)]), Option.applied),
          ),
        ]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "find_mapi",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("find_mapi_helper"),
                    fn(
                      Pat.tuple([
                        Pat.var("xs"),
                        Pat.var("f"),
                        Pat.var("i"),
                      ]),
                      match(
                        var("xs"),
                        [
                          (Pat.list_lit([]), Option.none),
                          (
                            Pat.cons(Pat.var("x"), Pat.var("xs")),
                            match(
                              ap(
                                Forward,
                                var("f"),
                                tuple([var("i"), var("x")]),
                              ),
                              [
                                (
                                  Option.pat_none,
                                  ap(
                                    Forward,
                                    var("find_mapi_helper"),
                                    tuple([
                                      var("xs"),
                                      var("f"),
                                      bin_op(Int(Plus), var("i"), int(1)),
                                    ]),
                                  ),
                                ),
                                (
                                  Pat.ap(Option.pat_some, Pat.var("y")),
                                  ap(Forward, Option.some, var("y")),
                                ),
                              ],
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some("find_mapi_helper+"),
                    ),
                    None,
                  ),
                  tuple([var("xs"), var("f"), int(0)]),
                ),
                None,
                Some("find_mapi+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix init -> fun (n, f) -> init_helper(n, f, 0)
           fix init_helper -> fun (n, f, i) -> if i >= n then [] else f(i) :: init_helper(n, f, i + 1)
           end|},
      name: "init",
      arg:
        Prod([
          Unlabeled(int()),
          Unlabeled(arrow(int(), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "init",
              fn(
                Pat.tuple([Pat.var("n"), Pat.var("f")]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var("init_helper"),
                    fn(
                      Pat.tuple([
                        Pat.var("n"),
                        Pat.var("f"),
                        Pat.var("i"),
                      ]),
                      if_(
                        bin_op(
                          Int(GreaterThanOrEqual),
                          var("i"),
                          var("n"),
                        ),
                        list_lit(~ty=unknown(Internal), []),
                        cons(
                          ~ty=unknown(Internal),
                          ap(Forward, var("f"), var("i")),
                          ap(
                            Forward,
                            var("init_helper"),
                            tuple([
                              var("n"),
                              var("f"),
                              bin_op(Int(Plus), var("i"), int(1)),
                            ]),
                          ),
                        ),
                      ),
                      None,
                      Some("init_helper+"),
                    ),
                    None,
                  ),
                  tuple([var("n"), var("f"), int(0)]),
                ),
                None,
                Some("init+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix assoc -> fun (xs, key) -> case xs
             | [] => error("assoc: key not found")
             | (k, v) :: xs => if k == key then v else assoc(xs, key)
           end|},
      name: "assoc",
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "assoc",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("key")]),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      ap(
                        Forward,
                        builtin_fun("assoc"),
                        tuple([var("xs"), var("key")]),
                      ),
                    ),
                    (
                      Pat.cons(
                        Pat.tuple([Pat.var("k"), Pat.var("v")]),
                        Pat.var("xs"),
                      ),
                      if_(
                        bin_op(Poly(Equals), var("k"), var("key")),
                        var("v"),
                        ap(
                          Forward,
                          var("assoc"),
                          tuple([var("xs"), var("key")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("assoc+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix assoc_opt -> fun (xs, key) -> case xs
             | [] => None
             | (k, v) :: xs => if k == key then Some(v) else assoc_opt(xs, key)
           end|},
      name: "assoc_opt",
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "assoc_opt",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("key")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(
                        Pat.tuple([Pat.var("k"), Pat.var("v")]),
                        Pat.var("xs"),
                      ),
                      if_(
                        bin_op(Poly(Equals), var("k"), var("key")),
                        ap(Forward, Option.some, var("v")),
                        ap(
                          Forward,
                          var("assoc_opt"),
                          tuple([var("xs"), var("key")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("assoc_opt+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix mem_assoc -> fun (xs, key) -> case xs
             | [] => false
             | (k, _) :: xs => if k == key then true else mem_assoc(xs, key)
           end|},
      name: "mem_assoc",
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "mem_assoc",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("key")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), bool(false)),
                    (
                      Pat.cons(
                        Pat.tuple([Pat.var("k"), Pat.wild()]),
                        Pat.var("xs"),
                      ),
                      if_(
                        bin_op(Poly(Equals), var("k"), var("key")),
                        bool(true),
                        ap(
                          Forward,
                          var("mem_assoc"),
                          tuple([var("xs"), var("key")]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("mem_assoc+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix remove_assoc -> fun (xs, key) -> case xs
             | [] => []
             | (k, v) :: xs => if k == key then remove_assoc(xs, key) else (k, v) :: remove_assoc(xs, key)
           end|},
      name: "remove_assoc",
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: List(prod([unknown(Internal), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "remove_assoc",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("key")]),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), list_lit(~ty=pair_typ(), [])),
                    (
                      Pat.cons(
                        Pat.tuple([Pat.var("k"), Pat.var("v")]),
                        Pat.var("xs"),
                      ),
                      if_(
                        bin_op(Poly(Equals), var("k"), var("key")),
                        ap(
                          Forward,
                          var("remove_assoc"),
                          tuple([var("xs"), var("key")]),
                        ),
                        cons(
                          ~ty=pair_typ(),
                          tuple([var("k"), var("v")]),
                          ap(
                            Forward,
                            var("remove_assoc"),
                            tuple([var("xs"), var("key")]),
                          ),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("remove_assoc+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix partition_map -> fun (xs, f) -> case xs
             | [] => ([], [])
             | x :: xs => let (lefts, rights) = partition_map(xs, f) in
               case f(x)
               | L(y) => (y :: lefts, rights)
               | R(y) => (lefts, y :: rights)
             end
           end|},
      name: "partition_map",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), Either.applied)),
        ]),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "partition_map",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                match(
                  var("xs"),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([
                        list_lit(~ty=unknown(Internal), []),
                        list_lit(~ty=unknown(Internal), []),
                      ]),
                    ),
                    (
                      Pat.cons(Pat.var("x"), Pat.var("xs")),
                      let_(
                        Pat.tuple([Pat.var("lefts"), Pat.var("rights")]),
                        ap(
                          Forward,
                          var("partition_map"),
                          tuple([var("xs"), var("f")]),
                        ),
                        match(
                          ap(Forward, var("f"), var("x")),
                          [
                            (
                              Pat.ap(Either.pat_left, Pat.var("y")),
                              tuple([
                                cons(
                                  ~ty=unknown(Internal),
                                  var("y"),
                                  var("lefts"),
                                ),
                                var("rights"),
                              ]),
                            ),
                            (
                              Pat.ap(Either.pat_right, Pat.var("y")),
                              tuple([
                                var("lefts"),
                                cons(
                                  ~ty=unknown(Internal),
                                  var("y"),
                                  var("rights"),
                                ),
                              ]),
                            ),
                          ],
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some("partition_map+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix sort -> fun (cmp, xs) ->
    let merge: ((?, ?) -> Int, [?], [?]) -> [?] =
fun cmp, xs, ys ->
let go: ([?], [?], [?]) -> [?] =
  fun xs, ys, acc ->
    case (xs, ys)
      | [], [] => rev(acc)
        | [], ys => rev_append(acc, ys)
          | xs, [] => rev_append(acc, xs)
            | x::xs, y::ys =>
            case cmp(x, y)
            | Lt => go(xs, y::ys, x::acc)
            | Eq => go(xs, y::ys, x::acc)
            | Gt => go(x::xs, ys, y::acc)
            end in
            go(xs, ys, []) in
      let split: [?] -> ([?], [?]) = fun xs ->
  case xs
  | [] => ([], [])
    | [x] => ([x], [])
      | x::y::ys =>
        let (xs, ys) = split(ys) in
        (x::xs, y::ys)
        end in
        let merge_sort: [?] -> [?] = fun xs ->
        case xs
    | [] => []
    | [x] => [x]
      | _ =>
        let (left, right) = split(xs) in
        merge(cmp, merge_sort(left), merge_sort(right))
        end in
        merge_sort(xs)|},
      name: "sort",
      arg:
        Prod([
          Unlabeled(
            arrow(prod([unknown(Internal), unknown(Internal)]), Ord.named),
          ),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "sort",
              fn(
                Pat.tuple([Pat.var("cmp"), Pat.var("xs")]),
                let_(
                  Pat.var("merge"),
                  fn(
                    Pat.tuple([
                      Pat.var("cmp"),
                      Pat.var("xs"),
                      Pat.var("ys"),
                    ]),
                    let_(
                      Pat.var("go"),
                      fix_f(
                        Pat.var("go"),
                        fn(
                          Pat.tuple([
                            Pat.var("xs"),
                            Pat.var("ys"),
                            Pat.var("acc"),
                          ]),
                          match(
                            tuple([var("xs"), var("ys")]),
                            [
                              (
                                Pat.tuple([
                                  Pat.list_lit([]),
                                  Pat.list_lit([]),
                                ]),
                                ap(Forward, var("reverse"), var("acc")),
                              ),
                              (
                                Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                                ap(
                                  Forward,
                                  var("rev_append"),
                                  tuple([var("acc"), var("ys")]),
                                ),
                              ),
                              (
                                Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                                ap(
                                  Forward,
                                  var("rev_append"),
                                  tuple([var("acc"), var("xs")]),
                                ),
                              ),
                              (
                                Pat.tuple([
                                  Pat.cons(Pat.var("x"), Pat.var("xs")),
                                  Pat.cons(Pat.var("y"), Pat.var("ys")),
                                ]),
                                match(
                                  ap(
                                    Forward,
                                    var("cmp"),
                                    tuple([var("x"), var("y")]),
                                  ),
                                  [
                                    (
                                      Ord.lt_pat,
                                      ap(
                                        Forward,
                                        var("go"),
                                        tuple([
                                          var("xs"),
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("y"),
                                            var("ys"),
                                          ),
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("x"),
                                            var("acc"),
                                          ),
                                        ]),
                                      ),
                                    ),
                                    (
                                      Ord.eq_pat,
                                      ap(
                                        Forward,
                                        var("go"),
                                        tuple([
                                          var("xs"),
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("y"),
                                            var("ys"),
                                          ),
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("x"),
                                            var("acc"),
                                          ),
                                        ]),
                                      ),
                                    ),
                                    (
                                      Ord.gt_pat,
                                      ap(
                                        Forward,
                                        var("go"),
                                        tuple([
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("x"),
                                            var("xs"),
                                          ),
                                          var("ys"),
                                          cons(
                                            ~ty=unknown(Internal),
                                            var("y"),
                                            var("acc"),
                                          ),
                                        ]),
                                      ),
                                    ),
                                  ],
                                ),
                              ),
                            ],
                          ),
                          None,
                          Some("go+"),
                        ),
                        None,
                      ),
                      ap(
                        Forward,
                        var("go"),
                        tuple([
                          var("xs"),
                          var("ys"),
                          list_lit(~ty=unknown(Internal), []),
                        ]),
                      ),
                    ),
                    None,
                    Some("merge+"),
                  ),
                  let_(
                    Pat.var("split"),
                    fix_f(
                      Pat.var("split"),
                      fn(
                        Pat.var("xs"),
                        match(
                          var("xs"),
                          [
                            (
                              Pat.list_lit([]),
                              tuple([
                                list_lit(~ty=unknown(Internal), []),
                                list_lit(~ty=unknown(Internal), []),
                              ]),
                            ),
                            (
                              Pat.list_lit([Pat.var("x")]),
                              tuple([
                                list_lit(
                                  ~ty=unknown(Internal),
                                  [var("x")],
                                ),
                                list_lit(~ty=unknown(Internal), []),
                              ]),
                            ),
                            (
                              Pat.cons(
                                Pat.var("x"),
                                Pat.cons(Pat.var("y"), Pat.var("ys")),
                              ),
                              let_(
                                Pat.tuple([Pat.var("xs"), Pat.var("ys")]),
                                ap(Forward, var("split"), var("ys")),
                                tuple([
                                  cons(
                                    ~ty=unknown(Internal),
                                    var("x"),
                                    var("xs"),
                                  ),
                                  cons(
                                    ~ty=unknown(Internal),
                                    var("y"),
                                    var("ys"),
                                  ),
                                ]),
                              ),
                            ),
                          ],
                        ),
                        None,
                        Some("split+"),
                      ),
                      None,
                    ),
                    let_(
                      Pat.var("merge_sort"),
                      fix_f(
                        Pat.var("merge_sort"),
                        fn(
                          Pat.var("xs"),
                          match(
                            var("xs"),
                            [
                              (
                                Pat.list_lit([]),
                                list_lit(~ty=unknown(Internal), []),
                              ),
                              (
                                Pat.list_lit([Pat.var("x")]),
                                list_lit(
                                  ~ty=unknown(Internal),
                                  [var("x")],
                                ),
                              ),
                              (
                                Pat.wild(),
                                let_(
                                  Pat.tuple([
                                    Pat.var("left"),
                                    Pat.var("right"),
                                  ]),
                                  ap(Forward, var("split"), var("xs")),
                                  ap(
                                    Forward,
                                    var("merge"),
                                    tuple([
                                      var("cmp"),
                                      ap(
                                        Forward,
                                        var("merge_sort"),
                                        var("left"),
                                      ),
                                      ap(
                                        Forward,
                                        var("merge_sort"),
                                        var("right"),
                                      ),
                                    ]),
                                  ),
                                ),
                              ),
                            ],
                          ),
                          None,
                          Some("merge_sort+"),
                        ),
                        None,
                      ),
                      ap(Forward, var("merge_sort"), var("xs")),
                    ),
                  ),
                ),
                None,
                Some("sort+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix slice -> fun (start, end, xs) -> take(drop(xs, start), end - start)|},
      name: "slice",
      arg:
        Prod([
          Unlabeled(int()),
          Unlabeled(int()),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "slice",
              fn(
                Pat.tuple([
                  Pat.var("start"),
                  Pat.var("stop"),
                  Pat.var("xs"),
                ]),
                ap(
                  Forward,
                  var("take"),
                  tuple([
                    ap(
                      Forward,
                      var("drop"),
                      tuple([var("xs"), var("start")]),
                    ),
                    bin_op(Int(Minus), var("stop"), var("start")),
                  ]),
                ),
                None,
                Some("slice+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix hd_opt -> fun xs -> case xs
             | [] => None
             | x :: _ => Some(x)
           end|},
      name: "hd_opt",
      arg: List(unknown(Internal)),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "hd_opt",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.var("x"), Pat.wild()),
                      ap(Forward, Option.some, var("x")),
                    ),
                  ],
                ),
                None,
                Some("hd_opt+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix tl_opt -> fun xs -> case xs
             | [] => None
             | _ :: xs => Some(xs)
           end|},
      name: "tl_opt",
      arg: List(unknown(Internal)),
      ret: Typ.written_term(Option.applied),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "tl_opt",
              fn(
                Pat.var("xs"),
                match(
                  var("xs"),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.wild(), Pat.var("xs")),
                      ap(Forward, Option.some, var("xs")),
                    ),
                  ],
                ),
                None,
                Some("tl_opt+"),
              ),
            )
          )
        );
      },
    },
    {
      str: {|fix unique -> fun xs ->
              fold_left(xs, fun (seen, x) -> if mem(seen, x) then seen else seen @ [x], [])|},
      name: "unique",
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "unique",
              fn(
                Pat.var("xs"),
                ap(
                  Forward,
                  var("fold_left"),
                  tuple([
                    var("xs"),
                    fn(
                      Pat.tuple([Pat.var("seen"), Pat.var("x")]),
                      if_(
                        ap(
                          Forward,
                          var("mem"),
                          tuple([var("seen"), var("x")]),
                        ),
                        var("seen"),
                        ap(
                          Forward,
                          var("append"),
                          tuple([
                            var("seen"),
                            list_lit(~ty=unknown(Internal), [var("x")]),
                          ]),
                        ),
                      ),
                      None,
                      None,
                    ),
                    list_lit(~ty=unknown(Internal), []),
                  ]),
                ),
                None,
                None,
              ),
            )
          )
        );
      },
    },
    {
      str: {hazel|fix pivot_table -> fun (table, new_col, index, value) ->
             let indices = map(table, index) |> unique in
             let new_cols = map(table, new_col) |> unique in

             map(indices, fun idx ->
                (index=idx) ...
                (map(new_cols, fun col ->
                  (label=col,
                    value=filter(table, fun r -> index(r) == idx && new_col(r) == col)
                    |>value)
                ) |> from_lvs))|hazel},
      name: "pivot_table",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), string())),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
          Unlabeled(arrow(list(unknown(Internal)), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        open Fresh;
        open Exp;
        let indices =
          ap(
            Reverse,
            var("unique"),
            ap(Forward, var("map"), tuple([var("table"), var("index")])),
          );
        let new_cols =
          ap(
            Reverse,
            var("unique"),
            ap(
              Forward,
              var("map"),
              tuple([var("table"), var("new_col")]),
            ),
          );

        // filter(table, fun r -> index(r) == idx && new_col(r) == col)
        let filtered_values =
          ap(
            Forward,
            var("filter"),
            tuple([
              var("table"),
              fn(
                Pat.var("r"),
                bin_op(
                  Bool(And),
                  bin_op(
                    Poly(Equals),
                    ap(Forward, var("index"), var("r")),
                    var("idx"),
                  ),
                  bin_op(
                    Poly(Equals),
                    ap(Forward, var("new_col"), var("r")),
                    var("col"),
                  ),
                ),
                None,
                None,
              ),
            ]),
          );
        /*   (label=col,
             value=filter(table, fun r -> index(r) == idx && new_col(r) == col)
             |>value) */
        let lvs =
          tuple_entries([
            labeled("label", var("col")),
            labeled("value", ap(Forward, var("value"), filtered_values)),
          ]);

        let from_lvs =
          ap(
            Reverse,
            var("from_lvs"),
            ap(
              Forward,
              var("map"),
              tuple([
                var("new_cols"),
                fn(Pat.var("col"), lvs, None, None),
              ]),
            ),
          );

        let mapped =
          ap(
            Forward,
            var("map"),
            tuple([
              var("indices"),
              fn(
                Pat.var("idx"),
                tuple_extension(
                  tuple_entries([labeled("index", var("idx"))]),
                  from_lvs,
                ),
                None,
                None,
              ),
            ]),
          );

        let fn =
          fn(
            Pat.tuple([
              Pat.var("table"),
              Pat.var("new_col"),
              Pat.var("index"),
              Pat.var("value"),
            ]),
            let_(
              Pat.var("indices"),
              indices,
              let_(Pat.var("new_cols"), new_cols, mapped),
            ),
            None,
            None,
          );
        fixpoint("pivot_table", fn);
      },
    },
    {
      str: {|fix group_on_key -> fun (xs, f) -> fold_left(xs, fun (acc, x) ->
        let update_groups = fix update_groups -> fun (acc, key, x) ->
          case acc
          | [] => [(key, [x])]
          | (k, g) :: acc => if k == key then (k, x :: g) :: acc else (k, g) :: update_groups(acc, key, x)
          end in update_groups(acc, f(x), x), [])|},
      name: "group_on_key",
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(group_typ()),
      imp: {
        Fresh.(
          Exp.(
            fixpoint(
              "group_on_key",
              fn(
                Pat.tuple([Pat.var("xs"), Pat.var("f")]),
                ap(
                  Forward,
                  var("fold_left"),
                  tuple([
                    var("xs"),
                    let_(
                      Pat.var("update_groups"),
                      fix_f(
                        Pat.var("update_groups"),
                        fn(
                          Pat.tuple([
                            Pat.var("acc"),
                            Pat.var("key"),
                            Pat.var("x"),
                          ]),
                          match(
                            var("acc"),
                            [
                              (
                                Pat.list_lit([]),
                                list_lit(
                                  ~ty=group_typ(),
                                  [
                                    tuple([
                                      var("key"),
                                      list_lit(
                                        ~ty=unknown(Internal),
                                        [var("x")],
                                      ),
                                    ]),
                                  ],
                                ),
                              ),
                              (
                                Pat.cons(
                                  Pat.tuple([Pat.var("k"), Pat.var("g")]),
                                  Pat.var("acc_tail"),
                                ),
                                if_(
                                  bin_op(
                                    Poly(Equals),
                                    var("k"),
                                    var("key"),
                                  ),
                                  cons(
                                    ~ty=group_typ(),
                                    tuple([
                                      var("k"),
                                      list_concat(
                                        ~ty=unknown(Internal),
                                        var("g"),
                                        list_lit(
                                          ~ty=unknown(Internal),
                                          [var("x")],
                                        ),
                                      ),
                                    ]),
                                    var("acc_tail"),
                                  ),
                                  cons(
                                    ~ty=group_typ(),
                                    tuple([var("k"), var("g")]),
                                    ap(
                                      Forward,
                                      var("update_groups"),
                                      tuple([
                                        var("acc_tail"),
                                        var("key"),
                                        var("x"),
                                      ]),
                                    ),
                                  ),
                                ),
                              ),
                            ],
                          ),
                          None,
                          Some("update_groups+"),
                        ),
                        None,
                      ),
                      fn(
                        Pat.tuple([Pat.var("acc"), Pat.var("x")]),
                        ap(
                          Forward,
                          var("update_groups"),
                          tuple([
                            var("acc"),
                            ap(Forward, var("f"), var("x")),
                            var("x"),
                          ]),
                        ),
                        None,
                        None,
                      ),
                    ),
                    list_lit(~ty=group_typ(), []),
                  ]),
                ),
                None,
                Some("group_on_key+"),
              ),
            )
          )
        );
      },
    },
  ]
  |> (
    fns =>
      fns
      @ List.map(aliases, ~f=((name, original)) =>
          {
            ...List.find_exn(fns, ~f=b => String.equal(b.name, original)),
            name,
          }
        )
  );
