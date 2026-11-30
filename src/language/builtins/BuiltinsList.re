module Fresh = IdTagged.FreshGrammar;
open Fresh.Typ;
open BuiltinsUtil;
open BuiltinsADT;

// NOTE[Matt]: All Hazel builtin functions MUST BE FIXPOINTS even if they are not recursive
// to ensure that the environments are handled correctly.

let builtins =
  [
    {
      str: {|fix length -> fun xs -> case xs
               | [] => 0
               | x :: xs => 1 + length(xs)
             end|},
      name: Var.of_literal("length"),
      arg: List(unknown(Internal)),
      ret: Atom(Int),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("length")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), int(0)),
                    (
                      Pat.cons(Pat.wild(), Pat.var(Var.of_literal("xs"))),
                      bin_op(
                        Int(Plus),
                        int(1),
                        ap(
                          Forward,
                          var(Var.of_literal("length")),
                          var(Var.of_literal("xs")),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("length"))),
              ),
              None,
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
      name: Var.of_literal("map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      cons(
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("map")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("f")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("map"))),
              ),
              None,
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
      name: Var.of_literal("filter"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("filter")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                        cons(
                          var(Var.of_literal("x")),
                          ap(
                            Forward,
                            var(Var.of_literal("filter")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("f")),
                            ]),
                          ),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("filter")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("f")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("filter"))),
              ),
              None,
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
      name: Var.of_literal("fold_left"),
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
      ret: Typ.term_of(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("fold_left")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                  Pat.var(Var.of_literal("acc")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), var(Var.of_literal("acc"))),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      ap(
                        Forward,
                        var(Var.of_literal("fold_left")),
                        tuple([
                          var(Var.of_literal("xs")),
                          var(Var.of_literal("f")),
                          ap(
                            Forward,
                            var(Var.of_literal("f")),
                            tuple([
                              var(Var.of_literal("acc")),
                              var(Var.of_literal("x")),
                            ]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("fold_left"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix flat_map -> fun (xs, f) -> fold_left(xs, fun (acc,x) -> acc @ f(x), []))|},
      name: Var.of_literal("flat_map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), list(unknown(Internal)))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("flat_map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  var(Var.of_literal("fold_left")),
                  tuple([
                    var(Var.of_literal("xs")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("acc")),
                        Pat.var(Var.of_literal("x")),
                      ]),
                      Exp.list_concat(
                        var(Var.of_literal("acc")),
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                      ),
                      None,
                      None,
                    ),
                    list_lit([]),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("flat_map"))),
              ),
              None,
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
      name: Var.of_literal("zip"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(prod([unknown(Internal), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("zip")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      list_lit([]),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      list_lit([]),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      cons(
                        tuple([
                          var(Var.of_literal("x")),
                          var(Var.of_literal("y")),
                        ]),
                        ap(
                          Forward,
                          var(Var.of_literal("zip")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("ys")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("zip"))),
              ),
              None,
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
      name: Var.of_literal("unzip"),
      arg: List(prod([unknown(Internal), unknown(Internal)])),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("unzip")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([list_lit([]), list_lit([])]),
                    ),
                    (
                      Pat.cons(
                        Pat.tuple([
                          Pat.var(Var.of_literal("a")),
                          Pat.var(Var.of_literal("b")),
                        ]),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      let_(
                        Pat.tuple([
                          Pat.var(Var.of_literal("as")),
                          Pat.var(Var.of_literal("bs")),
                        ]),
                        ap(
                          Forward,
                          var(Var.of_literal("unzip")),
                          var(Var.of_literal("xs")),
                        ),
                        tuple([
                          cons(
                            var(Var.of_literal("a")),
                            var(Var.of_literal("as")),
                          ),
                          cons(
                            var(Var.of_literal("b")),
                            var(Var.of_literal("bs")),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("unzip"))),
              ),
              None,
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
      name: Var.of_literal("reverse"),
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("reverse")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      list_concat(
                        ap(
                          Forward,
                          var(Var.of_literal("reverse")),
                          var(Var.of_literal("xs")),
                        ),
                        list_lit([var(Var.of_literal("x"))]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("reverse"))),
              ),
              None,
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
      name: Var.of_literal("take"),
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("take")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("n")),
                ]),
                if_(
                  bin_op(
                    Int(LessThanOrEqual),
                    var(Var.of_literal("n")),
                    int(0),
                  ),
                  list_lit([]),
                  match(
                    var(Var.of_literal("xs")),
                    [
                      (Pat.list_lit([]), list_lit([])),
                      (
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        cons(
                          var(Var.of_literal("x")),
                          ap(
                            Forward,
                            var(Var.of_literal("take")),
                            tuple([
                              var(Var.of_literal("xs")),
                              bin_op(
                                Int(Minus),
                                var(Var.of_literal("n")),
                                int(1),
                              ),
                            ]),
                          ),
                        ),
                      ),
                    ],
                  ),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("take"))),
              ),
              None,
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
      name: Var.of_literal("drop"),
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("drop")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("n")),
                ]),
                if_(
                  bin_op(
                    Int(LessThanOrEqual),
                    var(Var.of_literal("n")),
                    int(0),
                  ),
                  var(Var.of_literal("xs")),
                  match(
                    var(Var.of_literal("xs")),
                    [
                      (Pat.list_lit([]), list_lit([])),
                      (
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("drop")),
                          tuple([
                            var(Var.of_literal("xs")),
                            bin_op(
                              Int(Minus),
                              var(Var.of_literal("n")),
                              int(1),
                            ),
                          ]),
                        ),
                      ),
                    ],
                  ),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("drop"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix range -> fun (start, end) -> if start > end then [] else start :: range(start + 1, end)|},
      name: Var.of_literal("range"),
      arg: Prod([Unlabeled(int()), Unlabeled(int())]),
      ret: List(int()),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("range")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("start")),
                  Pat.var(Var.of_literal("stop")),
                ]),
                if_(
                  bin_op(
                    Int(GreaterThan),
                    var(Var.of_literal("start")),
                    var(Var.of_literal("stop")),
                  ),
                  list_lit([]),
                  cons(
                    var(Var.of_literal("start")),
                    ap(
                      Forward,
                      var(Var.of_literal("range")),
                      tuple([
                        bin_op(
                          Int(Plus),
                          var(Var.of_literal("start")),
                          int(1),
                        ),
                        var(Var.of_literal("stop")),
                      ]),
                    ),
                  ),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("range"))),
              ),
              None,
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
      name: Var.of_literal("enumerate"),
      arg: List(unknown(Internal)),
      ret: List(prod([int(), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("enumerate")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("enumerate_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("index")),
                      ]),
                      match(
                        var(Var.of_literal("xs")),
                        [
                          (Pat.list_lit([]), list_lit([])),
                          (
                            Pat.cons(
                              Pat.var(Var.of_literal("x")),
                              Pat.var(Var.of_literal("xs")),
                            ),
                            cons(
                              tuple([
                                var(Var.of_literal("index")),
                                var(Var.of_literal("x")),
                              ]),
                              ap(
                                Forward,
                                var(Var.of_literal("enumerate_helper")),
                                tuple([
                                  var(Var.of_literal("xs")),
                                  bin_op(
                                    Int(Plus),
                                    var(Var.of_literal("index")),
                                    int(1),
                                  ),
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
                  tuple([var(Var.of_literal("xs")), int(0)]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("enumerate"))),
              ),
              None,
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
      name: Var.of_literal("any"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("any")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), bool(false)),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        bool(true),
                        ap(
                          Forward,
                          var(Var.of_literal("any")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("any"))),
              ),
              None,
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
      name: Var.of_literal("all"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("all")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), bool(true)),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("all")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                        bool(false),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("all"))),
              ),
              None,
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
      name: Var.of_literal("intersperse"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("intersperse")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("sep")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.list_lit([Pat.var(Var.of_literal("x"))]),
                      list_lit([var(Var.of_literal("x"))]),
                    ),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      cons(
                        var(Var.of_literal("x")),
                        cons(
                          var(Var.of_literal("sep")),
                          ap(
                            Forward,
                            var(Var.of_literal("intersperse")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("sep")),
                            ]),
                          ),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("intersperse"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix cons -> fun (x, xs) -> x :: xs|},
      name: Var.of_literal("cons"),
      arg:
        Prod([
          Unlabeled(unknown(Internal)),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("cons")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("x")),
                  Pat.var(Var.of_literal("xs")),
                ]),
                cons(var(Var.of_literal("x")), var(Var.of_literal("xs"))),
                None,
                Some(FnName.Recursive(Var.of_literal("cons"))),
              ),
              None,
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
      name: Var.of_literal("head"),
      arg: List(unknown(Internal)),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("head")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), undefined()),
                    (
                      Pat.cons(Pat.var(Var.of_literal("x")), Pat.wild()),
                      var(Var.of_literal("x")),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("head"))),
              ),
              None,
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
      name: Var.of_literal("tail"),
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("tail")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), undefined()),
                    (
                      Pat.cons(Pat.wild(), Pat.var(Var.of_literal("xs"))),
                      var(Var.of_literal("xs")),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("tail"))),
              ),
              None,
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
      name: Var.of_literal("is_empty"),
      arg: List(unknown(Internal)),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("is_empty")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), bool(true)),
                    (Pat.wild(), bool(false)),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("is_empty"))),
              ),
              None,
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
      name: Var.of_literal("nth"),
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("nth")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("n")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), undefined()),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("n")),
                          int(0),
                        ),
                        var(Var.of_literal("x")),
                        ap(
                          Forward,
                          var(Var.of_literal("nth")),
                          tuple([
                            var(Var.of_literal("xs")),
                            bin_op(
                              Int(Minus),
                              var(Var.of_literal("n")),
                              int(1),
                            ),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("nth"))),
              ),
              None,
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
      name: Var.of_literal("fold_right"),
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
            fix_f(
              Pat.var(Var.of_literal("fold_right")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                  Pat.var(Var.of_literal("acc")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), var(Var.of_literal("acc"))),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      ap(
                        Forward,
                        var(Var.of_literal("f")),
                        tuple([
                          var(Var.of_literal("x")),
                          ap(
                            Forward,
                            var(Var.of_literal("fold_right")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("f")),
                              var(Var.of_literal("acc")),
                            ]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("fold_right"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix append -> fun (xs, ys) -> xs @ ys|},
      name: Var.of_literal("append"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("append")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                ]),
                list_concat(
                  var(Var.of_literal("xs")),
                  var(Var.of_literal("ys")),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("append"))),
              ),
              None,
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
      name: Var.of_literal("concat"),
      arg: List(list(unknown(Internal))),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("concat")),
              fun_(
                Pat.var(Var.of_literal("xss")),
                match(
                  var(Var.of_literal("xss")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("xss")),
                      ),
                      list_concat(
                        var(Var.of_literal("xs")),
                        ap(
                          Forward,
                          var(Var.of_literal("concat")),
                          var(Var.of_literal("xss")),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("concat"))),
              ),
              None,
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
      name: Var.of_literal("mapi"),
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
            fix_f(
              Pat.var(Var.of_literal("mapi")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("mapi_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("f")),
                        Pat.var(Var.of_literal("i")),
                      ]),
                      match(
                        var(Var.of_literal("xs")),
                        [
                          (Pat.list_lit([]), list_lit([])),
                          (
                            Pat.cons(
                              Pat.var(Var.of_literal("x")),
                              Pat.var(Var.of_literal("xs")),
                            ),
                            cons(
                              ap(
                                Forward,
                                var(Var.of_literal("f")),
                                tuple([
                                  var(Var.of_literal("i")),
                                  var(Var.of_literal("x")),
                                ]),
                              ),
                              ap(
                                Forward,
                                var(Var.of_literal("mapi_helper")),
                                tuple([
                                  var(Var.of_literal("xs")),
                                  var(Var.of_literal("f")),
                                  bin_op(
                                    Int(Plus),
                                    var(Var.of_literal("i")),
                                    int(1),
                                  ),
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
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("f")),
                    int(0),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("mapi"))),
              ),
              None,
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
      name: Var.of_literal("filteri"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(prod([int(), unknown(Internal)]), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("filteri")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("filteri_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("f")),
                        Pat.var(Var.of_literal("i")),
                      ]),
                      match(
                        var(Var.of_literal("xs")),
                        [
                          (Pat.list_lit([]), list_lit([])),
                          (
                            Pat.cons(
                              Pat.var(Var.of_literal("x")),
                              Pat.var(Var.of_literal("xs")),
                            ),
                            if_(
                              ap(
                                Forward,
                                var(Var.of_literal("f")),
                                tuple([
                                  var(Var.of_literal("i")),
                                  var(Var.of_literal("x")),
                                ]),
                              ),
                              cons(
                                var(Var.of_literal("x")),
                                ap(
                                  Forward,
                                  var(Var.of_literal("filteri_helper")),
                                  tuple([
                                    var(Var.of_literal("xs")),
                                    var(Var.of_literal("f")),
                                    bin_op(
                                      Int(Plus),
                                      var(Var.of_literal("i")),
                                      int(1),
                                    ),
                                  ]),
                                ),
                              ),
                              ap(
                                Forward,
                                var(Var.of_literal("filteri_helper")),
                                tuple([
                                  var(Var.of_literal("xs")),
                                  var(Var.of_literal("f")),
                                  bin_op(
                                    Int(Plus),
                                    var(Var.of_literal("i")),
                                    int(1),
                                  ),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some(
                        FnName.Recursive(Var.of_literal("filteri_helper")),
                      ),
                    ),
                    None,
                  ),
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("f")),
                    int(0),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("filteri"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix mem -> fun (xs, x) -> any(xs, fun t -> x == t)|},
      name: Var.of_literal("mem"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("mem")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("x")),
                ]),
                ap(
                  Forward,
                  var(Var.of_literal("any")),
                  tuple([
                    var(Var.of_literal("xs")),
                    fun_(
                      Pat.var(Var.of_literal("t")),
                      bin_op(
                        Poly(Equals),
                        var(Var.of_literal("x")),
                        var(Var.of_literal("t")),
                      ),
                      None,
                      None,
                    ),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("mem"))),
              ),
              None,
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
      name: Var.of_literal("partition"),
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
            fix_f(
              Pat.var(Var.of_literal("partition")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([list_lit([]), list_lit([])]),
                    ),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      let_(
                        Pat.tuple([
                          Pat.var(Var.of_literal("trues")),
                          Pat.var(Var.of_literal("falses")),
                        ]),
                        ap(
                          Forward,
                          var(Var.of_literal("partition")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                        if_(
                          ap(
                            Forward,
                            var(Var.of_literal("pred")),
                            var(Var.of_literal("x")),
                          ),
                          tuple([
                            cons(
                              var(Var.of_literal("x")),
                              var(Var.of_literal("trues")),
                            ),
                            var(Var.of_literal("falses")),
                          ]),
                          tuple([
                            var(Var.of_literal("trues")),
                            cons(
                              var(Var.of_literal("x")),
                              var(Var.of_literal("falses")),
                            ),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("partition"))),
              ),
              None,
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
      name: Var.of_literal("rev_append"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("rev_append")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), var(Var.of_literal("ys"))),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      ap(
                        Forward,
                        var(Var.of_literal("rev_append")),
                        tuple([
                          var(Var.of_literal("xs")),
                          cons(
                            var(Var.of_literal("x")),
                            var(Var.of_literal("ys")),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("rev_append"))),
              ),
              None,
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
      name: Var.of_literal("fold_left2"),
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
            fix_f(
              Pat.var(Var.of_literal("fold_left2")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                  Pat.var(Var.of_literal("f")),
                  Pat.var(Var.of_literal("acc")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      var(Var.of_literal("acc")),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      var(Var.of_literal("acc")),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      ap(
                        Forward,
                        var(Var.of_literal("fold_left2")),
                        tuple([
                          var(Var.of_literal("xs")),
                          var(Var.of_literal("ys")),
                          var(Var.of_literal("f")),
                          ap(
                            Forward,
                            var(Var.of_literal("f")),
                            tuple([
                              var(Var.of_literal("acc")),
                              var(Var.of_literal("x")),
                              var(Var.of_literal("y")),
                            ]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("fold_left2"))),
              ),
              None,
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
      name: Var.of_literal("fold_right2"),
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
            fix_f(
              Pat.var(Var.of_literal("fold_right2")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                  Pat.var(Var.of_literal("f")),
                  Pat.var(Var.of_literal("acc")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      var(Var.of_literal("acc")),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      var(Var.of_literal("acc")),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      ap(
                        Forward,
                        var(Var.of_literal("f")),
                        tuple([
                          var(Var.of_literal("x")),
                          var(Var.of_literal("y")),
                          ap(
                            Forward,
                            var(Var.of_literal("fold_right2")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("ys")),
                              var(Var.of_literal("f")),
                              var(Var.of_literal("acc")),
                            ]),
                          ),
                        ]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("fold_right2"))),
              ),
              None,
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
      name: Var.of_literal("map2"),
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
            fix_f(
              Pat.var(Var.of_literal("map2")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
                  [
                    (
                      Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                      list_lit([]),
                    ),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      list_lit([]),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      cons(
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          tuple([
                            var(Var.of_literal("x")),
                            var(Var.of_literal("y")),
                          ]),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("map2")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("ys")),
                            var(Var.of_literal("f")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("map2"))),
              ),
              None,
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
      name: Var.of_literal("all2"),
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
            fix_f(
              Pat.var(Var.of_literal("all2")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
                  [
                    (Pat.tuple([Pat.list_lit([]), Pat.wild()]), bool(true)),
                    (
                      Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                      bool(true),
                    ),
                    (
                      Pat.tuple([
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          tuple([
                            var(Var.of_literal("x")),
                            var(Var.of_literal("y")),
                          ]),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("all2")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("ys")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                        bool(false),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("all2"))),
              ),
              None,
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
      name: Var.of_literal("any2"),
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
            fix_f(
              Pat.var(Var.of_literal("any2")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("ys")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("ys")),
                  ]),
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
                        Pat.cons(
                          Pat.var(Var.of_literal("x")),
                          Pat.var(Var.of_literal("xs")),
                        ),
                        Pat.cons(
                          Pat.var(Var.of_literal("y")),
                          Pat.var(Var.of_literal("ys")),
                        ),
                      ]),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          tuple([
                            var(Var.of_literal("x")),
                            var(Var.of_literal("y")),
                          ]),
                        ),
                        bool(true),
                        ap(
                          Forward,
                          var(Var.of_literal("any2")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("ys")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("any2"))),
              ),
              None,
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
      name: Var.of_literal("find"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("find")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), undefined()),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        var(Var.of_literal("x")),
                        ap(
                          Forward,
                          var(Var.of_literal("find")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("find"))),
              ),
              None,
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
      name: Var.of_literal("take_while"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("take_while")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        cons(
                          var(Var.of_literal("x")),
                          ap(
                            Forward,
                            var(Var.of_literal("take_while")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("pred")),
                            ]),
                          ),
                        ),
                        list_lit([]),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("take_while"))),
              ),
              None,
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
      name: Var.of_literal("drop_while"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("drop_while")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("drop_while")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                        cons(
                          var(Var.of_literal("x")),
                          var(Var.of_literal("xs")),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("drop_while"))),
              ),
              None,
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
      name: Var.of_literal("filter_map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("filter_map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      match(
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                        [
                          (
                            Option.pat_none,
                            ap(
                              Forward,
                              var(Var.of_literal("filter_map")),
                              tuple([
                                var(Var.of_literal("xs")),
                                var(Var.of_literal("f")),
                              ]),
                            ),
                          ),
                          (
                            Pat.ap(
                              Option.pat_some,
                              Pat.var(Var.of_literal("y")),
                            ),
                            cons(
                              var(Var.of_literal("y")),
                              ap(
                                Forward,
                                var(Var.of_literal("filter_map")),
                                tuple([
                                  var(Var.of_literal("xs")),
                                  var(Var.of_literal("f")),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("filter_map"))),
              ),
              None,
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
      name: Var.of_literal("nth_opt"),
      arg: Prod([Unlabeled(list(unknown(Internal))), Unlabeled(int())]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("nth_opt")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("n")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("n")),
                          int(0),
                        ),
                        ap(Forward, Option.some, var(Var.of_literal("x"))),
                        ap(
                          Forward,
                          var(Var.of_literal("nth_opt")),
                          tuple([
                            var(Var.of_literal("xs")),
                            bin_op(
                              Int(Minus),
                              var(Var.of_literal("n")),
                              int(1),
                            ),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("nth_opt"))),
              ),
              None,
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
      name: Var.of_literal("find_opt"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("find_opt")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("pred")),
                          var(Var.of_literal("x")),
                        ),
                        ap(Forward, Option.some, var(Var.of_literal("x"))),
                        ap(
                          Forward,
                          var(Var.of_literal("find_opt")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("pred")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("find_opt"))),
              ),
              None,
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
      name: Var.of_literal("find_index"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("find_index")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("pred")),
                ]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("find_index_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("pred")),
                        Pat.var(Var.of_literal("i")),
                      ]),
                      match(
                        var(Var.of_literal("xs")),
                        [
                          (Pat.list_lit([]), Option.none),
                          (
                            Pat.cons(
                              Pat.var(Var.of_literal("x")),
                              Pat.var(Var.of_literal("xs")),
                            ),
                            if_(
                              ap(
                                Forward,
                                var(Var.of_literal("pred")),
                                var(Var.of_literal("x")),
                              ),
                              ap(
                                Forward,
                                Option.some,
                                var(Var.of_literal("i")),
                              ),
                              ap(
                                Forward,
                                var(Var.of_literal("find_index_helper")),
                                tuple([
                                  var(Var.of_literal("xs")),
                                  var(Var.of_literal("pred")),
                                  bin_op(
                                    Int(Plus),
                                    var(Var.of_literal("i")),
                                    int(1),
                                  ),
                                ]),
                              ),
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some(
                        FnName.Recursive(
                          Var.of_literal("find_index_helper"),
                        ),
                      ),
                    ),
                    None,
                  ),
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("pred")),
                    int(0),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("find_index"))),
              ),
              None,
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
      name: Var.of_literal("find_map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("find_map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      match(
                        ap(
                          Forward,
                          var(Var.of_literal("f")),
                          var(Var.of_literal("x")),
                        ),
                        [
                          (
                            Option.pat_none,
                            ap(
                              Forward,
                              var(Var.of_literal("find_map")),
                              tuple([
                                var(Var.of_literal("xs")),
                                var(Var.of_literal("f")),
                              ]),
                            ),
                          ),
                          (
                            Pat.ap(
                              Option.pat_some,
                              Pat.var(Var.of_literal("y")),
                            ),
                            ap(
                              Forward,
                              Option.some,
                              var(Var.of_literal("y")),
                            ),
                          ),
                        ],
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("find_map"))),
              ),
              None,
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
      name: Var.of_literal("find_mapi"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(
            arrow(prod([int(), unknown(Internal)]), unknown(Internal)),
          ),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("find_mapi")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("find_mapi_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("xs")),
                        Pat.var(Var.of_literal("f")),
                        Pat.var(Var.of_literal("i")),
                      ]),
                      match(
                        var(Var.of_literal("xs")),
                        [
                          (Pat.list_lit([]), Option.none),
                          (
                            Pat.cons(
                              Pat.var(Var.of_literal("x")),
                              Pat.var(Var.of_literal("xs")),
                            ),
                            match(
                              ap(
                                Forward,
                                var(Var.of_literal("f")),
                                tuple([
                                  var(Var.of_literal("i")),
                                  var(Var.of_literal("x")),
                                ]),
                              ),
                              [
                                (
                                  Option.pat_none,
                                  ap(
                                    Forward,
                                    var(Var.of_literal("find_mapi_helper")),
                                    tuple([
                                      var(Var.of_literal("xs")),
                                      var(Var.of_literal("f")),
                                      bin_op(
                                        Int(Plus),
                                        var(Var.of_literal("i")),
                                        int(1),
                                      ),
                                    ]),
                                  ),
                                ),
                                (
                                  Pat.ap(
                                    Option.pat_some,
                                    Pat.var(Var.of_literal("y")),
                                  ),
                                  ap(
                                    Forward,
                                    Option.some,
                                    var(Var.of_literal("y")),
                                  ),
                                ),
                              ],
                            ),
                          ),
                        ],
                      ),
                      None,
                      Some(
                        FnName.Recursive(Var.of_literal("find_mapi_helper")),
                      ),
                    ),
                    None,
                  ),
                  tuple([
                    var(Var.of_literal("xs")),
                    var(Var.of_literal("f")),
                    int(0),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("find_mapi"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix init -> fun (n, f) -> init_helper(n, f, 0)
           fix init_helper -> fun (n, f, i) -> if i >= n then [] else f(i) :: init_helper(n, f, i + 1)
           end|},
      name: Var.of_literal("init"),
      arg:
        Prod([
          Unlabeled(int()),
          Unlabeled(arrow(int(), unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("init")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("n")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  fix_f(
                    Pat.var(Var.of_literal("init_helper")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("n")),
                        Pat.var(Var.of_literal("f")),
                        Pat.var(Var.of_literal("i")),
                      ]),
                      if_(
                        bin_op(
                          Int(GreaterThanOrEqual),
                          var(Var.of_literal("i")),
                          var(Var.of_literal("n")),
                        ),
                        list_lit([]),
                        cons(
                          ap(
                            Forward,
                            var(Var.of_literal("f")),
                            var(Var.of_literal("i")),
                          ),
                          ap(
                            Forward,
                            var(Var.of_literal("init_helper")),
                            tuple([
                              var(Var.of_literal("n")),
                              var(Var.of_literal("f")),
                              bin_op(
                                Int(Plus),
                                var(Var.of_literal("i")),
                                int(1),
                              ),
                            ]),
                          ),
                        ),
                      ),
                      None,
                      Some(FnName.Recursive(Var.of_literal("init_helper"))),
                    ),
                    None,
                  ),
                  tuple([
                    var(Var.of_literal("n")),
                    var(Var.of_literal("f")),
                    int(0),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("init"))),
              ),
              None,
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
      name: Var.of_literal("assoc"),
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("assoc")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("key")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), undefined()),
                    (
                      Pat.cons(
                        Pat.tuple([
                          Pat.var(Var.of_literal("k")),
                          Pat.var(Var.of_literal("v")),
                        ]),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("k")),
                          var(Var.of_literal("key")),
                        ),
                        var(Var.of_literal("v")),
                        ap(
                          Forward,
                          var(Var.of_literal("assoc")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("key")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("assoc"))),
              ),
              None,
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
      name: Var.of_literal("assoc_opt"),
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("assoc_opt")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("key")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(
                        Pat.tuple([
                          Pat.var(Var.of_literal("k")),
                          Pat.var(Var.of_literal("v")),
                        ]),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("k")),
                          var(Var.of_literal("key")),
                        ),
                        ap(Forward, Option.some, var(Var.of_literal("v"))),
                        ap(
                          Forward,
                          var(Var.of_literal("assoc_opt")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("key")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("assoc_opt"))),
              ),
              None,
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
      name: Var.of_literal("mem_assoc"),
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("mem_assoc")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("key")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), bool(false)),
                    (
                      Pat.cons(
                        Pat.tuple([
                          Pat.var(Var.of_literal("k")),
                          Pat.wild(),
                        ]),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("k")),
                          var(Var.of_literal("key")),
                        ),
                        bool(true),
                        ap(
                          Forward,
                          var(Var.of_literal("mem_assoc")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("key")),
                          ]),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("mem_assoc"))),
              ),
              None,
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
      name: Var.of_literal("remove_assoc"),
      arg:
        Prod([
          Unlabeled(list(prod([unknown(Internal), unknown(Internal)]))),
          Unlabeled(unknown(Internal)),
        ]),
      ret: List(prod([unknown(Internal), unknown(Internal)])),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("remove_assoc")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("key")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), list_lit([])),
                    (
                      Pat.cons(
                        Pat.tuple([
                          Pat.var(Var.of_literal("k")),
                          Pat.var(Var.of_literal("v")),
                        ]),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      if_(
                        bin_op(
                          Poly(Equals),
                          var(Var.of_literal("k")),
                          var(Var.of_literal("key")),
                        ),
                        ap(
                          Forward,
                          var(Var.of_literal("remove_assoc")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("key")),
                          ]),
                        ),
                        cons(
                          tuple([
                            var(Var.of_literal("k")),
                            var(Var.of_literal("v")),
                          ]),
                          ap(
                            Forward,
                            var(Var.of_literal("remove_assoc")),
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("key")),
                            ]),
                          ),
                        ),
                      ),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("remove_assoc"))),
              ),
              None,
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
               | Left(y) => (y :: lefts, rights)
               | Right(y) => (lefts, y :: rights)
             end
           end|},
      name: Var.of_literal("partition_map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("partition_map")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (
                      Pat.list_lit([]),
                      tuple([list_lit([]), list_lit([])]),
                    ),
                    (
                      Pat.cons(
                        Pat.var(Var.of_literal("x")),
                        Pat.var(Var.of_literal("xs")),
                      ),
                      let_(
                        Pat.tuple([
                          Pat.var(Var.of_literal("lefts")),
                          Pat.var(Var.of_literal("rights")),
                        ]),
                        ap(
                          Forward,
                          var(Var.of_literal("partition_map")),
                          tuple([
                            var(Var.of_literal("xs")),
                            var(Var.of_literal("f")),
                          ]),
                        ),
                        match(
                          ap(
                            Forward,
                            var(Var.of_literal("f")),
                            var(Var.of_literal("x")),
                          ),
                          [
                            (
                              Pat.ap(
                                Either.pat_left,
                                Pat.var(Var.of_literal("y")),
                              ),
                              tuple([
                                cons(
                                  var(Var.of_literal("y")),
                                  var(Var.of_literal("lefts")),
                                ),
                                var(Var.of_literal("rights")),
                              ]),
                            ),
                            (
                              Pat.ap(
                                Either.pat_right,
                                Pat.var(Var.of_literal("y")),
                              ),
                              tuple([
                                var(Var.of_literal("lefts")),
                                cons(
                                  var(Var.of_literal("y")),
                                  var(Var.of_literal("rights")),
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
                Some(FnName.Recursive(Var.of_literal("partition_map"))),
              ),
              None,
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
      name: Var.of_literal("sort"),
      arg:
        Prod([
          Unlabeled(
            arrow(prod([unknown(Internal), unknown(Internal)]), Ord.t),
          ),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("sort")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("cmp")),
                  Pat.var(Var.of_literal("xs")),
                ]),
                let_(
                  Pat.var(Var.of_literal("merge")),
                  fun_(
                    Pat.tuple([
                      Pat.var(Var.of_literal("cmp")),
                      Pat.var(Var.of_literal("xs")),
                      Pat.var(Var.of_literal("ys")),
                    ]),
                    let_(
                      Pat.var(Var.of_literal("go")),
                      fix_f(
                        Pat.var(Var.of_literal("go")),
                        fun_(
                          Pat.tuple([
                            Pat.var(Var.of_literal("xs")),
                            Pat.var(Var.of_literal("ys")),
                            Pat.var(Var.of_literal("acc")),
                          ]),
                          match(
                            tuple([
                              var(Var.of_literal("xs")),
                              var(Var.of_literal("ys")),
                            ]),
                            [
                              (
                                Pat.tuple([
                                  Pat.list_lit([]),
                                  Pat.list_lit([]),
                                ]),
                                ap(
                                  Forward,
                                  var(Var.of_literal("reverse")),
                                  var(Var.of_literal("acc")),
                                ),
                              ),
                              (
                                Pat.tuple([Pat.list_lit([]), Pat.wild()]),
                                ap(
                                  Forward,
                                  var(Var.of_literal("rev_append")),
                                  tuple([
                                    var(Var.of_literal("acc")),
                                    var(Var.of_literal("ys")),
                                  ]),
                                ),
                              ),
                              (
                                Pat.tuple([Pat.wild(), Pat.list_lit([])]),
                                ap(
                                  Forward,
                                  var(Var.of_literal("rev_append")),
                                  tuple([
                                    var(Var.of_literal("acc")),
                                    var(Var.of_literal("xs")),
                                  ]),
                                ),
                              ),
                              (
                                Pat.tuple([
                                  Pat.cons(
                                    Pat.var(Var.of_literal("x")),
                                    Pat.var(Var.of_literal("xs")),
                                  ),
                                  Pat.cons(
                                    Pat.var(Var.of_literal("y")),
                                    Pat.var(Var.of_literal("ys")),
                                  ),
                                ]),
                                match(
                                  ap(
                                    Forward,
                                    var(Var.of_literal("cmp")),
                                    tuple([
                                      var(Var.of_literal("x")),
                                      var(Var.of_literal("y")),
                                    ]),
                                  ),
                                  [
                                    (
                                      Ord.lt_pat,
                                      ap(
                                        Forward,
                                        var(Var.of_literal("go")),
                                        tuple([
                                          var(Var.of_literal("xs")),
                                          cons(
                                            var(Var.of_literal("y")),
                                            var(Var.of_literal("ys")),
                                          ),
                                          cons(
                                            var(Var.of_literal("x")),
                                            var(Var.of_literal("acc")),
                                          ),
                                        ]),
                                      ),
                                    ),
                                    (
                                      Ord.eq_pat,
                                      ap(
                                        Forward,
                                        var(Var.of_literal("go")),
                                        tuple([
                                          var(Var.of_literal("xs")),
                                          cons(
                                            var(Var.of_literal("y")),
                                            var(Var.of_literal("ys")),
                                          ),
                                          cons(
                                            var(Var.of_literal("x")),
                                            var(Var.of_literal("acc")),
                                          ),
                                        ]),
                                      ),
                                    ),
                                    (
                                      Ord.gt_pat,
                                      ap(
                                        Forward,
                                        var(Var.of_literal("go")),
                                        tuple([
                                          cons(
                                            var(Var.of_literal("x")),
                                            var(Var.of_literal("xs")),
                                          ),
                                          var(Var.of_literal("ys")),
                                          cons(
                                            var(Var.of_literal("y")),
                                            var(Var.of_literal("acc")),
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
                          Some(FnName.Recursive(Var.of_literal("go"))),
                        ),
                        None,
                      ),
                      ap(
                        Forward,
                        var(Var.of_literal("go")),
                        tuple([
                          var(Var.of_literal("xs")),
                          var(Var.of_literal("ys")),
                          list_lit([]),
                        ]),
                      ),
                    ),
                    None,
                    Some(FnName.Recursive(Var.of_literal("merge"))),
                  ),
                  let_(
                    Pat.var(Var.of_literal("split")),
                    fix_f(
                      Pat.var(Var.of_literal("split")),
                      fun_(
                        Pat.var(Var.of_literal("xs")),
                        match(
                          var(Var.of_literal("xs")),
                          [
                            (
                              Pat.list_lit([]),
                              tuple([list_lit([]), list_lit([])]),
                            ),
                            (
                              Pat.list_lit([Pat.var(Var.of_literal("x"))]),
                              tuple([
                                list_lit([var(Var.of_literal("x"))]),
                                list_lit([]),
                              ]),
                            ),
                            (
                              Pat.cons(
                                Pat.var(Var.of_literal("x")),
                                Pat.cons(
                                  Pat.var(Var.of_literal("y")),
                                  Pat.var(Var.of_literal("ys")),
                                ),
                              ),
                              let_(
                                Pat.tuple([
                                  Pat.var(Var.of_literal("xs")),
                                  Pat.var(Var.of_literal("ys")),
                                ]),
                                ap(
                                  Forward,
                                  var(Var.of_literal("split")),
                                  var(Var.of_literal("ys")),
                                ),
                                tuple([
                                  cons(
                                    var(Var.of_literal("x")),
                                    var(Var.of_literal("xs")),
                                  ),
                                  cons(
                                    var(Var.of_literal("y")),
                                    var(Var.of_literal("ys")),
                                  ),
                                ]),
                              ),
                            ),
                          ],
                        ),
                        None,
                        Some(FnName.Recursive(Var.of_literal("split"))),
                      ),
                      None,
                    ),
                    let_(
                      Pat.var(Var.of_literal("merge_sort")),
                      fix_f(
                        Pat.var(Var.of_literal("merge_sort")),
                        fun_(
                          Pat.var(Var.of_literal("xs")),
                          match(
                            var(Var.of_literal("xs")),
                            [
                              (Pat.list_lit([]), list_lit([])),
                              (
                                Pat.list_lit([Pat.var(Var.of_literal("x"))]),
                                list_lit([var(Var.of_literal("x"))]),
                              ),
                              (
                                Pat.wild(),
                                let_(
                                  Pat.tuple([
                                    Pat.var(Var.of_literal("left")),
                                    Pat.var(Var.of_literal("right")),
                                  ]),
                                  ap(
                                    Forward,
                                    var(Var.of_literal("split")),
                                    var(Var.of_literal("xs")),
                                  ),
                                  ap(
                                    Forward,
                                    var(Var.of_literal("merge")),
                                    tuple([
                                      var(Var.of_literal("cmp")),
                                      ap(
                                        Forward,
                                        var(Var.of_literal("merge_sort")),
                                        var(Var.of_literal("left")),
                                      ),
                                      ap(
                                        Forward,
                                        var(Var.of_literal("merge_sort")),
                                        var(Var.of_literal("right")),
                                      ),
                                    ]),
                                  ),
                                ),
                              ),
                            ],
                          ),
                          None,
                          Some(
                            FnName.Recursive(Var.of_literal("merge_sort")),
                          ),
                        ),
                        None,
                      ),
                      ap(
                        Forward,
                        var(Var.of_literal("merge_sort")),
                        var(Var.of_literal("xs")),
                      ),
                    ),
                  ),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("sort"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|fix slice -> fun (start, end, xs) -> take(drop(xs, start), end - start)|},
      name: Var.of_literal("slice"),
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
            fix_f(
              Pat.var(Var.of_literal("slice")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("start")),
                  Pat.var(Var.of_literal("stop")),
                  Pat.var(Var.of_literal("xs")),
                ]),
                ap(
                  Forward,
                  var(Var.of_literal("take")),
                  tuple([
                    ap(
                      Forward,
                      var(Var.of_literal("drop")),
                      tuple([
                        var(Var.of_literal("xs")),
                        var(Var.of_literal("start")),
                      ]),
                    ),
                    bin_op(
                      Int(Minus),
                      var(Var.of_literal("stop")),
                      var(Var.of_literal("start")),
                    ),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("slice"))),
              ),
              None,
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
      name: Var.of_literal("hd_opt"),
      arg: List(unknown(Internal)),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("hd_opt")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.var(Var.of_literal("x")), Pat.wild()),
                      ap(Forward, Option.some, var(Var.of_literal("x"))),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("hd_opt"))),
              ),
              None,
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
      name: Var.of_literal("tl_opt"),
      arg: List(unknown(Internal)),
      ret: Unknown(Internal),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("tl_opt")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                match(
                  var(Var.of_literal("xs")),
                  [
                    (Pat.list_lit([]), Option.none),
                    (
                      Pat.cons(Pat.wild(), Pat.var(Var.of_literal("xs"))),
                      ap(Forward, Option.some, var(Var.of_literal("xs"))),
                    ),
                  ],
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("tl_opt"))),
              ),
              None,
            )
          )
        );
      },
    },
    {
      str: {|any|}, //alias
      name: Var.of_literal("contains"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("any"))));
      },
    },
    {
      str: {|concat|}, //alias
      name: Var.of_literal("flatten"),
      arg: List(list(unknown(Internal))),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("concat"))));
      },
    },
    {
      str: {|reverse|}, //alias
      name: Var.of_literal("rev"),
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("reverse"))));
      },
    },
    {
      str: {|any|}, //alias
      name: Var.of_literal("exists"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("any"))));
      },
    },
    {
      str: {|all|}, //alias
      name: Var.of_literal("for_all"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), bool())),
        ]),
      ret: Atom(Bool),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("all"))));
      },
    },
    {
      str: {|any2|}, //alias
      name: Var.of_literal("exists2"),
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
        Fresh.(Exp.(var(Var.of_literal("any2"))));
      },
    },
    {
      str: {|all2|}, //alias
      name: Var.of_literal("for_all2"),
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
        Fresh.(Exp.(var(Var.of_literal("all2"))));
      },
    },
    {
      str: {|flat_map|}, //alias
      name: Var.of_literal("concat_map"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), list(unknown(Internal)))),
        ]),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("flat_map"))));
      },
    },
    {
      str: {|unzip|}, //alias
      name: Var.of_literal("split"),
      arg: List(prod([unknown(Internal), unknown(Internal)])),
      ret:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("unzip"))));
      },
    },
    {
      str: {|zip|}, //alias
      name: Var.of_literal("combine"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(list(unknown(Internal))),
        ]),
      ret: List(prod([unknown(Internal), unknown(Internal)])),
      imp: {
        Fresh.(Exp.(var(Var.of_literal("zip"))));
      },
    },
    {
      str: {|fix unique -> fun xs ->
              fold_left(xs, fun (seen, x) -> if mem(seen, x) then seen else seen @ [x], [])|},
      name: Var.of_literal("unique"),
      arg: List(unknown(Internal)),
      ret: List(unknown(Internal)),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("unique")),
              fun_(
                Pat.var(Var.of_literal("xs")),
                ap(
                  Forward,
                  var(Var.of_literal("fold_left")),
                  tuple([
                    var(Var.of_literal("xs")),
                    fun_(
                      Pat.tuple([
                        Pat.var(Var.of_literal("seen")),
                        Pat.var(Var.of_literal("x")),
                      ]),
                      if_(
                        ap(
                          Forward,
                          var(Var.of_literal("mem")),
                          tuple([
                            var(Var.of_literal("seen")),
                            var(Var.of_literal("x")),
                          ]),
                        ),
                        var(Var.of_literal("seen")),
                        ap(
                          Forward,
                          var(Var.of_literal("append")),
                          tuple([
                            var(Var.of_literal("seen")),
                            list_lit([var(Var.of_literal("x"))]),
                          ]),
                        ),
                      ),
                      None,
                      None,
                    ),
                    list_lit([]),
                  ]),
                ),
                None,
                None,
              ),
              None,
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
      name: Var.of_literal("pivot_table"),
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
            var(Var.of_literal("unique")),
            ap(
              Forward,
              var(Var.of_literal("map")),
              tuple([
                var(Var.of_literal("table")),
                var(Var.of_literal("index")),
              ]),
            ),
          );
        let new_cols =
          ap(
            Reverse,
            var(Var.of_literal("unique")),
            ap(
              Forward,
              var(Var.of_literal("map")),
              tuple([
                var(Var.of_literal("table")),
                var(Var.of_literal("new_col")),
              ]),
            ),
          );

        // filter(table, fun r -> index(r) == idx && new_col(r) == col)
        let filtered_values =
          ap(
            Forward,
            var(Var.of_literal("filter")),
            tuple([
              var(Var.of_literal("table")),
              fun_(
                Pat.var(Var.of_literal("r")),
                bin_op(
                  Bool(And),
                  bin_op(
                    Poly(Equals),
                    ap(
                      Forward,
                      var(Var.of_literal("index")),
                      var(Var.of_literal("r")),
                    ),
                    var(Var.of_literal("idx")),
                  ),
                  bin_op(
                    Poly(Equals),
                    ap(
                      Forward,
                      var(Var.of_literal("new_col")),
                      var(Var.of_literal("r")),
                    ),
                    var(Var.of_literal("col")),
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
            labeled(
              LabelName.of_literal("label"),
              var(Var.of_literal("col")),
            ),
            labeled(
              LabelName.of_literal("value"),
              ap(Forward, var(Var.of_literal("value")), filtered_values),
            ),
          ]);

        let from_lvs =
          ap(
            Reverse,
            var(Var.of_literal("from_lvs")),
            ap(
              Forward,
              var(Var.of_literal("map")),
              tuple([
                var(Var.of_literal("new_cols")),
                fun_(Pat.var(Var.of_literal("col")), lvs, None, None),
              ]),
            ),
          );

        let mapped =
          ap(
            Forward,
            var(Var.of_literal("map")),
            tuple([
              var(Var.of_literal("indices")),
              fun_(
                Pat.var(Var.of_literal("idx")),
                tuple_extension(
                  tuple_entries([
                    labeled(
                      LabelName.of_literal("index"),
                      var(Var.of_literal("idx")),
                    ),
                  ]),
                  from_lvs,
                ),
                None,
                None,
              ),
            ]),
          );

        let fn =
          fun_(
            Pat.tuple([
              Pat.var(Var.of_literal("table")),
              Pat.var(Var.of_literal("new_col")),
              Pat.var(Var.of_literal("index")),
              Pat.var(Var.of_literal("value")),
            ]),
            let_(
              Pat.var(Var.of_literal("indices")),
              indices,
              let_(Pat.var(Var.of_literal("new_cols")), new_cols, mapped),
            ),
            None,
            None,
          );
        fix_f(Pat.var(Var.of_literal("pivot_table")), fn, None);
      },
    },
    {
      str: {|fix group_on_key -> fun (xs, f) -> fold_left(xs, fun (acc, x) ->
        let update_groups = fix update_groups -> fun (acc, key, x) ->
          case acc
          | [] => [(key, [x])]
          | (k, g) :: acc => if k == key then (k, x :: g) :: acc else (k, g) :: update_groups(acc, key, x)
          end in update_groups(acc, f(x), x), [])|},
      name: Var.of_literal("group_on_key"),
      arg:
        Prod([
          Unlabeled(list(unknown(Internal))),
          Unlabeled(arrow(unknown(Internal), unknown(Internal))),
        ]),
      ret: List(prod([unknown(Internal), list(unknown(Internal))])),
      imp: {
        Fresh.(
          Exp.(
            fix_f(
              Pat.var(Var.of_literal("group_on_key")),
              fun_(
                Pat.tuple([
                  Pat.var(Var.of_literal("xs")),
                  Pat.var(Var.of_literal("f")),
                ]),
                ap(
                  Forward,
                  var(Var.of_literal("fold_left")),
                  tuple([
                    var(Var.of_literal("xs")),
                    let_(
                      Pat.var(Var.of_literal("update_groups")),
                      fix_f(
                        Pat.var(Var.of_literal("update_groups")),
                        fun_(
                          Pat.tuple([
                            Pat.var(Var.of_literal("acc")),
                            Pat.var(Var.of_literal("key")),
                            Pat.var(Var.of_literal("x")),
                          ]),
                          match(
                            var(Var.of_literal("acc")),
                            [
                              (
                                Pat.list_lit([]),
                                list_lit([
                                  tuple([
                                    var(Var.of_literal("key")),
                                    list_lit([var(Var.of_literal("x"))]),
                                  ]),
                                ]),
                              ),
                              (
                                Pat.cons(
                                  Pat.tuple([
                                    Pat.var(Var.of_literal("k")),
                                    Pat.var(Var.of_literal("g")),
                                  ]),
                                  Pat.var(Var.of_literal("acc_tail")),
                                ),
                                if_(
                                  bin_op(
                                    Poly(Equals),
                                    var(Var.of_literal("k")),
                                    var(Var.of_literal("key")),
                                  ),
                                  cons(
                                    tuple([
                                      var(Var.of_literal("k")),
                                      list_concat(
                                        var(Var.of_literal("g")),
                                        list_lit([
                                          var(Var.of_literal("x")),
                                        ]),
                                      ),
                                    ]),
                                    var(Var.of_literal("acc_tail")),
                                  ),
                                  cons(
                                    tuple([
                                      var(Var.of_literal("k")),
                                      var(Var.of_literal("g")),
                                    ]),
                                    ap(
                                      Forward,
                                      var(Var.of_literal("update_groups")),
                                      tuple([
                                        var(Var.of_literal("acc_tail")),
                                        var(Var.of_literal("key")),
                                        var(Var.of_literal("x")),
                                      ]),
                                    ),
                                  ),
                                ),
                              ),
                            ],
                          ),
                          None,
                          Some(
                            FnName.Recursive(
                              Var.of_literal("update_groups"),
                            ),
                          ),
                        ),
                        None,
                      ),
                      fun_(
                        Pat.tuple([
                          Pat.var(Var.of_literal("acc")),
                          Pat.var(Var.of_literal("x")),
                        ]),
                        ap(
                          Forward,
                          var(Var.of_literal("update_groups")),
                          tuple([
                            var(Var.of_literal("acc")),
                            ap(
                              Forward,
                              var(Var.of_literal("f")),
                              var(Var.of_literal("x")),
                            ),
                            var(Var.of_literal("x")),
                          ]),
                        ),
                        None,
                        None,
                      ),
                    ),
                    list_lit([]),
                  ]),
                ),
                None,
                Some(FnName.Recursive(Var.of_literal("group_on_key"))),
              ),
              None,
            )
          )
        );
      },
    },
  ]
  // De-alias all aliases
  |> Util.ListUtil.map_with_history((prev, curr) =>
       switch (curr.imp) {
       | {term: Var(v), _} =>
         switch (List.find(~f=b => Var.equal(b.name, v), prev)) {
         | Some(b: hazel_fn) => {
             ...curr,
             imp: b.imp,
           }
         | None => curr
         }
       | _ => curr
       }
     );
