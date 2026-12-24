/* Labeled tuples where types are parameterized: as arguments, under a `poly`,
   and as recursive families of one label, checked, and run with casts through
   `?`. */
let evaluates_to = Test_Statics_EmbeddedTypes.evaluates_to;
let one_error = Test_Statics_RecursiveLabels.one_error;

let pair = "type Pair(s, t) = (fst=s, snd=t) in ";
let opt = "type O(a) = + N + S(a) in ";
let stream = "type S(t) = (h=(t, [S(t)])) in ";

let tests = (
  "LabeledFamilies",
  [
    evaluates_to(
      "an argument gives a tuple its labels",
      "2",
      pair ++ "let p : Pair((x=Int, y=Int), Bool) = ((1, 2), true) in p.fst.y",
    ),
    evaluates_to(
      "and another order, through ?",
      "((x=1, y=2), true)",
      "type Pair(s, t) = (s, t) in let p : Pair((x=Int, y=Int), Bool) = (((y=2, x=1), true) : ?) in p",
    ),
    evaluates_to(
      "a constructor's payload is an argument with labels",
      "(1, true)",
      opt
      ++ "let o : O((x=Int, y=Bool)) = S((1, true)) in case o | S((y=b, x=n)) => (n, b) | N => (0, false) end",
    ),
    evaluates_to(
      "and is cast to another order, through ?",
      "(y=true, x=1)",
      opt
      ++ "let o : ? = S((x=1, y=true)) in let q : O((y=Bool, x=Int)) = o in case q | S(r) => r | N => (y=false, x=0) end",
    ),
    evaluates_to(
      "a poly over a labeled tuple",
      "true",
      "let f : poly t -> (a=t, b=Int) -> t = typfun t -> fun (a=x, b=y) -> x in f@<Bool>((b=1, a=true))",
    ),
    evaluates_to(
      "a poly cast to another, through ?, at a labeled tuple",
      "3",
      "let f : poly t -> (a=t, b=Int) -> t = typfun t -> fun r -> r.a in let g : ? = f in let h : poly u -> (a=u, b=Int) -> u = g in h@<(x=Int)>((a=(x=3), b=1)).x",
    ),
    evaluates_to(
      "a value is lifted into the one label a poly asks for",
      "5",
      "let f : poly t -> (a=t) -> t = typfun t -> fun r -> r.a in f@<Int>(5)",
    ),
    evaluates_to(
      "a value and a pattern are lifted into a family of one label",
      "3",
      "type F(t) = (x=t) in let f : F(Int) -> Int = fun n -> n.x in let g : F(Int) -> Int = fun (x=n) -> f(n) in g(3)",
    ),
    evaluates_to(
      "a recursive family of one label, from argument to argument through ?",
      "(1, [(h=(2, []))])",
      stream
      ++ "let u : ? = (h=(1, [(h=(2, []))])) in let s : S(Int) = u in let v : S(?) = s in let w : S(Int) = v in w.h",
    ),
    one_error(
      "into which no value is lifted",
      stream ++ "let s : S(Int) = (1, []) in 0",
    ),
    one_error(
      "a tuple with another label is not lifted into a family of one label",
      "type F(t) = (x=t) in let v : F((y=Int)) = (y=1) in 0",
    ),
    evaluates_to(
      "but a variable is",
      "(x=(y=1))",
      "type F(t) = (x=t) in let u = (y=1) in let v : F((y=Int)) = u in v",
    ),
    evaluates_to(
      "a rule for another label is not for the payload",
      "2",
      opt
      ++ "let o : ? = S((b=1)) in case o | S((a=x)) => x | S((b=x)) => x + 1 | _ => 0 end",
    ),
    evaluates_to(
      "the rest of a partial application keeps the labels of an argument",
      "1",
      "type P(s, t) = (a=s, b=t) in let f : P(Int, Bool) -> Int = fun (a=x, b=y) -> x in f(b=_, a=_)(a=1, b=true)",
    ),
    evaluates_to(
      "and those of a poly",
      "(x=1)",
      "let f = typfun t -> fun (a=x : t, b=y : Int) -> x in f@<(x=Int)>(_, 2)(a=(x=1))",
    ),
    evaluates_to(
      "a constructor is lifted into a tuple of one label, through ?",
      "1",
      opt
      ++ "let v : ? = S in let w : (a=(x=Int) -> O((x=Int))) = v in case w.a(1) | S(r) => r.x | N => 0 end",
    ),
    evaluates_to(
      "and a builtin",
      "1",
      "let v : ? = abs_int in let w : (a=Int -> Int) = v in w.a(-1)",
    ),
    Alcotest.test_case(
      "a constructor function cast to a label hole stays stuck",
      `Quick,
      () => {
        let check_stuck = (label, program) => {
          let exp = Test_Statics_Prelude.parse_exp(program);
          let (info_map, elab) =
            Language.Statics.mk(
              Language.CoreSettings.on,
              Language.Builtins.ctx_init(Some(Int)),
              exp,
            );
          Alcotest.(
            check(
              list(string),
              label ++ ": no static errors",
              [],
              Haz3lcore.ErrorPrint.all(info_map),
            )
          );
          let (res, _) =
            Language.Evaluator.evaluate(
              ~env=Language.Builtins.env_init,
              elab,
            );
          let has_asc = ref(false);
          let _ =
            Language.Exp.map_term(
              ~f_exp=
                (continue, e) => {
                  switch (Language.Exp.term_of(e)) {
                  | Asc(_) => has_asc := true
                  | _ => ()
                  };
                  continue(e);
                },
              res,
            );
          Alcotest.(
            check(
              bool,
              label ++ ": cast on label hole must not be dropped",
              true,
              has_asc^,
            )
          );
        };
        check_stuck(
          "monomorphic constructor function",
          opt
          ++ "let f : (a=Int) -> O((a=Int)) = S in "
          ++ "let u : ? = f in "
          ++ "let g : (?=Int) -> O((?=Int)) = u in "
          ++ "let v : ? = g in v((a=1))",
        );
        check_stuck(
          "polymorphic constructor function",
          "type Box(T) = + Box(a=T) in "
          ++ "let f : poly T -> (a=T) -> Box(T) = Box in "
          ++ "let u : ? = f in "
          ++ "let g : poly T -> (?=T) -> Box(T) = u in "
          ++ "let v : ? = g in v@<Int>((a=1))",
        );
      },
    ),
    Alcotest.test_case(
      "constructor equality with a label hole stays stuck",
      `Quick,
      () => {
        let program =
          opt
          ++ "let a : O((a=Int)) = N in "
          ++ "let b : O((?=Int)) = N in "
          ++ "(a : ?) == (b : ?)";
        let exp = Test_Statics_Prelude.parse_exp(program);
        let (info_map, elab) =
          Language.Statics.mk(
            Language.CoreSettings.on,
            Language.Builtins.ctx_init(Some(Int)),
            exp,
          );
        Alcotest.(
          check(
            list(string),
            "no static errors",
            [],
            Haz3lcore.ErrorPrint.all(info_map),
          )
        );
        let (res, _) =
          Language.Evaluator.evaluate(~env=Language.Builtins.env_init, elab);
        let is_bool_atom =
          switch (Language.Exp.strip_wrappers(res).term) {
          | Atom(Bool(_)) => true
          | _ => false
          };
        Alcotest.(
          check(
            bool,
            "equality across label hole must stay stuck",
            false,
            is_bool_atom,
          )
        );
      },
    ),
  ],
);
