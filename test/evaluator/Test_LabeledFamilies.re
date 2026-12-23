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
  ],
);
