/* How theorems and their proofs are laid out by the pretty printer. */

let layout = Test_PrettyPrint.test_format_seg;

let form_tests = [
  layout(
    ~name="a short proof stays on the theorem's line",
    ~input="theorem t = 1 == 1 proof step in t",
    ~expected={|theorem t = 1 == 1 proof step in
t|},
    (),
  ),
  layout(
    ~name="an unwritten proof stays on the theorem's line",
    ~input="theorem t = 1 == 1 proof ? in t",
    ~expected={|theorem t = 1 == 1 proof ? in
t|},
    (),
  ),
  layout(
    ~name="several steps go one per line, between `proof` and `in`",
    ~input="theorem t = 1 == 1 proof at 1 do step end; step in t",
    ~expected={|theorem t = 1 == 1 proof
  at 1 do step end;
  step
in
t|},
    (),
  ),
  layout(
    ~name="one step too long for the theorem's line goes below it",
    ~width=40,
    ~input=
      "theorem t = f(1) + g(2) == 3 proof at f(1) + g(2) do step end in t",
    ~expected=
      {|theorem t = f(1) + g(2) == 3 proof
  at f(1) + g(2) do step end
in
t|},
    (),
  ),
  layout(
    ~name="a statement too long for its line breaks as a let's would",
    ~width=40,
    ~input=
      "theorem t = some_function(1) + another(2) == the_result(3) proof step in t",
    ~expected=
      {|theorem t =
  some_function(1) + another(2)
  == the_result(3)
proof
  step
in
t|},
    (),
  ),
  layout(
    ~name=
      "a quantified statement keeps its first binder on the theorem's line",
    ~width=50,
    ~input=
      "theorem t = forall x: Int -> forall y: Int -> x + y == y + x proof step in t",
    ~expected=
      {|theorem t = forall x : Int ->
  forall y : Int -> x + y == y + x
proof
  step
in
t|},
    (),
  ),
  layout(
    ~name="a focus with several steps is a block",
    ~input=
      "theorem t = 1 == 1 proof at (2 + 3) * 2 do at 2 + 3 do step end; step end; step in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  at (2 + 3) * 2 do
    at 2 + 3 do step end;
    step
  end;
  step
in
t|},
    (),
  ),
  layout(
    ~name="a focus on a metavariable selector",
    ~input=
      "theorem t = 1 == 1 proof at $e([]) index 1 do step end; at $e(a, h) do step; step end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  at $e([]) index 1 do step end;
  at $e(a, h) do
    step;
    step
  end
in
t|},
    (),
  ),
  layout(
    ~name="a focus with one step too long for its line is a block",
    ~width=50,
    ~input=
      "theorem t = 1 == 1 proof at a_long_function(x, y + 1) do rewrite a_long_lemma with n = f(1, 2) end end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  at a_long_function(x, y + 1) do
    rewrite a_long_lemma with n = f(1, 2) end
  end
in
t|},
    (),
  ),
  layout(
    ~name="a wrapping form with a short body stays on one line",
    ~input=
      "theorem t = forall n: Int -> n == n proof forall n => rewrite refl end in t",
    ~expected=
      {|theorem t = forall n : Int -> n == n proof forall n => rewrite refl end in
t|},
    (),
  ),
  layout(
    ~name="a wrapping form's steps are indented below it, as a fun's body is",
    ~input=
      "theorem t = 1 == 1 proof forall n => at n + 0 do algebra n end end; rewrite refl end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  forall n =>
    at n + 0 do algebra n end end;
    rewrite refl end
in
t|},
    (),
  ),
  layout(
    ~name="a wrapping form after other steps takes the steps after it",
    ~input="theorem t = 1 == 1 proof step; forall x => step; step in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  step;
  forall x =>
    step;
    step
in
t|},
    (),
  ),
  layout(
    ~name="a wrapping form with an unwritten body leaves it a line",
    ~input="theorem t = 1 == 1 proof forall n => ? in t",
    ~expected={|theorem t = 1 == 1 proof
  forall n =>
    ?
in
t|},
    (),
  ),
  layout(
    ~name="a have's proof is a block, closed by `=>`",
    ~input=
      "theorem t = 1 == 1 proof assume h = p => have hq = q proof at q do rewrite h end end; step => rewrite refl end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  assume h = p =>
    have hq = q proof
      at q do rewrite h end end;
      step
    =>
      rewrite refl end
in
t|},
    (),
  ),
  layout(
    ~name="a have with a one-step proof keeps it on its line",
    ~input=
      "theorem t = 1 == 1 proof have hq = q proof step => step; rewrite refl end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  have hq = q proof step =>
    step;
    rewrite refl end
in
t|},
    (),
  ),
  layout(
    ~name="induction is laid out as case is",
    ~input=
      "theorem t = 1 == 1 proof induction xs | [] => step | y :: t => at rev(y :: t) do rewrite rev_cons end end; rewrite refl end end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  induction xs
  | [] => step
  | y :: t =>
    at rev(y :: t) do rewrite rev_cons end end;
    rewrite refl end
  end
in
t|},
    (),
  ),
  layout(
    ~name="cases with one short case still gives it a line",
    ~input="theorem t = 1 == 1 proof cases f(b) | true => step end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  cases f(b)
  | true => step
  end
in
t|},
    (),
  ),
  layout(
    ~name="an induction inside a case of another",
    ~input=
      "theorem t = 1 == 1 proof induction xs | [] => induction ys | [] => step | z :: zs => step; step end | y :: t => step end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  induction xs
  | [] =>
    induction ys
    | [] => step
    | z :: zs =>
      step;
      step
    end
  | y :: t => step
  end
in
t|},
    (),
  ),
  layout(
    ~name="a wrapped induction, its cases wrapped in turn",
    ~input=
      "theorem t = 1 == 1 proof generalize acc => induction xs | [] => forall acc => step; step | y :: t => forall acc => step end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  generalize acc =>
    induction xs
    | [] =>
      forall acc =>
        step;
        step
    | y :: t => forall acc => step
    end
in
t|},
    (),
  ),
  layout(
    ~name="a citation too long for its line breaks before its keywords",
    ~width=30,
    ~input=
      "theorem t = 1 == 1 proof rewrite a_long_lemma_name with n = some_function(1, 2) end in t",
    ~expected=
      {|theorem t = 1 == 1 proof
  rewrite a_long_lemma_name
  with n
  = some_function(1, 2)
  end
in
t|},
    (),
  ),
  layout(
    ~name="a parenthesized proof keeps its `;`",
    ~input="theorem t = 1 == 1 proof (forall x => step); step in t",
    ~expected={|theorem t = 1 == 1 proof
  (forall x => step);
  step
in
t|},
    (),
  ),
  layout(
    ~name="a theorem in an indented position",
    ~input=
      "let f = fun x -> theorem t = 1 == 1 proof at 1 do step end; step in t in f",
    ~expected=
      {|let f = fun x ->
  theorem t = 1 == 1 proof
    at 1 do step end;
    step
  in
  t in
f|},
    (),
  ),
];

let tests = [("ProofLayout.Forms", form_tests)];
