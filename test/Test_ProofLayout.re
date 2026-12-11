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
    ~name="a parenthesized proof keeps its `;`",
    ~input="theorem t = 1 == 1 proof (forall x => step); step in t",
    ~expected={|theorem t = 1 == 1 proof
  (forall x => step);
  step
in
t|},
    (),
  ),
];

let tests = [("ProofLayout.Forms", form_tests)];
