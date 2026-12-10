open Alcotest;
open Test_ProofMap.Harness;

/* A small proof library: a Bool fold and its accumulator laws, where each
 * later lemma cites the earlier ones. */

let library = {|let foldl = fun (xs : [Bool], f, acc : Bool) ->
  case xs | [] => acc | x :: rest => foldl(rest, f, f(acc, x)) end in
let conj = fun (acc : Bool, x : Bool) -> acc && x in
theorem true_and = forall (p : Bool) -> (true && p) == p proof
  induction p
  | true => at true && true do step end;
    at true == true do step end
  | false => at true && false do step end;
    at false == false do step end
  end
in
theorem fold_conj_false = forall (xs : [Bool]) -> foldl(xs, conj, false) == false proof
  induction xs
  | [] => at foldl([], conj, false) do step end;
    at false == false do step end
  | h :: t => at foldl(h :: t, conj, false) do step end;
    at conj(false, h) do step end;
    at false && h do step end;
    at foldl(t, conj, false) do rewrite ih_t end end;
    at false == false do step end
  end
in
theorem fold_conj_acc = forall (b : Bool) -> forall (xs : [Bool]) ->
  foldl(xs, conj, b) == (b && foldl(xs, conj, true)) proof
  induction b
  | true => at true && foldl(xs, conj, true) do rewrite true_and end end;
    at foldl(xs, conj, true) == foldl(xs, conj, true) do rewrite refl end end
  | false => at foldl(xs, conj, false) do rewrite fold_conj_false end end;
    at false && foldl(xs, conj, true) do step end;
    at false == false do step end
  end
in
theorem fold_conj_cons = forall (h : Bool) -> forall (t : [Bool]) ->
  foldl(h :: t, conj, true) == (h && foldl(t, conj, true)) proof
  at foldl(h :: t, conj, true) do step end;
  at conj(true, h) do step end;
  at true && h do step end;
  at foldl(t, conj, h) do rewrite fold_conj_acc end end;
  induction h
  | true => at true && foldl(t, conj, true) do rewrite true_and end end;
    at true && foldl(t, conj, true) do rewrite true_and end end;
    at foldl(t, conj, true) == foldl(t, conj, true) do rewrite refl end end
  | false => at false && foldl(t, conj, true) do step end;
    at false && foldl(t, conj, true) do step end;
    at false == false do step end
  end
in
0|};

let proven = (name: string) =>
  test_case(
    name ++ " is proven",
    `Quick,
    () => {
      let (pm, proof) = run_named(name, library);
      check_proven(name, pm, proof);
    },
  );

let tests = (
  "ProofLibrary.ListFold",
  [
    proven("true_and"),
    proven("fold_conj_false"),
    proven("fold_conj_acc"),
    proven("fold_conj_cons"),
  ],
);
