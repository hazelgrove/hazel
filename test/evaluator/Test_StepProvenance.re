open Alcotest;
open Language;
open Transition;

/* Slice 1 of the observation-trace design (plans/observation-trace.md):
 * step provenance is declared, inertly, by classification over step_kind.
 * These tests pin the classification — in particular the kinds whose
 * rules can rebuild a redex under its own id (rewrap / Ascriptions'
 * fast_copy) and thereby CONTINUE an observation span (the delegation
 * law in Evaluator.eval_3_record_probe_sample). */

let provenance =
  testable(pp_provenance, (a: provenance, b) => Poly.equal(a, b));

let are = (expected, kinds, ()) =>
  List.iter(kinds, ~f=k =>
    check(provenance, show_step_kind(k), expected, provenance_of_kind(k))
  );

let tests = (
  "StepProvenance",
  [
    test_case(
      "Real computation steps are Proper",
      `Quick,
      are(
        Proper,
        [
          FunAp(["x"]),
          TypFunAp(["a"]),
          BuiltinAp("string_length"),
          LetBind(["x"]),
          TheoremBind(["p"]),
          CaseApply([]),
          Conditional(true),
          BinOp(Operators.Int(Operators.Plus)),
          Seq,
          VarLookup,
          FixUnwrap(["f"]),
        ],
      ),
    ),
    test_case(
      "Bookkeeping steps are Administrative and evaluate nothing again",
      `Quick,
      are(
        Administrative(Nothing),
        [
          WrapClosure,
          FixClosure,
          CompleteClosure,
          CompleteFilter,
          BuiltinWrap,
          RemoveParens,
          RemoveExplicitNonlabel,
        ],
      ),
    ),
    /* Any other rule that starts rebuilding redexes under preserved ids must
     * either join these two classes or stop preserving ids. */
    test_case(
      "An ascription rebuilds its redex",
      `Quick,
      are(Administrative(Redex), [Ascription]),
    ),
    test_case(
      "A call completed or cast rebuilds its redex, with its operands",
      `Quick,
      are(Administrative(Redex_and_operands), [DeferredAp, AscriptionAp]),
    ),
  ],
);
