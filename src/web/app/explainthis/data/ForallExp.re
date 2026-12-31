open Haz3lcore;
open Example;
open ExplainThisForm;

let forall = (~pat_id: Id.t, ~body_id: Id.t): group =>
  Simple.to_group({
    group_id: ForallExp,
    form_id: ForallExp,
    abstract:
      Simple.mk_2(~first=pat, ("p", pat_id), ("e_body", body_id), (p, body) =>
        [mk_forall([[space(), p, space()]]), space(), body]
      ),
    explanation:
      sprintf(
        "The forall expression asserts that for every value of the [*variables*](%s), the [*body*](%s) evaluates to true. This expression does not work at runtime (it would take forever if it did!), but is useful for specifying properties of functions and data types.",
        Id.to_string(pat_id),
        Id.to_string(body_id),
      ),
    examples: [],
  });
