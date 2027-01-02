open Haz3lcore;
open ExplainThisForm;
open Example;

let single = (~typ_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: UseExp,
  form_id: UseExp,
  abstract:
    Simple.mk_2(~first=typ, ("ty", typ_id), ("e_body", body_id), (p, body) =>
      [mk_use([[space(), p, space()]]), space(), body]
    ),
  explanation:
    sprintf(
      "Within the [*body*](%s), number literals and operations use [*type*](%s) by default. The type provided must be one of Int, SInt, Nat, or Float.",
      body_id |> Id.to_string,
      typ_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: UseExp1,
      term: mk_example("use SInt in 1 + 2"),
      message: {|
                The expression 1 + 2 is of type SInt (System Int).
                The use keyword is used to specify the type of number literals and operations.
                |},
    },
  ],
};
