open Haz3lcore;
open ExplainThisForm;
open Example;

let single = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
  group_id: FixExp(Base),
  form_id: FixExp(Base),
  abstract:
    Simple.mk_2(~first=pat, ("p", pat_id), ("e_body", body_id), (p, body) =>
      [mk_fix([[space(), p, space()]]), space(), body]
    ),
  explanation:
    sprintf(
      "Recursively replaces all occurrences of the [*pattern*](%s) inside the [*body*](%s) with the entire fixpoint itself, effectively creating an infinite expression. Unless [*body*](%s) is a function, it is likely to evaluate forever.",
      pat_id |> Id.to_string,
      body_id |> Id.to_string,
      body_id |> Id.to_string,
    ),
  examples: [
    {
      sub_id: Fix2,
      term:
        mk_example(
          "(fix f -> fun x -> \nif x == 0 then \n0 \nelse \nf(x-1) + 2\n) (5)",
        ),
      message: {|
             A recursive function that doubles a given number.
              |},
    },
  ],
};
