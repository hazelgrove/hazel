open Haz3lcore;
open ExplainThisForm;
open Example;

let single = (~pat_id: Id.t, ~body_id: Id.t): Simple.t => {
  /* (B) You'll need to add new cases to ExplainThisForm.re for the new form
   * to represent a group_id and form_id. This Simple style is specialized
   * to singleton groups. In general, the group_id needs to be unique, and
   * form_ids need to be unique within a group. These ids are used to track
   * ExplainThis persistent state. */
  group_id: FixExp(Base),
  form_id: FixExp(Base),
  /* (C) The abstract field defines an abstract example illustrating the
   * new form. You'll need to provide pairs associating any representative
   * subterms of the exemplar (e.g. "e_arg" and "e_fun" below) with the
   * concrete subterms of the term the user has selected (here, arg_id
   * and fn_id). You'll then need a function to construct a segment
   * representing your abstract. This is done in this indirect way so
   * as to associate representative and concrete subterms ids for
   * syntax highlighting purposes. */
  abstract: {
    let (p, e) = (pat("p"), exp("e"));
    (
      [mk_fix([[space(), p, space()]]), space(), e],
      [(Piece.id(p), pat_id), (Piece.id(e), body_id)],
    );
  },
  /* (D) The explanation which will appear in the sidebar below the abstract */
  explanation:
    sprintf(
      "Recursively replaces all occurences of the [*pattern*](%s) inside the [*body*](%s) with the entire fixpoint itself, effectively creating an infinite expression. Unless [*body*](%s) is a function, it is likely to evaluate forever.",
      pat_id |> Id.to_string,
      body_id |> Id.to_string,
      body_id |> Id.to_string,
    ),
  /* (E) Additional more concrete examples and associated explanations */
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
