open Util;

/* A JoinList is the list it stands for, whichever side of a join is longer. */
let tests = (
  "JoinList",
  [
    QCheck_alcotest.to_alcotest(
      QCheck.Test.make(
        ~name="append and add_last give what `@` gives",
        ~count=500,
        QCheck.(triple(list_small(int), list_small(int), int)),
        ((first, last, x)) => {
          let same = List.equal(Int.equal);
          let joined =
            JoinList.(add_last(append(of_list(first), of_list(last)), x));
          let expected = first @ last @ [x];
          same(JoinList.to_list(joined), expected)
          && same(JoinList.to_list_rev(joined), List.rev(expected))
          && same(
               JoinList.(
                 to_list(
                   t_of_sexp(int_of_sexp, sexp_of_t(sexp_of_int, joined)),
                 )
               ),
               expected,
             );
        },
      ),
    ),
  ],
);
