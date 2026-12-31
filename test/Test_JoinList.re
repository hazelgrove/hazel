open Util;

/* A JoinList is the list it stands for, whichever side of a join is longer. */
let tests = (
  "JoinList",
  QuickAndSlow.law(
    ~quick=50,
    ~count=500,
    "append, add_last, map and fold_rev match list operations",
    QCheck.(triple(list_small(int), list_small(int), int)),
    ((first, last, x)) => {
      let same = List.equal(Int.equal);
      let joined =
        JoinList.(add_last(append(of_list(first), of_list(last)), x));
      let expected = first @ last @ [x];
      same(JoinList.to_list(joined), expected)
      && same(JoinList.to_list_rev(joined), List.rev(expected))
      && same(
           JoinList.fold_rev(joined, ~init=[], ~f=(acc, y) => [y, ...acc]),
           expected,
         )
      && same(
           JoinList.(to_list(map(joined, ~f=y => y + 1))),
           List.map(expected, ~f=y => y + 1),
         )
      && same(
           JoinList.(
             to_list(t_of_sexp(int_of_sexp, sexp_of_t(sexp_of_int, joined)))
           ),
           expected,
         )
      && same(
           JoinList.(
             to_list(
               t_of_yojson(
                 int_of_yojson,
                 yojson_of_t(yojson_of_int, joined),
               ),
             )
           ),
           expected,
         );
    },
  ),
);
