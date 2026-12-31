open Util;

[@deriving (show({ with_path: false }), sexp, yojson)]
type t = {
  test_map: list(TestMap.report),
  statuses: list(TestStatus.t),
  hints: list(option(string)),
  descriptions: list(string),
  total: int,
  passing: int,
  failing: int,
  unfinished: int,
  timed_out: int,
};

let mk_results = (~descriptions=[], tests: TestMap.t): t => {
  let test_map = TestMap.to_list(tests);
  let statuses =
    List.map(test_map, ~f=((_, reports)) => TestMap.joint_status(reports));
  let count = status => List.count(statuses, ~f=Poly.equal(status));
  {
    test_map,
    statuses,
    descriptions,
    hints: TestMap.hints(test_map),
    total: List.length(test_map),
    passing: count(Pass),
    failing: count(Fail),
    unfinished: count(Indet),
    timed_out: count(Timeout),
  };
};

let result_summary_str =
    (~n, ~p, ~q, ~n_str, ~ns_str, ~p_str, ~q_str, ~r_str): string => {
  let one_p = "one is " ++ p_str ++ " ";
  let one_q = "one is " ++ q_str ++ " ";
  let mny_p = sprintf("%d are %s ", p, p_str);
  let mny_q = sprintf("%d are %s ", q, q_str);
  let of_n = sprintf("Out of %d %s, ", n, ns_str);
  switch (n, p, q) {
  | (0, _, _) => "No " ++ ns_str ++ " available."
  | (_, 0, 0) => "All " ++ ns_str ++ " " ++ r_str ++ "! "
  | (n, _, c) when n == c => "All " ++ ns_str ++ " " ++ q_str ++ " "
  | (n, f, _) when n == f => "All " ++ ns_str ++ " " ++ p_str ++ " "
  | (1, 0, 1) => "One " ++ n_str ++ " " ++ q_str ++ " "
  | (1, 1, 0) => "One " ++ n_str ++ " " ++ p_str ++ " "
  | (2, 1, 1) =>
    "One " ++ n_str ++ " " ++ p_str ++ " and one " ++ q_str ++ " "
  | (_, 0, 1) => of_n ++ one_q
  | (_, 1, 0) => of_n ++ one_p
  | (_, 1, 1) => of_n ++ one_p ++ "and " ++ one_q
  | (_, 1, _) => of_n ++ one_p ++ "and " ++ mny_q
  | (_, _, 1) => of_n ++ mny_p ++ "and " ++ one_q
  | (_, 0, _) => of_n ++ mny_q
  | (_, _, 0) => of_n ++ mny_p
  | (_, _, _) => of_n ++ mny_p ++ "and " ++ mny_q
  };
};

let test_summary_str = (~passing="passing", test_results: t): string =>
  if (test_results.timed_out > 0) {
    [
      (test_results.passing, passing),
      (test_results.failing, "failing"),
      (test_results.unfinished, "indeterminate"),
      (test_results.timed_out, "timed out"),
    ]
    |> List.filter_map(~f=((count, label)) =>
         count == 0 ? None : Some(sprintf("%d %s", count, label))
       )
    |> String.concat(~sep=", ");
  } else {
    result_summary_str(
      ~n=test_results.total,
      ~p=test_results.failing,
      ~q=test_results.unfinished,
      ~n_str="test",
      ~ns_str="tests",
      ~p_str="failing",
      ~q_str="indeterminate",
      ~r_str=passing,
    );
  };
