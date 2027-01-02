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
};
let of_reports: (~descriptions: list(string)=?, list(TestMap.report)) => t;
let mk_results: (~descriptions: list(string)=?, TestMap.t) => t;
let result_summary_str:
  (
    ~n: int,
    ~p: int,
    ~q: int,
    ~n_str: string,
    ~ns_str: string,
    ~p_str: string,
    ~q_str: string,
    ~r_str: string
  ) =>
  string;
let test_summary_str: t => string;
