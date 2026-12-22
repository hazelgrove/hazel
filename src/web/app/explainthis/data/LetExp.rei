let let_base_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_base_exp_explanation:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  string;
let let_base_fun_exp_explanation:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  string;
let let_tuple_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_tuple_exp_explanation:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  string;
let lets_curried_funap:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_ids: list(Haz3lcore.Id.t),
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_emptyhole:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_multihole:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_wild:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_int:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~i: Bigint.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_sint:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~i: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_float:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~f: float,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_bool:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~b: bool,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_str:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~s: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_triv:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_listlit:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_listnil:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_cons:
  (
    ~def_id: Haz3lcore.Id.t,
    ~hd_id: Haz3lcore.Id.t,
    ~tl_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_var:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~name: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_tuple:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_tuple2:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_tuple3:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_ctr:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~name: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_conap:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_funap:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
