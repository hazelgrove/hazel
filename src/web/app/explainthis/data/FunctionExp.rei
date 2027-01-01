let function_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_exp_explanation:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => string;
let functions_empty_hole:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_multi_hole:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_base:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_wild:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_int:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: string) =>
  ExplainThisForm.group;
let functions_sint:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: string) =>
  ExplainThisForm.group;
let functions_float:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~f: string) =>
  ExplainThisForm.group;
let functions_bool:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~b: bool) =>
  ExplainThisForm.group;
let functions_str:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~s: string) =>
  ExplainThisForm.group;
let functions_triv:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_listnil:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_listlit:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let functions_cons:
  (
    ~hd_id: Haz3lcore.Id.t,
    ~tl_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let functions_var:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~name: string) =>
  ExplainThisForm.group;
let functions_tuplabel:
  (
    ~label_id: Haz3lcore.Id.t,
    ~label_pat_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let functions_tuple:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let functions_tuple2:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
let functions_tuple3:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
let functions_ctr:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~name: string) =>
  ExplainThisForm.group;
let functions_ap:
  (
    ~con_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
