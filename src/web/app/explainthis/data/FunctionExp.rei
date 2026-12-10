let basic_fun_ex: ExplainThisForm.example;
let wild_fun_ex: ExplainThisForm.example;
let intlit_fun_ex: ExplainThisForm.example;
let sintlit_fun_ex: ExplainThisForm.example;
let floatlit_fun_ex: ExplainThisForm.example;
let boollit_fun_ex: ExplainThisForm.example;
let strlit_fun_ex: ExplainThisForm.example;
let triv_fun_ex: ExplainThisForm.example;
let listnil_fun_ex: ExplainThisForm.example;
let listlit_fun_ex: ExplainThisForm.example;
let cons_hd_fun_ex: ExplainThisForm.example;
let cons_snd_fun_ex: ExplainThisForm.example;
let var_incr_fun_ex: ExplainThisForm.example;
let var_and_fun_ex: ExplainThisForm.example;
let tuple2_fun_ex: ExplainThisForm.example;
let tuple3_fun_ex: ExplainThisForm.example;
let tuplabel_fun_ex: ExplainThisForm.example;
let ctr_fun_ex: ExplainThisForm.example;
let ap_fun_ex: ExplainThisForm.example;
let pat_body_function_exp_coloring_ids:
  (
    Haz3lcore.Id.t,
    Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_exp_id: ExplainThisForm.form_id;
let function_exp_form: list(Haz3lcore.Piece.t);
let function_exp_explanation:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => string;
let function_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_empty_hole_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_empty_hole_exp_id: ExplainThisForm.form_id;
let function_empty_hole_exp_form: list(Haz3lcore.Piece.t);
let function_empty_hole_exp_expandable: Haz3lcore.Piece.piece;
let function_empty_hole_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_multi_hole_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_multi_hole_exp_id: ExplainThisForm.form_id;
let function_multi_hole_exp_form: list(Haz3lcore.Piece.t);
let function_multi_hole_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_wild_exp_coloring_ids:
  (~body_id: Haz3lcore.Id.t) => list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_wild_exp_id: ExplainThisForm.form_id;
let function_wild_exp_form: list(Haz3lcore.Piece.t);
let function_wild_exp: (~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_intlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_intlit_exp_id: ExplainThisForm.form_id;
let function_intlit_exp_form: list(Haz3lcore.Piece.t);
let function_intlit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: Bigint.t) =>
  ExplainThisForm.form;
let function_sintlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_sintlit_exp_id: ExplainThisForm.form_id;
let function_sintlit_exp_form: list(Haz3lcore.Piece.t);
let function_sintlit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: int) =>
  ExplainThisForm.form;
let function_floatlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_floatlit_exp_id: ExplainThisForm.form_id;
let function_floatlit_exp_form: list(Haz3lcore.Piece.t);
let function_floatlit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~f: float) =>
  ExplainThisForm.form;
let function_boollit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_boollit_exp_id: ExplainThisForm.form_id;
let function_boollit_exp_form: list(Haz3lcore.Piece.t);
let function_boollit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~b: bool) =>
  ExplainThisForm.form;
let function_strlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_strlit_exp_id: ExplainThisForm.form_id;
let function_strlit_exp_form: list(Haz3lcore.Piece.t);
let function_strlit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~s: string) =>
  ExplainThisForm.form;
let function_triv_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_triv_exp_id: ExplainThisForm.form_id;
let function_triv_exp_form: list(Haz3lcore.Piece.t);
let function_triv_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_listnil_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_listnil_exp_id: ExplainThisForm.form_id;
let function_listnil_exp_form: list(Haz3lcore.Piece.t);
let function_listnil_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let function_listlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_listlit_exp_id: ExplainThisForm.form_id;
let function_listlit_exp_form: list(Haz3lcore.Piece.t);
let function_listlit_exp_expandable: Haz3lcore.Piece.t;
let function_listlit_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.form;
let pat_hd: Haz3lcore.Piece.t;
let pat_tl: Haz3lcore.Piece.t;
let function_cons_exp_coloring_ids:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_cons_exp_id: ExplainThisForm.form_id;
let function_cons_exp_cons: Haz3lcore.Piece.t;
let function_cons_exp_form: list(Haz3lcore.Piece.t);
let function_cons_exp:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let function_var_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_var_exp_id: ExplainThisForm.form_id;
let function_var_exp_form: list(Haz3lcore.Piece.t);
let function_var_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~name: string) =>
  ExplainThisForm.form;
let lp': Haz3lcore.Piece.t;
let exp': Haz3lcore.Piece.t;
let label: Haz3lcore.Piece.t;
let pat': Haz3lcore.Piece.t;
let function_labeled_exp_coloring_ids:
  (
    ~label_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_labeled_exp_id: ExplainThisForm.form_id;
let function_labeled_exp_form: list(Haz3lcore.Piece.t);
let function_labeled_exp:
  (
    ~label_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let comma: Haz3lcore.Piece.t;
let function_tuple_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_tuple_exp_id: ExplainThisForm.form_id;
let function_tuple_exp_form: list(Haz3lcore.Piece.t);
let function_tuple_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.form;
let function_tuple2_exp_coloring_ids:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_tuple2_exp_id: ExplainThisForm.form_id;
let function_tuple2_exp_comma: Haz3lcore.Piece.t;
let function_tuple2_exp_form: list(Haz3lcore.Piece.t);
let function_tuple2_exp:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let pat1: Haz3lcore.Piece.t;
let pat2: Haz3lcore.Piece.t;
let pat3: Haz3lcore.Piece.t;
let function_tuple3_exp_coloring_ids:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_tuple3_exp_id: ExplainThisForm.form_id;
let function_tuple3_exp_comma: Haz3lcore.Piece.t;
let function_tuple3_exp_form: list(Haz3lcore.Piece.t);
let function_tuple3_exp:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let p: Haz3lcore.Piece.t;
let function_ctr_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_ctr_exp_id: ExplainThisForm.form_id;
let function_ctr_exp_form: list(Haz3lcore.Piece.t);
let function_ctr_exp:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~name: string) =>
  ExplainThisForm.form;
let pat_con: Haz3lcore.Piece.t;
let pat_arg: Haz3lcore.Piece.t;
let e: Haz3lcore.Piece.t;
let function_ap_exp_coloring_ids:
  (
    ~con_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let function_ap_exp_id: ExplainThisForm.form_id;
let function_ap_exp_ap: Haz3lcore.Piece.t;
let function_ap_exp_form: list(Haz3lcore.Piece.t);
let function_ap_exp:
  (
    ~con_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let functions_empty_hole:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_multi_hole:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_wild:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let functions_int:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: Bigint.t) =>
  ExplainThisForm.group;
let functions_sint:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~i: int) =>
  ExplainThisForm.group;
let functions_float:
  (~pat_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t, ~f: float) =>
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
