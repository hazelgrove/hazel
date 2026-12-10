let let_base_ex: ExplainThisForm.example;
let let_wild_ex: ExplainThisForm.example;
let let_sint_ex: ExplainThisForm.example;
let let_int_ex: ExplainThisForm.example;
let let_float_ex: ExplainThisForm.example;
let let_bool_ex: ExplainThisForm.example;
let let_str_ex: ExplainThisForm.example;
let let_triv_ex: ExplainThisForm.example;
let let_listlit_ex: ExplainThisForm.example;
let let_listnil_ex: ExplainThisForm.example;
let let_cons_hd_ex: ExplainThisForm.example;
let let_cons_snd_ex: ExplainThisForm.example;
let let_var_ex: ExplainThisForm.example;
let let_tuple2_ex: ExplainThisForm.example;
let let_tuple3_ex: ExplainThisForm.example;
let let_ctr_ex: ExplainThisForm.example;
let let_conap_ex: ExplainThisForm.example;
let let_funap_ex: ExplainThisForm.example;
let pat_def_body_let_exp_coloring_ids:
  (
    Haz3lcore.Id.t,
    Haz3lcore.Id.t,
    Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let pat_def_let_exp_coloring_ids:
  (
    Haz3lcore.Id.t,
    Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_base_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_base_exp_id: ExplainThisForm.form_id;
let let_base_exp_form: list(Haz3lcore.Piece.t);
let let_base_exp_explanation:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => string;
let let_base_exp:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let let_empty_hole_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_empty_hole_exp_id: ExplainThisForm.form_id;
let let_empty_hole_exp_form: list(Haz3lcore.Piece.t);
let let_empty_hole_exp_expandable: Haz3lcore.Piece.piece;
let let_empty_hole_exp:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let let_multi_hole_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_multi_hole_exp_id: ExplainThisForm.form_id;
let let_multi_hole_exp_form: list(Haz3lcore.Piece.t);
let let_multi_hole_exp:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let let_wild_exp_coloring_ids:
  (~def_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_wild_exp_id: ExplainThisForm.form_id;
let let_wild_exp_pat: Haz3lcore.Piece.t;
let let_wild_exp_form: list(Haz3lcore.Piece.t);
let let_wild_exp:
  (~def_id: Haz3lcore.Id.t, ~body_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let let_int_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_int_exp_id: ExplainThisForm.form_id;
let let_int_exp_form: list(Haz3lcore.Piece.t);
let let_int_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~i: Bigint.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_sint_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_sint_exp_id: ExplainThisForm.form_id;
let let_sint_exp_form: list(Haz3lcore.Piece.t);
let let_sint_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~i: int,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_float_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_float_exp_id: ExplainThisForm.form_id;
let let_float_exp_form: list(Haz3lcore.Piece.t);
let let_float_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~f: float,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_bool_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_bool_exp_id: ExplainThisForm.form_id;
let let_bool_exp_form: list(Haz3lcore.Piece.t);
let let_bool_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~b: bool,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_str_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_str_exp_id: ExplainThisForm.form_id;
let let_str_exp_form: list(Haz3lcore.Piece.t);
let let_str_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~s: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_triv_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_triv_exp_id: ExplainThisForm.form_id;
let let_triv_exp_form: list(Haz3lcore.Piece.t);
let let_triv_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let let_listlit_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_listlit_exp_id: ExplainThisForm.form_id;
let let_listlit_exp_form: list(Haz3lcore.Piece.t);
let let_listlit_exp:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.form;
let let_listnil_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_listnil_exp_id: ExplainThisForm.form_id;
let let_listnil_exp_form: list(Haz3lcore.Piece.t);
let let_listnil_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let pat_hd: Haz3lcore.Piece.t;
let pat_tl: Haz3lcore.Piece.t;
let let_cons_exp_coloring_ids:
  (~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_cons_exp_id: ExplainThisForm.form_id;
let let_cons_exp_cons: Haz3lcore.Piece.t;
let let_cons_exp_form: list(Haz3lcore.Piece.t);
let let_cons_exp:
  (~def_id: Haz3lcore.Id.t, ~hd_id: Haz3lcore.Id.t, ~tl_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let let_var_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_var_exp_id: ExplainThisForm.form_id;
let let_var_exp_form: list(Haz3lcore.Piece.t);
let let_var_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~name: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let comma: Haz3lcore.Piece.t;
let let_tuple_exp_coloring_ids:
  (~pat_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_tuple_exp_id: ExplainThisForm.form_id;
let let_tuple_exp_form: list(Haz3lcore.Piece.t);
let let_tuple_exp_explanation:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t, ~n: int) => string;
let let_tuple_exp:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.form;
let let_tuple2_exp_coloring_ids:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_tuple2_exp_id: ExplainThisForm.form_id;
let let_tuple2_exp_comma: Haz3lcore.Piece.t;
let let_tuple2_exp_form: list(Haz3lcore.Piece.t);
let let_tuple2_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let pat1: Haz3lcore.Piece.t;
let pat2: Haz3lcore.Piece.t;
let pat3: Haz3lcore.Piece.t;
let let_tuple3_exp_coloring_ids:
  (
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_tuple3_exp_id: ExplainThisForm.form_id;
let let_tuple3_exp_comma: Haz3lcore.Piece.t;
let let_tuple3_exp_form: list(Haz3lcore.Piece.t);
let let_tuple3_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let p: Haz3lcore.Piece.t;
let exp_body: Haz3lcore.Piece.t;
let let_ctr_exp_coloring_ids:
  (
    ~pat_id: Haz3lcore.Id.t,
    ~def_id: Haz3lcore.Id.t,
    ~body_id: Haz3lcore.Id.t
  ) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_ctr_exp_id: ExplainThisForm.form_id;
let let_ctr_exp_form: list(Haz3lcore.Piece.t);
let let_ctr_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~name: string,
    ~body_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let pat_con: Haz3lcore.Piece.t;
let let_conap_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_conap_exp_id: ExplainThisForm.form_id;
let let_conap_exp_ap: Haz3lcore.Piece.t;
let let_conap_exp_form: list(Haz3lcore.Piece.t);
let let_conap_exp:
  (~def_id: Haz3lcore.Id.t, ~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let pat_fun: Haz3lcore.Piece.t;
let pat_arg: Haz3lcore.Piece.t;
let exp_def: Haz3lcore.Piece.t;
let let_funap_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t, ~def_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let let_funap_exp_id: ExplainThisForm.form_id;
let let_funap_exp_ap: Haz3lcore.Piece.t;
let let_funap_exp_form: list(Haz3lcore.Piece.t);
let let_funap_exp:
  (~def_id: Haz3lcore.Id.t, ~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let let_curried_funap_ex: ExplainThisForm.example;
let let_curried_funap_exp:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_ids: list(Haz3lcore.Id.t)
  ) =>
  ExplainThisForm.form;
let lets_curried_funap:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_ids: list(Haz3lcore.Id.t),
    ~pat_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_emptyhole:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let lets_multihole:
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t) => ExplainThisForm.group;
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
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t, ~n: int) =>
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
    ~pat_id: Haz3lcore.Id.t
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
  (~def_id: Haz3lcore.Id.t, ~pat_id: Haz3lcore.Id.t, ~n: int) =>
  ExplainThisForm.group;
let lets_tuple2:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int
  ) =>
  ExplainThisForm.group;
let lets_tuple3:
  (
    ~def_id: Haz3lcore.Id.t,
    ~pat1_id: Haz3lcore.Id.t,
    ~pat2_id: Haz3lcore.Id.t,
    ~pat3_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t,
    ~n: int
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
    ~pat_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let lets_funap:
  (
    ~def_id: Haz3lcore.Id.t,
    ~x_id: Haz3lcore.Id.t,
    ~arg_id: Haz3lcore.Id.t,
    ~pat_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
