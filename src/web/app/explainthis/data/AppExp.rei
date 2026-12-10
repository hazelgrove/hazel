let funapp_exp_ex: ExplainThisForm.example;
let conapp_exp_ex: ExplainThisForm.example;
let deferred_funapp_exp_ex: ExplainThisForm.example;
let funapp_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let funapp_exp_form: list(Haz3lcore.Piece.t);
let funapp_exp:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let exp_con: Haz3lcore.Piece.t;
let conapp_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let conapp_exp_form: list(Haz3lcore.Piece.t);
let conapp_exp:
  (~name: string, ~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  ExplainThisForm.form;
let exp_fun: Haz3lcore.Piece.t;
let exp_deferral: Haz3lcore.Piece.t;
let deferred_funapp_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~deferred_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let deferred_funapp_exp_comma: Haz3lcore.Piece.t;
let deferred_funapp_exp_form: list(Haz3lcore.Piece.t);
let deferred_funapp_exp:
  (
    ~x_id: Haz3lcore.Id.t,
    ~supplied_id: Haz3lcore.Id.t,
    ~deferred_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.form;
let funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let conaps:
  (~name: string, ~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let deferredaps:
  (
    ~x_id: Haz3lcore.Id.t,
    ~supplied_id: Haz3lcore.Id.t,
    ~deferred_id: Haz3lcore.Id.t
  ) =>
  ExplainThisForm.group;
let livelitapp_exp_ex: ExplainThisForm.example;
let exp_livelit: Haz3lcore.Piece.t;
let exp_arg: Haz3lcore.Piece.t;
let livelitapp_exp_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let livelitapp_exp:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let livelitaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
