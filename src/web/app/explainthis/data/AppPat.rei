let pat_con: Haz3lcore.Piece.t;
let conapp_pat_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let conapp_pat_form: list(Haz3lcore.Piece.t);
let conapp_pat:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let pat_fun: Haz3lcore.Piece.t;
let pat_arg: Haz3lcore.Piece.t;
let funapp_pat_coloring_ids:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) =>
  list((Haz3lcore.Id.t, Haz3lcore.Id.t));
let funapp_pat_form: list(Haz3lcore.Piece.t);
let funapp_pat:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.form;
let curried_args_phrase: list(Haz3lcore.Id.t) => string;
let curried_funapp_pat:
  (~x_id: Haz3lcore.Id.t, ~arg_ids: list(Haz3lcore.Id.t)) =>
  ExplainThisForm.form;
let curried_funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_ids: list(Haz3lcore.Id.t)) =>
  ExplainThisForm.group;
let conaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let funaps:
  (~x_id: Haz3lcore.Id.t, ~arg_id: Haz3lcore.Id.t) => ExplainThisForm.group;
