let e: Haz3lcore.Piece.t;
let bool_un_not: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let int_un_minus: (~exp_id: Haz3lcore.Id.t) => ExplainThisForm.group;
let int_plus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_minus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_times:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_power:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_divide:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_less_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_less_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_greater_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let int_greater_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_plus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_minus:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_times:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_power:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_divide:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_less_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_less_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_greater_than:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_greater_than_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let float_not_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let bool_and:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let bool_or:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let string_concat:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let poly_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
let poly_not_equal:
  (~left_id: Haz3lcore.Id.t, ~right_id: Haz3lcore.Id.t) =>
  ExplainThisForm.group;
