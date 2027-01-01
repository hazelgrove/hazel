type member = {
  label: Label.t,
  name: string,
  value: bool,
  type_: option(Typ.t),
  constructor: option(ConstructorStaticsHelpers.qualified),
  missing: bool,
};

type selection = {
  names: list(string),
  members: list(member),
  errors: list(list(Mark.t)),
  receiver_error: list(Mark.t),
};

let read: (~ctx: Ctx.t, Info.exp, list(Label.t)) => selection;

let definition: (Exp.t, member) => Exp.t;

let aliases: (~source_ctx: Ctx.t, Ctx.t, member) => Ctx.t;

let warnings: (list(member), CoCtx.t, StaticsBase.Map.t) => StaticsBase.Map.t;
