let builtins: list(BuiltinsUtil.builtin);
let ctx_entries: list(Ctx.entry);
let ctx_init: option(Operators.mode) => Ctx.t;
let forms_init: BuiltinsUtil.forms;
let env_init: Environment.t(Exp.t);
let closure_env: Environment.t(Exp.t);
