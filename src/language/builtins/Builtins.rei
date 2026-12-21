/* Every builtin is built once, at startup, and shared after that. */
let fn_of: BuiltinFun.t => BuiltinsUtil.fn;
let builtins: list(BuiltinsUtil.builtin);
let ctx_init: option(Operators.mode) => Ctx.t;
let env_init: Environment.t(Exp.t);
let closure_env: Environment.t(Exp.t);
