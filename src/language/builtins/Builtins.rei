/* Builtin definitions and the initial environments for Hazel programs. */

let builtins: list(BuiltinsUtil.builtin);
let ctx_init: option(Operators.mode) => Ctx.t;
let forms_init: BuiltinsUtil.forms;
let env_init: Environment.t(Exp.t);
let closure_env: Environment.t(Exp.t);
let builtin_names_in: Exp.t => list(Var.t);
let env_for: Exp.t => Environment.t(Exp.t);
