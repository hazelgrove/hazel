/* Builtin definitions and the initial environments for Hazel programs. */

/* Every builtin is built once, at startup, and shared after that. */
let fn_of: BuiltinFun.t => BuiltinsUtil.fn;
let builtins: list(BuiltinsUtil.builtin);

/* The builtins defined as Hazel terms, in declaration order. Each may refer
   to the primitive builtins and to those before it. */
let hazel_fns: list(BuiltinsUtil.hazel_fn);

let ctx_init: option(Operators.mode) => Ctx.t;
let env_init: Environment.t(Exp.t);
