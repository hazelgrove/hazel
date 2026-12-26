/* Builtin definitions and the initial environments for Hazel programs. */

let builtins: list(BuiltinsUtil.builtin);

/* The builtins defined as Hazel terms, in declaration order. Each may refer
   to the primitive builtins and to those before it. */
let hazel_fns: list(BuiltinsUtil.hazel_fn);

let ctx_init: option(Operators.mode) => Ctx.t;
let forms_init: BuiltinsUtil.forms;

/* The local engine for standalone callers, or the selected worker on the page. */
let env_for_evaluator: unit => Environment.t(Exp.t);
