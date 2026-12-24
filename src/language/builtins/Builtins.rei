let builtins: list(BuiltinsUtil.builtin);

/* The builtins defined as Hazel terms, in declaration order. Each may refer
   to the primitive builtins and to those before it. */
let hazel_fns: list(BuiltinsUtil.hazel_fn);

let ctx_init: option(Operators.mode) => Ctx.t;
let forms_init: BuiltinsUtil.forms;

exception HazelFnNotRecursiveFunction(Var.t);

/* `close_hazel_fns(env, fns)` is `env` extended with each of `fns`, with
   stable ids and closed over the names it refers to among `env` and those
   before it. Raises HazelFnNotRecursiveFunction if one is not an unclosed
   fixpoint. */
let close_hazel_fns:
  (Environment.t(Exp.t), list(BuiltinsUtil.hazel_fn)) =>
  Environment.t(Exp.t);

let env_init: Environment.t(Exp.t);
let closure_env: Environment.t(Exp.t);
