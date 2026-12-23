/* hazel-jit: an elaborated Hazel term compiled to JavaScript, for livelits' views and updates (^ticket(694)) */

/* A form the compiler does not compile; the caller runs the interpreter instead */
exception Unsupported(string);
let unsupported: string => 'a;

/* The runtime ($R) compiled code calls, as JS source */
module Runtime: {
  let source: string;
};

/* A number small enough to be a JS number exactly */
let safe_int: Bigint.t => bool;
/* A tuple label as a JS property key, and back */
let label_key: string => string;
let label_of_key: string => string;
let is_nonlabel: Exp.t => bool;

/* What compiling a term gives: the JS source, and what the way back needs (HazelJitValue.of_js) */
type compiled = {
  src: string,
  ctors: Stdlib.Hashtbl.t(string, option(Typ.t)),
  aliases: Stdlib.Hashtbl.t(string, Typ.t),
  funs: Stdlib.Hashtbl.t(int, (Exp.t, list(string))),
};

let compile_full: (~env: Environment.t(Exp.t), Exp.t) => compiled;
let compile: (~env: Environment.t(Exp.t), Exp.t) => string;
/* The same, or the reason it is not compiled */
let try_compile:
  (~env: Environment.t(Exp.t), Exp.t) => result(string, string);
