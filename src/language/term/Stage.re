open Util;

/* What the term types (Grammar.Make) vary by stage. Each type is a payload
   that only some stages have: what statics re-kinds or fills in (literal
   and operator kinds, a function's type and name, a constructor's type) and
   what only evaluation makes (builtins, dynamic errors, closures,
   environments, stepper residues). A stage leaves a payload out by making
   its type Nothing.t, which leaves the constructor carrying it out too. */
module type S = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type atom;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_un;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_bin;
  /* A builtin function's name */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type builtin;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type dyn_error;
  /* What a stepper residue does */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type residue_action;
  /* The name a function is shown with */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fn_name;
  /* A function's argument type */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fun_ty('typ);
  let map_fun_ty: ('a => 'b, fun_ty('a)) => fun_ty('b);
  let fold_fun_ty: (('a, 'acc) => 'acc, fun_ty('a), 'acc) => 'acc;
  /* A constructor's type */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ctr_ty('typ);
  let map_ctr_ty: ('a => 'b, ctr_ty('a)) => ctr_ty('b);
  /* A fixpoint's environment */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fix_env('exp);
  let map_fix_env: ('a => 'b, fix_env('a)) => fix_env('b);
  /* A closure's environment */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type closure_env('exp);
  let map_closure_env: ('a => 'b, closure_env('a)) => closure_env('b);
};

/* Every payload, as the term types had them before they were staged: one
   type for every stage. */
module Unified = {
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type atom = Atom.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_un = Operators.op_un;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_bin = Operators.op_bin;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type builtin = string;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type dyn_error = InvalidOperationError.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type residue_action = FilterAction.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fn_name = option(Var.t);

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fun_ty('typ) = option('typ);
  let map_fun_ty = (f, ty) => Option.map(ty, ~f);
  let fold_fun_ty = (f, ty, acc) =>
    Option.fold(ty, ~init=acc, ~f=(acc, ty) => f(ty, acc));

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ctr_ty('typ) = option(option('typ));
  let map_ctr_ty = (f, ty) => Option.map(ty, ~f=Option.map(~f));

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fix_env('exp) = option(Environment.t('exp));
  let map_fix_env = (f, env) => Option.map(env, ~f=Environment.map(f));

  [@deriving (sexp, yojson, eq)]
  type closure_env('exp) = Environment.t('exp);
  let pp_closure_env = (_, fmt, _) =>
    Format.pp_print_string(fmt, "<opaque>");
  let show_closure_env = (pp_exp, env) =>
    Format.asprintf("%a", pp_closure_env(pp_exp), env);
  let map_closure_env = Environment.map;
};
