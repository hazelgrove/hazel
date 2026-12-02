open Util;

/* What the term types (Grammar.Make) vary by stage. Each type is a payload
   that only some stages have: what statics re-kinds or fills in (literal
   and operator kinds, a function's type and name, a constructor's type) and
   what only evaluation makes (builtins, dynamic errors, closures,
   environments, stepper residues). A stage leaves a payload out by making
   its type Nothing.t, which leaves the constructor carrying it out too. */
module type S = {
  /* What a term's tag has beyond its ids and spelling */
  module Tag: IdTag.Stage;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type atom;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_un;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_bin;
  /* A literal and an operator as one of the kinds every stage's are among:
     what the term classes the inspector shows, and the printer, read */
  let internal_atom: atom => Atom.t;
  let internal_op_un: op_un => Operators.op_un;
  let internal_op_bin: op_bin => Operators.op_bin;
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
  /* The type an ascription or a type application carries. A stage's types
     are its terms' types: written ones ('typ, the stage's typ_t('ann)), or
     computed ones, which are TyBase.t('ann, 'exp) and hold the stage's own
     expressions (the stage's exp_t('ann)) in proof types. */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ty('ann, 'typ, 'exp);
  let map_ty:
    ('ann => 'ann2, 'typ => 'typ2, 'exp => 'exp2, ty('ann, 'typ, 'exp)) =>
    ty('ann2, 'typ2, 'exp2);
  let fold_ty:
    (
      ('ann, 'acc) => 'acc,
      ('typ, 'acc) => 'acc,
      ('exp, 'acc) => 'acc,
      ty('ann, 'typ, 'exp),
      'acc
    ) =>
    'acc;
  /* A function's type, once statics knows it */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fun_ty('ann, 'typ, 'exp);
  let map_fun_ty:
    ('ann => 'ann2, 'typ => 'typ2, 'exp => 'exp2, fun_ty('ann, 'typ, 'exp)) =>
    fun_ty('ann2, 'typ2, 'exp2);
  let fold_fun_ty:
    (
      ('ann, 'acc) => 'acc,
      ('typ, 'acc) => 'acc,
      ('exp, 'acc) => 'acc,
      fun_ty('ann, 'typ, 'exp),
      'acc
    ) =>
    'acc;
  /* A constructor's type */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ctr_ty('ann, 'typ, 'exp);
  let map_ctr_ty:
    ('ann => 'ann2, 'typ => 'typ2, 'exp => 'exp2, ctr_ty('ann, 'typ, 'exp)) =>
    ctr_ty('ann2, 'typ2, 'exp2);
  /* A fixpoint's environment */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fix_env('exp);
  let map_fix_env: ('a => 'b, fix_env('a)) => fix_env('b);
  /* A closure's environment */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type closure_env('exp);
  let map_closure_env: ('a => 'b, closure_env('a)) => closure_env('b);
  /* An expression's or pattern's variable */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type var;
  let var_name: var => Var.t;
  /* An application's argument */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ap_arg('exp);
  let map_ap_arg: ('a => 'b, ap_arg('a)) => ap_arg('b);
  let fold_ap_arg: (('exp, 'acc) => 'acc, ap_arg('exp), 'acc) => 'acc;
  let ap_arg_exp: ap_arg('exp) => 'exp;
};

/* A payload a stage does not have: Nothing.t, with the functions the
   derivers expect of a type. */
module Absent = {
  type t = Nothing.t;
  let pp = (_: Format.formatter, n: t) => Nothing.unreachable_code(n);
  let show = (n: t) => Nothing.unreachable_code(n);
  let equal = (n: t, _: t) => Nothing.unreachable_code(n);
  let sexp_of_t = Nothing.sexp_of_t;
  let t_of_sexp = Nothing.t_of_sexp;
  let yojson_of_t = (n: t) => Nothing.unreachable_code(n);
  let t_of_yojson = (json: Yojson.Safe.t): t =>
    raise(
      Ppx_yojson_conv_lib.Yojson_conv.Of_yojson_error(
        Failure("a stage without this payload"),
        json,
      ),
    );
};

/* The terms statics elaborates and the evaluator runs: literals and
   operators of every kind, types computed, builtins, dynamic errors,
   closures and stepper residues. */
module Internal = {
  module Tag = IdTag.InternalStage;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type atom = Atom.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_un = Operators.op_un;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_bin = Operators.op_bin;
  let internal_atom = Fn.id;
  let internal_op_un = Fn.id;
  let internal_op_bin = Fn.id;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type builtin = string;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type dyn_error = InvalidOperationError.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type residue_action = FilterAction.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fn_name = option(FnName.t);

  /* An elaborated term's types are computed ones */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ty('ann, 'typ, 'exp) = TyBase.t('ann, 'exp);
  let map_ty = (f_ann, _, f_exp, ty) => TyBase.map(f_ann, f_exp, ty);
  let fold_ty = (_, _, f_exp, ty, acc) => TyBase.fold_exps(f_exp, ty, acc);

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fun_ty('ann, 'typ, 'exp) = option(TyBase.t('ann, 'exp));
  let map_fun_ty = (f_ann, _, f_exp, ty) =>
    Option.map(ty, ~f=TyBase.map(f_ann, f_exp));
  let fold_fun_ty = (_, _, f_exp, ty, acc) =>
    Option.fold(ty, ~init=acc, ~f=(acc, ty) =>
      TyBase.fold_exps(f_exp, ty, acc)
    );

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ctr_ty('ann, 'typ, 'exp) = option(option(TyBase.t('ann, 'exp)));
  let map_ctr_ty = (f_ann, _, f_exp, ty) =>
    Option.map(ty, ~f=Option.map(~f=TyBase.map(f_ann, f_exp)));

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

  /* Any variable's name: elaboration binds a module as a capitalized
     variable */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type var = Var.t;
  let var_name = Fn.id;

  /* Any expression: an evaluated application's argument is whatever was
     substituted there */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ap_arg('exp) = 'exp;
  let map_ap_arg = (f, e) => f(e);
  let fold_ap_arg = (f, e, acc) => f(e, acc);
  let ap_arg_exp = Fn.id;
};

/* The terms MakeTerm and the parsers build: what a user writes. Literals
   and operators have only their written kinds; a function has no type or
   name and a constructor no type until statics gives them one; a fixpoint
   has no environment yet; builtins, dynamic errors, closures and stepper
   residues exist only during evaluation. */
module Syntax = {
  module Tag = IdTag.WrittenStage;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type atom = Atom.Syntax.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_un = Operators.Syntax.op_un;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type op_bin = Operators.Syntax.op_bin;
  let internal_atom = Atom.of_syntax;
  let internal_op_un = Operators.op_un_of_syntax;
  let internal_op_bin = Operators.op_bin_of_syntax;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type builtin = Absent.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type dyn_error = Absent.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type residue_action = Absent.t;
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fn_name = unit;

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ty('ann, 'typ, 'exp) = 'typ;
  let map_ty = (_, f, _, ty) => f(ty);
  let fold_ty = (_, f, _, ty, acc) => f(ty, acc);

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fun_ty('ann, 'typ, 'exp) = unit;
  let map_fun_ty = (_, _, _, ()) => ();
  let fold_fun_ty = (_, _, _, (), acc) => acc;

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ctr_ty('ann, 'typ, 'exp) = unit;
  let map_ctr_ty = (_, _, _, ()) => ();

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type fix_env('exp) = unit;
  let map_fix_env = (_, ()) => ();

  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type closure_env('exp) = Absent.t;
  let map_closure_env = (_, n: Absent.t) => Nothing.unreachable_code(n);

  /* Not capitalized: written, that is a constructor or a module */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type var = WrittenVar.t;
  let var_name = WrittenVar.to_var;

  /* Not a stray `_`, which as an argument is a deferral */
  [@deriving (show({with_path: false}), sexp, yojson, eq)]
  type ap_arg('exp) = ApArg.t('exp);
  let map_ap_arg = ApArg.map;
  let fold_ap_arg = ApArg.fold;
  let ap_arg_exp = ApArg.exp;
};
