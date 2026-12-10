include (module type of {
  include Sexplib.Std;
});
module IndicatedG: {
  type exp = Language.Grammar.exp_t(bool);
  type pat = Language.Grammar.pat_t(bool);
  type typ = Language.Grammar.typ_t(bool);
  type tpat = Language.Grammar.tpat_t(bool);
  type typ_provenance = Language.Grammar.type_provenance(bool);
  type mod_ = Language.Grammar.mod_t(bool);
  let default_annotation: option(bool) => bool;
  module DrvGrammar: {
    let placeholder: (~ann: bool=?, unit) => Language.DrvGrammar.any_t(bool);
  };
  module Exp: {
    type t = Language.Grammar.exp_t(bool);
    let invalid: (~ann: bool=?, string) => Language.Grammar.exp_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.exp_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.exp_t(bool);
    let dynamic_error_hole:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.InvalidOperationError.t
      ) =>
      Language.Grammar.exp_t(bool);
    let deferral:
      (~ann: bool=?, Language.Grammar.deferral_position_t) =>
      Language.Grammar.exp_t(bool);
    let undefined: (~ann: bool=?, unit) => Language.Grammar.exp_t(bool);
    let basic:
      (~ann: bool=?, Language.Atom.t) => Language.Grammar.exp_t(bool);
    let bool: (~ann: bool=?, bool) => Language.Grammar.exp_t(bool);
    let big_int:
      (~ann: bool=?, Util.Bigint.t) => Language.Grammar.exp_t(bool);
    let int: (~ann: bool=?, int) => Language.Grammar.exp_t(bool);
    let sint: (~ann: bool=?, int) => Language.Grammar.exp_t(bool);
    let float: (~ann: bool=?, float) => Language.Grammar.exp_t(bool);
    let string: (~ann: bool=?, string) => Language.Grammar.exp_t(bool);
    let nat: (~ann: bool=?, Util.Bigint.t) => Language.Grammar.exp_t(bool);
    let drv_exp:
      (~ann: bool=?, Language.DrvGrammar.any_t(bool), Language.DrvSort.t) =>
      Language.Grammar.exp_t(bool);
    let list_lit:
      (~ann: bool=?, list(Language.Grammar.exp_t(bool))) =>
      Language.Grammar.exp_t(bool);
    let constructor:
      (
        ~ann: bool=?,
        string,
        option(option(Language.Grammar.typ_t(bool)))
      ) =>
      Language.Grammar.exp_t(bool);
    let fn:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool),
        option(Language.Grammar.typ_t(bool)),
        option(Language.Var.t)
      ) =>
      Language.Grammar.exp_t(bool);
    let typ_fun:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.exp_t(bool),
        option(Language.Var.t)
      ) =>
      Language.Grammar.exp_t(bool);
    let tuple:
      (~ann: bool=?, list(Language.Grammar.exp_t(bool))) =>
      Language.Grammar.exp_t(bool);
    let explicit_non_label:
      (~ann: bool=?, unit) => Language.Grammar.exp_t(bool);
    let label: (~ann: bool=?, string) => Language.Grammar.exp_t(bool);
    let tup_label:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let dot:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let tuple_extension:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let var: (~ann: bool=?, Language.Var.t) => Language.Grammar.exp_t(bool);
    let livelit_name: (~ann: bool=?, string) => Language.Grammar.exp_t(bool);
    let livelit_ap:
      (
        ~ann: bool=?,
        Language.Operators.ap_direction,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let let_:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let theorem:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let proof_object:
      (~ann: bool=?, Language.Grammar.exp_t(bool)) =>
      Language.Grammar.exp_t(bool);
    let forall:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let fix_f:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool),
        option(Language.Environment.t(Language.Grammar.exp_t(bool)))
      ) =>
      Language.Grammar.exp_t(bool);
    let ty_alias:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.typ_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let use:
      (
        ~ann: bool=?,
        Language.Grammar.typ_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let ap:
      (
        ~ann: bool=?,
        Language.Operators.ap_direction,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let typ_ap:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let deferred_ap:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        list(Language.Grammar.exp_t(bool))
      ) =>
      Language.Grammar.exp_t(bool);
    let if_:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let seq:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let test:
      (~ann: bool=?, Language.Grammar.exp_t(bool)) =>
      Language.Grammar.exp_t(bool);
    let hinted_test:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let filter:
      (
        ~ann: bool=?,
        Language.Grammar.stepper_filter_kind_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let closure:
      (
        ~ann: bool=?,
        Language.Environment.t(Language.Grammar.exp_t(bool)),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let parens:
      (~ann: bool=?, Language.Grammar.exp_t(bool)) =>
      Language.Grammar.exp_t(bool);
    let projector:
      (
        ~ann: bool=?,
        Language.Grammar.projector_data,
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let cons:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let list_concat:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let un_op:
      (
        ~ann: bool=?,
        Language.Operators.op_un,
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let bin_op:
      (
        ~ann: bool=?,
        Language.Operators.op_bin,
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let builtin_fun: (~ann: bool=?, string) => Language.Grammar.exp_t(bool);
    let match:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        list((Language.Grammar.pat_t(bool), Language.Grammar.exp_t(bool)))
      ) =>
      Language.Grammar.exp_t(bool);
    let asc:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
    let module_:
      (~ann: bool=?, list(Language.Grammar.mod_t(bool))) =>
      Language.Grammar.exp_t(bool);
    let module_exp:
      (
        ~ann: bool=?,
        Language.Grammar.mpat_t(bool),
        Language.Grammar.exp_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.exp_t(bool);
  };
  module Pat: {
    let invalid: (~ann: bool=?, string) => Language.Grammar.pat_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.pat_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.pat_t(bool);
    let wild: (~ann: bool=?, unit) => Language.Grammar.pat_t(bool);
    let basic:
      (~ann: bool=?, Language.Atom.t) => Language.Grammar.pat_t(bool);
    let big_int:
      (~ann: bool=?, Util.Bigint.t) => Language.Grammar.pat_t(bool);
    let int: (~ann: bool=?, int) => Language.Grammar.pat_t(bool);
    let sint: (~ann: bool=?, int) => Language.Grammar.pat_t(bool);
    let float: (~ann: bool=?, float) => Language.Grammar.pat_t(bool);
    let bool: (~ann: bool=?, bool) => Language.Grammar.pat_t(bool);
    let string: (~ann: bool=?, string) => Language.Grammar.pat_t(bool);
    let nat: (~ann: bool=?, Util.Bigint.t) => Language.Grammar.pat_t(bool);
    let list_lit:
      (~ann: bool=?, list(Language.Grammar.pat_t(bool))) =>
      Language.Grammar.pat_t(bool);
    let constructor:
      (
        ~ann: bool=?,
        string,
        option(option(Language.Grammar.typ_t(bool)))
      ) =>
      Language.Grammar.pat_t(bool);
    let cons:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.pat_t(bool)
      ) =>
      Language.Grammar.pat_t(bool);
    let var: (~ann: bool=?, Language.Var.t) => Language.Grammar.pat_t(bool);
    let tuple:
      (~ann: bool=?, list(Language.Grammar.pat_t(bool))) =>
      Language.Grammar.pat_t(bool);
    let explicit_non_label:
      (~ann: bool=?, unit) => Language.Grammar.pat_t(bool);
    let label: (~ann: bool=?, string) => Language.Grammar.pat_t(bool);
    let tup_label:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.pat_t(bool)
      ) =>
      Language.Grammar.pat_t(bool);
    let parens:
      (~ann: bool=?, Language.Grammar.pat_t(bool)) =>
      Language.Grammar.pat_t(bool);
    let projector:
      (
        ~ann: bool=?,
        Language.Grammar.projector_data,
        Language.Grammar.pat_t(bool)
      ) =>
      Language.Grammar.pat_t(bool);
    let ap:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.pat_t(bool)
      ) =>
      Language.Grammar.pat_t(bool);
    let asc:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.pat_t(bool);
  };
  module Typ: {
    let unknown:
      (~ann: bool=?, Language.Grammar.type_provenance(bool)) =>
      Language.Grammar.typ_t(bool);
    let int: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let sint: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let float: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let bool: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let string: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let nat: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let drv_typ:
      (~ann: bool=?, Language.DrvSort.t) => Language.Grammar.typ_t(bool);
    let var: (~ann: bool=?, string) => Language.Grammar.typ_t(bool);
    let list:
      (~ann: bool=?, Language.Grammar.typ_t(bool)) =>
      Language.Grammar.typ_t(bool);
    let arrow:
      (
        ~ann: bool=?,
        Language.Grammar.typ_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let sum:
      (
        ~ann: bool=?,
        Language.ConstructorMap.t(Language.Grammar.typ_t(bool))
      ) =>
      Language.Grammar.typ_t(bool);
    let prod:
      (~ann: bool=?, list(Language.Grammar.typ_t(bool))) =>
      Language.Grammar.typ_t(bool);
    let prod_projection:
      (
        ~ann: bool=?,
        Language.Grammar.typ_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let prod_extension:
      (
        ~ann: bool=?,
        Language.Grammar.typ_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let label: (~ann: bool=?, string) => Language.Grammar.typ_t(bool);
    let explicit_non_label:
      (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
    let tup_label:
      (
        ~ann: bool=?,
        Language.Grammar.typ_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let parens:
      (~ann: bool=?, Language.Grammar.typ_t(bool)) =>
      Language.Grammar.typ_t(bool);
    let projector:
      (
        ~ann: bool=?,
        Language.Grammar.projector_data,
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let rec_:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let poly:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.typ_t(bool);
    let proof_of:
      (~ann: bool=?, Language.Grammar.exp_t(bool)) =>
      Language.Grammar.typ_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.typ_t(bool);
  };
  module TPat: {
    let invalid: (~ann: bool=?, string) => Language.Grammar.tpat_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.tpat_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.tpat_t(bool);
    let var: (~ann: bool=?, string) => Language.Grammar.tpat_t(bool);
  };
  module Rul: {
    let rul_invalid: (~ann: bool=?, string) => Language.Grammar.rul_t(bool);
    let rul_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.rul_t(bool);
    let rul_rules:
      (
        ~ann: bool=?,
        Language.Grammar.exp_t(bool),
        list((Language.Grammar.pat_t(bool), Language.Grammar.exp_t(bool)))
      ) =>
      Language.Grammar.rul_t(bool);
  };
  module Mod: {
    let invalid: (~ann: bool=?, string) => Language.Grammar.mod_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.mod_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.mod_t(bool);
    let mod_let:
      (
        ~ann: bool=?,
        Language.Grammar.pat_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.mod_t(bool);
    let mod_type:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.mod_t(bool);
    let mod_exp:
      (~ann: bool=?, Language.Grammar.exp_t(bool)) =>
      Language.Grammar.mod_t(bool);
    let module_mod:
      (
        ~ann: bool=?,
        Language.Grammar.mpat_t(bool),
        Language.Grammar.exp_t(bool)
      ) =>
      Language.Grammar.mod_t(bool);
  };
  module Sig: {
    let invalid: (~ann: bool=?, string) => Language.Grammar.sig_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.sig_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.sig_t(bool);
    let sig_let:
      (~ann: bool=?, Language.Grammar.pat_t(bool)) =>
      Language.Grammar.sig_t(bool);
    let sig_type:
      (
        ~ann: bool=?,
        Language.Grammar.tpat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.sig_t(bool);
  };
  module MPat: {
    let invalid: (~ann: bool=?, string) => Language.Grammar.mpat_t(bool);
    let empty_hole: (~ann: bool=?, unit) => Language.Grammar.mpat_t(bool);
    let multi_hole:
      (~ann: bool=?, list(Language.Grammar.any_t(bool))) =>
      Language.Grammar.mpat_t(bool);
    let var: (~ann: bool=?, Language.Var.t) => Language.Grammar.mpat_t(bool);
    let asc:
      (
        ~ann: bool=?,
        Language.Grammar.mpat_t(bool),
        Language.Grammar.typ_t(bool)
      ) =>
      Language.Grammar.mpat_t(bool);
  };
  module StepperFilter: {
    let filter:
      Language.Grammar.filter(bool) =>
      Language.Grammar.stepper_filter_kind_t(bool);
    let residue:
      (int, Language.FilterAction.t) =>
      Language.Grammar.stepper_filter_kind_t(bool);
  };
  module TypeHole: {
    let invalid: string => Language.Grammar.type_hole(bool);
    let empty_hole: unit => Language.Grammar.type_hole(bool);
    let multi_hole:
      list(Language.Grammar.any_t(bool)) => Language.Grammar.type_hole(bool);
  };
  module TypeProvenance: {
    let syn_switch: unit => Language.Grammar.type_provenance(bool);
    let hole:
      Language.Grammar.type_hole(bool) =>
      Language.Grammar.type_provenance(bool);
    let internal: unit => Language.Grammar.type_provenance(bool);
  };
};
module FilterAction: {
  let of_menhir_ast: AST.filter_action => Language.FilterAction.t;
  let of_core: Language.FilterAction.t => AST.filter_action;
};
module Operators: {
  let op_un_int_of_menhir_ast: AST.op_un_int => Language.Operators.op_un_num;
  let op_un_bool_of_menhir_ast:
    AST.op_un_bool => Language.Operators.op_un_bool;
  let op_un_of_menhir_ast: AST.op_un => Language.Operators.op_un;
  let of_core_op_bin: Language.Operators.op_bin => AST.bin_op;
  let of_core_op_un: Language.Operators.op_un => AST.op_un;
  let float_op_of_menhir_ast:
    AST.op_bin_float => Language.Operators.op_bin_float;
  let string_op_of_menhir_ast:
    AST.op_bin_string => Language.Operators.op_bin_string;
  let poly_op_of_menhir_ast: AST.op_bin_poly => Language.Operators.op_bin_poly;
  let bool_op_of_menhir_ast: AST.op_bin_bool => Language.Operators.op_bin_bool;
  let int_op_of_menhir_ast: AST.op_bin_int => Language.Operators.op_bin_num;
  let of_menhir_ast: AST.bin_op => Language.Operators.op_bin;
};
let mpat_of_pat: IndicatedG.pat => Language.Grammar.mpat_t(bool);
module BinHoleChain: {
  let flatten:
    (~split: 'ast => option(('ast, 'ast)), ~conv: 'ast => 'term, 'ast) =>
    list('term);
  let of_items:
    (
      ~project: Language.Grammar.any_t('a) => option('term),
      ~conv: 'term => 'ast,
      ~mk: ('ast, 'ast) => 'ast,
      list(Language.Grammar.any_t('a))
    ) =>
    'ast;
};
module rec Exp: {
  let of_menhir_ast: AST.exp => IndicatedG.exp;
  let of_core: IndicatedG.exp => AST.exp;
  let pat_of_mpat: Language.Grammar.mpat_t(bool) => AST.pat;
  let get_indicated_ids:
    IndicatedG.exp => (Language.Exp.t, list(Language.Id.t));
}

and Typ: {
  let of_menhir_ast: AST.typ => IndicatedG.typ;
  let of_core: IndicatedG.typ => AST.typ;
}

and TPat: {
  let of_menhir_ast: AST.tpat => IndicatedG.tpat;
  let of_core: IndicatedG.tpat => AST.tpat;
}

and Pat: {
  let of_menhir_ast: AST.pat => IndicatedG.pat;
  let of_core: IndicatedG.pat => AST.pat;
}

and ModItem: {
  let of_menhir_ast: AST.mod_item => IndicatedG.mod_;
  let of_core: IndicatedG.mod_ => AST.mod_item;
}

and SigItem: {
  let of_menhir_ast: AST.sig_item => Language.Grammar.sig_t(bool);
  let of_core: Language.Grammar.sig_t(bool) => AST.sig_item;
};
