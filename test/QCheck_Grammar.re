/* Generators for terms of each stage, from Grammar's derived generators
   (`[@deriving gen]`): QCheck's generators, generators for the types the
   grammar uses from elsewhere, and each stage's payloads. */
open Language;

module G = {
  include QCheck.Gen;
  let bind = (g, f) => g >>= f;
};

let names = (of_literal, names) => G.oneofl(List.map(~f=of_literal, names));

/* The types the grammar takes from elsewhere */
module Shared = {
  open G;
  let annotated_t = (term, annotation) =>
    map2(
      (term, annotation) =>
        {
          Annotated.term,
          annotation,
        },
      term,
      annotation,
    );
  let atom_cls = oneofl(Atom.all_of_cls);
  let constructor_t = names(Constructor.of_literal, ["A", "B", "Some"]);
  let constructormap_t = gen_typ =>
    list_size(
      int_bound(3),
      map2(
        (c, t) =>
          ConstructorMap.Variant(
            c,
            ConstructorMap.mk_variant_ann(~ids=[Id.mk()], ()),
            t,
          ),
        constructor_t,
        opt(gen_typ),
      ),
    );
  let drvgrammar_any_t = annotation =>
    map(
      annotation =>
        DrvGrammar.Exp({
          term: DrvGrammar.Hole(Invalid("?")),
          annotation,
        }),
      annotation,
    );
  let drvsort_t = oneofl(DrvSort.all);
  let filteraction_t =
    oneofl(
      FilterAction.[(Step, One), (Step, All), (Eval, One), (Eval, All)],
    );
  let int = small_nat;
  let labelname_t = names(LabelName.of_literal, ["a", "b", "x y"]);
  let livelitname_t = names(LivelitName.of_literal, ["slider"]);
  let operators_ap_direction = oneofl(Operators.[Forward, Reverse]);
  let projector_data =
    map(
      kind =>
        Grammar.{
          kind,
          model: "",
        },
      oneofl(ProjectorKind.all),
    );
  let string = oneofl(["", "s", "word"]);
  let metavar_t = oneofl(MetaVar.all);
  let typvar_t = names(TypVar.of_literal, ["a", "T"]);
  let unit = return();
  let var_t = names(Var.of_literal, ["x", "y", "f"]);
};

/* A fresh annotation for every node */
let annotation = G.map(() => IdTagged.IdTag.fresh(), G.unit);

module Syntax =
  Grammar.Syntax.Gen(
    G,
    {
      include Shared;
      open G;
      let slot_atom =
        Some(
          oneof([
            map(n => Atom.Syntax.Int(Bigint.of_int(n)), small_nat),
            map(f => Atom.Syntax.Float(f), QCheck.Gen.pfloat),
            map(b => Atom.Syntax.Bool(b), bool),
            map(s => Atom.Syntax.String(s), Shared.string),
          ]),
        );
      let slot_op_un =
        Some(
          oneofl([Int(Minus), Bool(Not)]: list(Operators.Syntax.op_un)),
        );
      let slot_op_bin =
        Some(
          oneof([
            map(
              op => Operators.Syntax.Int(op),
              oneofl(Operators.all_of_op_bin_num),
            ),
            map(
              op => Operators.Syntax.Float(op),
              oneofl(Operators.all_of_op_bin_float),
            ),
            map(
              op => Operators.Syntax.Bool(op),
              oneofl(Operators.all_of_op_bin_bool),
            ),
            map(
              op => Operators.Syntax.String(op),
              oneofl(Operators.all_of_op_bin_string),
            ),
            map(
              op => Operators.Syntax.Poly(op),
              oneofl(Operators.all_of_op_bin_poly),
            ),
          ]),
        );
      let slot_builtin = None;
      let slot_dyn_error = None;
      let slot_residue_action = None;
      let slot_fn_name = Some(return());
      let slot_ty = Some((_, t, _) => t);
      let slot_fun_ty = Some((_, _, _) => return());
      let slot_ctr_ty = Some((_, _, _) => return());
      let slot_fix_env = Some(_ => return());
      let slot_closure_env = None;
      let slot_var = Some(names(WrittenVar.of_literal, ["x", "y", "f"]));
      /* An argument `_` is a deferral, so another expression is drawn */
      let slot_ap_arg =
        Some(
          exp => {
            let rec arg = () =>
              exp
              >>= (
                e =>
                  switch (
                    ApArg.of_exp(~is_deferral=SyntaxTerm.Exp.is_deferral, e)
                  ) {
                  | Some(a) => return(a)
                  | None => arg()
                  }
              );
            arg();
          },
        );
    },
  );

let syntax_exp = (~fuel: int) => Syntax.gen_exp_t(annotation, fuel);

let syntax_typ = (~fuel: int) => Syntax.gen_typ_t(annotation, fuel);
