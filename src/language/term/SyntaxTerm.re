/* The written terms (Grammar.Syntax), specialised to IdTag annotations: one
   module per sort, each the sort's helpers (Exp.Make, Pat.Make, ...) at the
   Syntax stage, with an equality that sets ids aside. A written term becomes
   an internal one only by statics' elaboration. */

module G = Grammar.Syntax;
[@deriving (show({with_path: false}), sexp, yojson)]
type tag = IdTagged.IdTag.t;

[@deriving (show({with_path: false}), sexp, yojson)]
type any = G.any_t(tag);

/* Written terms are equal when they are the same but for their ids */
let ids_aside = (_: tag, _: tag) => true;

module Exp = {
  include Exp.Make(Stage.Syntax);
  let equal = G.equal_exp_t(ids_aside);
  /* A bound name, referred to as written: a capitalized name, which binds
     a module, is a constructor, which statics resolves to the module */
  let reference = (name: Var.t): t =>
    fresh(
      switch (
        WrittenVar.of_var(name),
        Constructor.of_string(Var.to_string(name)),
      ) {
      | (Some(x), _) => Var(x)
      | (None, Some(c)) => Constructor(c, ())
      | (None, None) => Invalid(Var.to_string(name))
      },
    );
};
module Pat = {
  include Pat.Make(Stage.Syntax);
  let equal = G.equal_pat_t(ids_aside);
};
module Typ = {
  include Typ.Make(
            Stage.Syntax,
            {
              /* A proof type's proposition is an elaborated expression,
                 never a value only evaluation makes, so it reads back */
              let proof_of_exp = e =>
                Readback.exp(e) |> Option.value_exn(~message="proof type");
            },
          );
  let equal = G.equal_typ_t(ids_aside);

  /* Targeted Sig desugaring: Only converts Sig nodes to Prod (labeled tuples),
     preserving Parens and everything else. Use this instead of normalize when
     you need to desugar Sig types without stripping Parens wrappers. */
  let rec desugar_sig = (ctx: Ctx.t, ty: t): t => {
    let (term, rewrap) = unwrap(ty);
    switch (term) {
    | Sig(items) =>
      let fields =
        items
        |> List.filter_map(~f=(item: Sig.t) =>
             switch (item.term) {
             | SigLet(pat) =>
               sig_let_field(pat)
               |> Option.map(~f=((name, typ)) =>
                    labeled_entry(
                      name,
                      switch (typ) {
                      | Some(typ) => desugar_sig(ctx, typ)
                      | None => Unknown(Internal) |> temp
                      },
                    )
                  )
             | SigType(_, _)
             | Invalid(_)
             | EmptyHole
             | MultiHole(_) => None
             }
           );
      switch (fields) {
      | [] => Prod([]) |> rewrap
      | _ => Prod(fields) |> rewrap
      };
    | Parens(t) => Parens(desugar_sig(ctx, t)) |> rewrap
    | Projector(_, t) => desugar_sig(ctx, t)
    | Arrow(t1, t2) =>
      Arrow(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
    | Prod(ts) =>
      Prod(List.map(~f=TupleEntry.map(desugar_sig(ctx)), ts)) |> rewrap
    | List(t) => List(desugar_sig(ctx, t)) |> rewrap
    | Sum(sm) =>
      Sum(
        ConstructorMap.map_variant_args(
          Option.map(~f=desugar_sig(ctx)),
          sm,
        ),
      )
      |> rewrap
    | Rec(tpat, t) => Rec(tpat, desugar_sig(ctx, t)) |> rewrap
    | Poly(tpat, t) => Poly(tpat, desugar_sig(ctx, t)) |> rewrap
    | ProdProjection(t, label) =>
      ProdProjection(desugar_sig(ctx, t), label) |> rewrap
    | ProdExtension(t1, t2) =>
      ProdExtension(desugar_sig(ctx, t1), desugar_sig(ctx, t2)) |> rewrap
    | Unknown(_)
    | Atom(_)
    | DrvQuoteTy(_)
    | Var(_)
    | Label(_)
    | ProofOf(_) => ty
    };
  };
};
module TPat = TPat.Make(Stage.Syntax);
module Mod = Mod.Make(Stage.Syntax);
module Sig = Sig.Make(Stage.Syntax);
module MPat = MPat.Make(Stage.Syntax);
module Label = {
  include Label.Make(Stage.Syntax);
  let equal = G.equal_label_t(ids_aside);
};
module Rul = Rul.Make(Stage.Syntax);

/* A written tuple's entry (see TupleEntry) */
module TupleEntry = TupleEntry.Make(Stage.Syntax);

module Any = {
  include Any.Make(Stage.Syntax);
  let equal = G.equal_any_t(ids_aside);
};

/* Written terms with fresh ids, for code a tool writes */
module Fresh =
  Grammar.SyntaxFactory({
    type t = tag;
    let default_value = IdTagged.IdTag.fresh;
  });
