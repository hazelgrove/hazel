open Util;

/* Raised by a payload with no syntax */
exception No_syntax;

let fresh_exp = (term: TermBase.Exp.term): TermBase.Exp.t =>
  IdTagged.Internal.fresh(term);

/* The binder of the `let` a `module M = …` elaborates to */
let rec module_binder = (p: TermBase.Pat.t): option(TermBase.MPat.t) =>
  switch (p.term) {
  | Var(name)
      when Option.is_some(Constructor.of_string(Var.to_string(name))) =>
    Some({
      annotation: p.annotation,
      term: Var(name),
    })
  | Asc(inner, t) =>
    Option.map(module_binder(inner), ~f=(inner): TermBase.MPat.t =>
      {
        annotation: p.annotation,
        term: Asc(inner, Grammar.typ_of_ty(~exp=Fn.id, t)),
      }
    )
  | _ => None
  };

let f_exp = (continue, e: TermBase.Exp.t): TermBase.Exp.t => {
  let e: TermBase.Exp.t = continue(e);
  let rewrap = (term: TermBase.Exp.term): TermBase.Exp.t => {
    ...e,
    term,
  };
  switch (e.term) {
  | BuiltinFun(name) =>
    switch (Var.of_string(name)) {
    | Some(x) => rewrap(Var(x))
    | None => raise(No_syntax)
    }
  | DynamicErrorHole(_) => raise(No_syntax)
  | Fun(p, body, Some(t), name) =>
    rewrap(
      Fun(
        IdTagged.Internal.fresh(Asc(p, t): TermBase.Pat.term),
        body,
        None,
        name,
      ),
    )
  | Let(p, def, body) =>
    switch (module_binder(p)) {
    | Some(m) => rewrap(ModuleExp(m, def, body))
    | None => e
    }
  | Var(name) =>
    switch (Constructor.of_string(Var.to_string(name))) {
    | Some(c) => rewrap(Constructor(c, None))
    | None => e
    }
  | Atom(Int(n)) when Bigint.(n < zero) =>
    rewrap(UnOp(Int(Minus), fresh_exp(Atom(Int(Bigint.neg(n))))))
  | Atom(Float(f)) when Float.ieee_negative(f) =>
    rewrap(UnOp(Int(Minus), fresh_exp(Atom(Float(-. f)))))
  | UnOp(Float(Minus), operand) =>
    rewrap(BinOp(Float(Minus), fresh_exp(Atom(Float(0.0))), operand))
  | _ => e
  };
};

let f_typ = (continue, t: TermBase.Typ.t): TermBase.Typ.t => {
  let t: TermBase.Typ.t = continue(t);
  switch (t.term) {
  | Unknown(SynSwitch | Internal) => {
      ...t,
      term: Unknown(Hole(EmptyHole)),
    }
  | _ => t
  };
};

/* Statics' unknowns are written as holes */
let rec holes = (ty: TyBase.t('a, 'e)): TyBase.t('a, 'e) =>
  switch (ty.term) {
  | Unknown(SynSwitch | Internal) => {
      ...ty,
      term: Unknown(Hole(EmptyHole)),
    }
  | _ => TyBase.map_children(holes, ty)
  };

module ToSyntax =
  Grammar.Convert(
    Grammar.Syntax,
    {
      let atom = Atom.to_syntax;
      /* A capitalized variable binds a module: read back as one, above */
      let var = x =>
        switch (WrittenVar.of_var(x)) {
        | Some(x) => x
        | None => raise(No_syntax)
        };
      let op_un = op =>
        switch (Operators.op_un_to_syntax(op)) {
        | Some(op) => op
        | None => raise(No_syntax)
        };
      let op_bin = Operators.op_bin_to_syntax;
      let builtin = _ => raise(No_syntax);
      let dyn_error = _ => raise(No_syntax);
      let residue_action = _ => raise(No_syntax);
      let fn_name = _ => ();
      /* A computed type, written out */
      let ty = (ann, _, exp, ty) =>
        Grammar.Syntax.typ_of_ty(
          ~exp=Fn.id,
          holes(TyBase.map(ann, exp, ty)),
        );
      let fun_ty = (_, _, _, _) => ();
      let ctr_ty = (_, _, _, _) => ();
      let fix_env = (_, _) => ();
      let closure_env = (_, _) => raise(No_syntax);
      /* An argument `_` is written only as a deferral */
      let ap_arg = (exp, arg) =>
        switch (
          ApArg.of_exp(~is_deferral=Grammar.Syntax.is_deferral, exp(arg))
        ) {
        | Some(arg) => arg
        | None => raise(No_syntax)
        };
    },
  );

let exp =
    (e: TermBase.Exp.t): option(Grammar.Syntax.exp_t(IdTagged.IdTag.t)) =>
  switch (
    MapTerm.Exp.map_term(~f_exp, ~f_typ, e)
    |> ToSyntax.convert_exp_t(IdTag.Written.of_tag)
  ) {
  | e => Some(e)
  | exception No_syntax => None
  };

let typ =
    (t: TermBase.Typ.t): option(Grammar.Syntax.typ_t(IdTagged.IdTag.t)) =>
  switch (
    MapTerm.Typ.map_term(~f_exp, ~f_typ, t)
    |> ToSyntax.convert_typ_t(IdTag.Written.of_tag)
  ) {
  | t => Some(t)
  | exception No_syntax => None
  };

let pat =
    (p: TermBase.Pat.t): option(Grammar.Syntax.pat_t(IdTagged.IdTag.t)) =>
  switch (
    MapTerm.Pat.map_term(~f_exp, ~f_typ, p)
    |> ToSyntax.convert_pat_t(IdTag.Written.of_tag)
  ) {
  | p => Some(p)
  | exception No_syntax => None
  };
