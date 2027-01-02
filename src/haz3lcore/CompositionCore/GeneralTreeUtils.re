open Language;
open Language.Statics;

/* The infos of the wanted parts of a binding, out of those of the program. A
   part is not checked again by itself: what it means can depend on where it
   stands. A function's name in `let f(x) = …` is no constructor pattern, and
   the definition in `let id : a -> a = fun (x : a) -> x` is checked in the
   `typfun` that its annotation puts around it. */
let subtree_of =
    (
      ~info: Info.t,
      ~orig_info_map: Id.Map.t(Info.t),
      ~of_pat: bool,
      ~of_def: bool,
      ~of_body: bool,
    )
    : Statics.Map.t => {
  let no_binding = () =>
    raise(
      Failure(
        "UNIMPLEMENTED_NODE_TYPE: Only let, type alias, and module expressions are currently supported as nodes",
      ),
    );
  let (pat, def, body) =
    switch (info) {
    | InfoExp({ user_term, _ }) =>
      switch (Exp.term_of(user_term)) {
      | Let(pat, def, body) => (
          Pat.rep_id(pat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
      | TyAlias(tpat, def, body) => (
          TPat.rep_id(tpat),
          Typ.rep_id(def),
          Exp.rep_id(body),
        )
      | ModuleExp(mpat, def, body) => (
          MPat.rep_id(mpat),
          Exp.rep_id(def),
          Exp.rep_id(body),
        )
      | Invalid(_)
      | EmptyHole
      | MultiHole(_)
      | DynamicErrorHole(_)
      | Deferral(_)
      | Undefined
      | Atom(_)
      | DrvQuote(_)
      | ListLit(_)
      | Constructor(_)
      | Fun(_)
      | TypFun(_)
      | Tuple(_)
      | LabelLit(_)
      | Dot(_)
      | LivelitName(_)
      | Var(_)
      | Theorem(_)
      | Forall(_)
      | FixF(_)
      | Use(_)
      | Ap(_)
      | TypAp(_)
      | DeferredAp(_)
      | If(_)
      | Seq(_)
      | Test(_)
      | HintedTest(_)
      | Filter(_)
      | Closure(_)
      | Cons(_)
      | ListConcat(_)
      | UnOp(_)
      | BinOp(_)
      | BuiltinFun(_)
      | Match(_)
      | TupleExtension(_)
      | Asc(_)
      | Parens(_)
      | Projector(_)
      | Module(_) => no_binding()
      }
    | InfoMod({ user_term: item, _ }) =>
      /* A module item has no body. An item is checked as part of its module. */
      let id = part =>
        Option.value_map(part, ~default=Id.invalid, ~f=Any.rep_id);
      (id(Mod.pat(item)), id(Mod.def(item)), Id.invalid);
    | InfoPat(_)
    | InfoTyp(_)
    | InfoTPat(_)
    | InfoLabel(_)
    | InfoSig(_)
    | InfoHyp(_)
    | InfoMPat(_)
    | InfoDrv(_)
    | Secondary(_) => raise(Failure("Current node is not an expression"))
    };
  let roots =
    (of_pat ? [pat] : []) @ (of_def ? [def] : []) @ (of_body ? [body] : []);
  let is_root = List.mem(roots, ~equal=Id.equal);
  Id.Map.filteri(orig_info_map, ~f=(~key as id, ~data as part) =>
    is_root(id) || List.exists(Info.ancestors_of(part), ~f=is_root)
  );
};
