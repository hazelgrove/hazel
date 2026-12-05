open Util;
open Info;

/* Statics now elaborates terms as it checks them. Collect inference demands
   from that information map, so diagnostics and elaboration keep their own
   types and the solver remains independent of the checking traversal. */
let of_info_map = (m: StaticsBase.Map.t): list(Typ.equivalence) => {
  let constraints = ref([]);
  let seen_provs = Core.Hashtbl.Poly.create();
  let add = (ctx, left, right) => {
    let left = Typ.normalize(ctx, left);
    let right = Typ.normalize(ctx, right);
    if (!Poly.equal(left, right) && Typ.is_consistent(ctx, left, right)) {
      constraints := [Typ.Con(left, right), ...constraints^];
    };
  };
  let unknown = p => Unknown(p) |> Typ.temp;
  let rec visit_prov = (ctx, p: Prov.t) => {
    let key = (Prov.to_string(p.term), IdTagged.rep_id(p));
    if (Prov.is_identified(p) && !Core.Hashtbl.mem(seen_provs, key)) {
      Core.Hashtbl.set(seen_provs, ~key, ~data=());
      let project = term =>
        unknown({
          ...p,
          term,
        });
      let parent = term => {
        ...p,
        term,
      };
      switch (p.term) {
      | Meet(left, right) =>
        add(ctx, unknown(p), unknown(left));
        add(ctx, unknown(p), unknown(right));
        visit_prov(ctx, left);
        visit_prov(ctx, right);
      | LArrow(term)
      | RArrow(term) =>
        let base = parent(term);
        add(
          ctx,
          unknown(base),
          Arrow(project(LArrow(term)), project(RArrow(term))) |> Typ.temp,
        );
        visit_prov(ctx, base);
      | MList(term) =>
        let base = parent(term);
        add(ctx, unknown(base), List(unknown(p)) |> Typ.temp);
        visit_prov(ctx, base);
      | RForall(term) =>
        let base = parent(term);
        let binder = EmptyHole |> TPat.temp;
        add(ctx, unknown(base), Poly(binder, unknown(p)) |> Typ.temp);
        visit_prov(ctx, base);
      | TupLabel(term)
      | TupLabelArg(term) =>
        let base = parent(term);
        add(
          ctx,
          unknown(base),
          TupLabel(project(TupLabel(term)), project(TupLabelArg(term)))
          |> Typ.temp,
        );
        visit_prov(ctx, base);
      | NProduct(_, term) => visit_prov(ctx, parent(term))
      | Hole(_)
      | Internal
      | SynSwitch => ()
      };
    };
  };
  let visit_typ = (ctx, ty) => {
    let _ =
      Typ.map_term(
        ~f_prov=
          (continue, p) => {
            visit_prov(ctx, p);
            continue(p);
          },
        ty,
      );
    ();
  };
  let constrain = (ctx, left, right) => {
    visit_typ(ctx, left);
    visit_typ(ctx, right);
    add(ctx, left, right);
  };
  let exp_info = e => StaticsBase.Map.lookup_exp(Exp.rep_id(e), m);
  let exp_ty = e =>
    Option.map(~f=(i: Info.exp) => i.elab_syn_ty, exp_info(e));
  let pat_ty = p =>
    StaticsBase.Map.lookup_pat(Pat.rep_id(p), m)
    |> Option.map(~f=(i: Info.pat) => i.ty);
  let constrain_branches = (ctx, tys) => {
    let rec go =
      fun
      | [] => ()
      | [ty, ...rest] => {
          List.iter(~f=other => constrain(ctx, ty, other), rest);
          go(rest);
        };
    go(tys);
  };
  Id.Map.iter(
    (id, info) => {
      switch (info) {
      | InfoExp(i) when Id.equal(id, Exp.rep_id(i.user_term)) =>
        constrain(i.ctx, i.ana, i.elab_syn_ty);
        visit_typ(i.ctx, i.ty);
        switch (i.user_term.term) {
        | Ap(_, fn, arg) =>
          switch (exp_ty(fn), exp_ty(arg)) {
          | (Some(fn), Some(arg)) =>
            constrain(i.ctx, fn, Arrow(arg, i.ty) |> Typ.temp)
          | _ => ()
          }
        | DeferredAp(fn, args) =>
          switch (exp_ty(fn)) {
          | Some(fn) =>
            let args = List.filter_map(~f=exp_ty, args);
            let arg =
              switch (args) {
              | [arg] => arg
              | _ => Prod(args) |> Typ.temp
              };
            constrain(i.ctx, fn, Arrow(arg, i.ty) |> Typ.temp);
          | None => ()
          }
        | If(_, cons, alt) =>
          constrain_branches(i.ctx, List.filter_map(~f=exp_ty, [cons, alt]))
        | Match(scrutinee, rules) =>
          constrain_branches(
            i.ctx,
            List.filter_map(~f=((_, e)) => exp_ty(e), rules),
          );
          switch (exp_ty(scrutinee)) {
          | Some(scrutinee_ty) =>
            List.iter(
              ~f=
                ((p, _)) =>
                  Option.iter(
                    ~f=ty => constrain(i.ctx, scrutinee_ty, ty),
                    pat_ty(p),
                  ),
              rules,
            )
          | None => ()
          };
        | ListLit(es) =>
          constrain_branches(i.ctx, List.filter_map(~f=exp_ty, es))
        | _ => ()
        };
      | InfoPat(i) when Id.equal(id, Pat.rep_id(i.user_term)) =>
        constrain(i.ctx, i.ana, i.elab_syn_ty);
        visit_typ(i.ctx, i.ty);
        switch (i.user_term.term) {
        | Var(name) =>
          switch (VarMap.lookup(i.co_ctx, name)) {
          | Some(uses) =>
            List.iter(
              ~f=
                (use: CoCtx.entry) =>
                  constrain(i.ctx, i.ty, use.expected_ty),
              uses,
            )
          | None => ()
          }
        | _ => ()
        };
      | InfoTyp(i) => visit_typ(i.ctx, i.user_term)
      | _ => ()
      }
    },
    m,
  );
  List.rev(constraints^);
};

let has_holes = (m: StaticsBase.Map.t): bool =>
  Id.Map.exists(
    (_, info) =>
      switch (info) {
      | InfoTyp({user_term: {term: Unknown(p), _}, _}) =>
        Prov.is_identified(p)
      | _ => false
      },
    m,
  );
