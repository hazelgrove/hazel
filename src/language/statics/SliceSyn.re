// The synthesis slice judgement, one function per form of the calculus.

type t = {
  kept: bool,
  omitted: Id.Set.t,
  gamma: Ctx.t,
  psi: Typ.t,
};

type pat_slice = {
  kept: bool,
  omitted: Id.Set.t,
  gamma: Ctx.t,
  phi: Typ.t,
  supplied: Typ.t,
};

type env = {
  info_map: StaticsBase.Map.t,
  focus: Id.t,
  keep_focus: bool,
};

let gap = Typ.gap;
let note = SliceQuery.note;
let union = Id.Set.union;
let unions = (sets: list(Id.Set.t)): Id.Set.t =>
  List.fold_left(union, Id.Set.empty, sets);

let exp_info = (env: env, e: Exp.t): option(Info.exp) =>
  StaticsBase.Map.lookup_exp(Exp.rep_id(e), env.info_map);

let pat_info = (env: env, p: Pat.t): option(Info.pat) =>
  StaticsBase.Map.lookup_pat(Pat.rep_id(p), env.info_map);

let ctx_at = (env: env, e: Exp.t): Ctx.t =>
  switch (exp_info(env, e)) {
  | Some({ctx, _}) => ctx
  | None => Ctx.empty
  };

let ty_at = (env: env, e: Exp.t): Typ.t =>
  switch (exp_info(env, e)) {
  | Some({ty, _}) => ty
  | None => gap
  };

let ana_at = (env: env, e: Exp.t): Typ.t =>
  switch (exp_info(env, e)) {
  | Some({ana, _}) => ana
  | None => gap
  };

let syn_ty_at = (env: env, e: Exp.t): Typ.t =>
  switch (exp_info(env, e)) {
  | Some({elab_syn_ty, _}) => elab_syn_ty
  | None => gap
  };

let pat_ctx_at = (env: env, p: Pat.t): Ctx.t =>
  switch (pat_info(env, p)) {
  | Some({ctx, _}) => ctx
  | None => Ctx.empty
  };

let pat_ty_at = (env: env, p: Pat.t): Typ.t =>
  switch (pat_info(env, p)) {
  | Some({ty, _}) => ty
  | None => gap
  };

let pat_syn_ty_at = (env: env, p: Pat.t): Typ.t =>
  switch (pat_info(env, p)) {
  | Some({elab_syn_ty, _}) => elab_syn_ty
  | None => gap
  };

let typ_ctx_at = (env: env, ty: Typ.t, fallback: Ctx.t): Ctx.t =>
  switch (StaticsBase.Map.lookup_typ(Typ.rep_id(ty), env.info_map)) {
  | Some({ctx, _}) => ctx
  | None => fallback
  };

let omit_exp = (e: Exp.t): Id.Set.t => note(Exp.rep_id(e));
let omit_pat = (p: Pat.t): Id.Set.t => note(Pat.rep_id(p));

let nothing = (e: Exp.t): t => {
  kept: false,
  omitted: omit_exp(e),
  gamma: SliceGamma.empty,
  psi: gap,
};

let nothing_pat = (p: Pat.t): pat_slice => {
  kept: false,
  omitted: omit_pat(p),
  gamma: SliceGamma.empty,
  phi: gap,
  supplied: gap,
};

let keep = (psi: Typ.t): t => {
  kept: true,
  omitted: Id.Set.empty,
  gamma: SliceGamma.empty,
  psi,
};

let rec is_demandless = (ty: Typ.t): bool =>
  SliceQuery.is_gap(ty)
  || (
    switch (Typ.term_of(ty)) {
    | Prod([])
    | TypTuple([]) => false
    | Prod(items)
    | TypTuple(items) => List.for_all(is_demandless, items)
    | Parens(inner)
    | Projector(_, inner) => is_demandless(inner)
    | _ => false
    }
  );

let own_psi = (env: env, e: Exp.t, r: t): Typ.t =>
  SliceQuery.overlap(ctx_at(env, e), r.psi, ty_at(env, e));

let own_syn_psi = (env: env, e: Exp.t, r: t): Typ.t =>
  SliceQuery.overlap(ctx_at(env, e), r.psi, syn_ty_at(env, e));

let pat_keep = (~query: Typ.t, ~phi: Typ.t): bool =>
  !is_demandless(phi) || !SliceQuery.is_gap(query);

let rec mentions_tvar = (names: list(string), ty: Typ.t): bool =>
  switch (Typ.term_of(ty)) {
  | Var(name) => List.mem(name, names)
  | _ => List.exists(mentions_tvar(names), Typ.children(ty))
  };

let binders = (p: Pat.t): list(Var.t) =>
  switch (FunctionSugar.detect(p)) {
  | Some((name, _, _)) => Pat.bound_vars(name) @ Pat.bound_vars(p)
  | None => Pat.bound_vars(p)
  };

let peel_poly = (ty: Typ.t): (list(string), Typ.t) =>
  switch (Typ.term_of(ty)) {
  | Poly(binder, body) => (TPat.tyvars_of(binder), body)
  | _ => ([], ty)
  };

let rec schema_query =
        (bound: list(string), schema: Typ.t, demand: Typ.t): Typ.t =>
  switch (Typ.term_of(schema)) {
  | Var(name) when List.mem(name, bound) =>
    SliceQuery.is_gap(demand) ? gap : schema
  | _ =>
    switch (Typ.children(schema), Typ.children(demand)) {
    | (kids, parts)
        when kids != [] && List.length(kids) == List.length(parts) =>
      Typ.rebuild(schema, List.map2(schema_query(bound), kids, parts))
      |> Option.value(~default=demand)
    | _ => demand
    }
  };

let binder_demand =
    (ctx: Ctx.t, constraints: list((string, Typ.t)), name: string): Typ.t =>
  constraints
  |> List.filter_map(((bound, demand)) =>
       bound == name ? Some(demand) : None
     )
  |> Typ.meet_gap_all(ctx);

let gap_tpat_one = (binder: TPat.t): TPat.t => {
  ...binder,
  term: EmptyHole,
};

let tpat_omissions = (binder: TPat.t): Id.Set.t =>
  switch (binder.term) {
  | Tuple(binders) =>
    List.fold_left(
      (acc, part: TPat.t) => Id.Set.union(acc, note(TPat.rep_id(part))),
      Id.Set.empty,
      binders,
    )
  | _ => note(TPat.rep_id(binder))
  };

let rec gap_tpat = (binder: TPat.t): TPat.t =>
  switch (binder.term) {
  | Tuple(binders) => {
      ...binder,
      term: Tuple(List.map(gap_tpat_one, binders)),
    }
  | Parens(inner) => {
      ...binder,
      term: Parens(gap_tpat(inner)),
    }
  | _ => gap_tpat_one(binder)
  };

let masked_binder =
    (ctx: Ctx.t, constraints: list((string, Typ.t)), binder: TPat.t): TPat.t => {
  let mask = (b: TPat.t): TPat.t =>
    switch (TPat.tyvar_of_utpat(b)) {
    | Some(name) =>
      SliceQuery.is_gap(binder_demand(ctx, constraints, name))
        ? gap_tpat_one(b) : b
    | None => b
    };
  switch (binder.term) {
  | Tuple(binders) => {
      ...binder,
      term: Tuple(List.map(mask, binders)),
    }
  | _ => mask(binder)
  };
};

let mask_definition =
    (ctx: Ctx.t, ~against: Typ.t, demand: Typ.t, body: Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(body);
  switch (term) {
  | TypFun(binder, inner) =>
    let binders = TPat.binders_of(binder);
    let names = List.filter_map(TPat.tyvar_of_utpat, binders);
    let schema =
      switch (Typ.term_of(against)) {
      | TypFun(_, schema) => schema
      | _ => against
      };
    if (List.length(names) != List.length(binders)
        || SliceQuery.is_gap(demand)) {
      body;
    } else {
      let (_, constraints) =
        Typ.collect_constraints(
          ~replace_bound=true,
          ctx,
          names,
          schema,
          demand,
        );
      let demanded =
        List.map(
          name =>
            !SliceQuery.is_gap(binder_demand(ctx, constraints, name))
            || mentions_tvar([name], inner),
          names,
        );
      if (List.for_all(kept => !kept, demanded)) {
        body;
      } else {
        let masked =
          List.map2(
            (b, kept) => kept ? b : gap_tpat_one(b),
            binders,
            demanded,
          );
        let binder: TPat.t =
          switch (binder.term) {
          | Tuple(_) => {
              ...binder,
              term: Tuple(masked),
            }
          | _ =>
            switch (masked) {
            | [only] => only
            | _ => binder
            }
          };
        TypFun(binder, inner) |> rewrap;
      };
    };
  | _ => body
  };
};

let rec variant_shape = (ctx: Ctx.t, definition: Typ.t, name: string): Typ.t => {
  let (term, rewrap) = Typ.unwrap(definition);
  switch (term) {
  | TypFun(binder, body) =>
    TypFun(binder, variant_shape(ctx, body, name)) |> rewrap
  | Rec(_, body) => variant_shape(ctx, body, name)
  | Parens(inner) => variant_shape(ctx, inner, name)
  | Sum(variants) =>
    Sum(
      List.map(
        fun
        | ConstructorMap.Variant(found, _, _) as kept when found == name => kept
        | _ => ConstructorMap.BadEntry(gap),
        variants,
      ),
    )
    |> rewrap
  | _ => definition
  };
}

and variant_only =
    (ctx: Ctx.t, definition: Typ.t, name: string, payload: Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(definition);
  switch (term) {
  | TypFun(binder, body) =>
    TypFun(binder, variant_only(ctx, body, name, payload)) |> rewrap
  | Rec(_, body) => variant_only(ctx, body, name, payload)
  | Parens(inner) => variant_only(ctx, inner, name, payload)
  | Sum(variants) =>
    Sum(
      List.map(
        fun
        | ConstructorMap.Variant(found, ann, carried) when found == name =>
          ConstructorMap.Variant(
            found,
            ann,
            Option.map(_ => payload, carried),
          )
        | _ => ConstructorMap.BadEntry(gap),
        variants,
      ),
    )
    |> rewrap
  | _ => definition
  };
};

let rec peel_typfun = (definition: Typ.t): (list(TPat.t), Typ.t) =>
  switch (Typ.term_of(definition)) {
  | TypFun(binder, body) =>
    let (binders, inner) = peel_typfun(body);
    (TPat.binders_of(binder) @ binders, inner);
  | Rec(_, body)
  | Parens(body) => peel_typfun(body)
  | _ => ([], definition)
  };

let variant_payload = (sum: Typ.t, name: string): Typ.t =>
  switch (Typ.term_of(sum)) {
  | Sum(variants) =>
    List.find_map(
      fun
      | ConstructorMap.Variant(found, _, payload) when found == name =>
        Some(Option.value(~default=gap, payload))
      | _ => None,
      variants,
    )
    |> Option.value(~default=gap)
  | _ => gap
  };

let applied_alias =
    (
      ctx: Ctx.t,
      alias: string,
      definition: Typ.t,
      name: string,
      payload: Typ.t,
    )
    : Typ.t => {
  let head = Typ.temp(Var(alias));
  let (binders, body) = peel_typfun(definition);
  let names = List.filter_map(TPat.tyvar_of_utpat, binders);
  if (names == [] || List.length(names) != List.length(binders)) {
    head;
  } else {
    let (_, constraints) =
      Typ.collect_constraints(
        ~replace_bound=true,
        ctx,
        names,
        variant_payload(body, name),
        payload,
      );
    let args = List.map(binder_demand(ctx, constraints), names);
    let argument =
      switch (args) {
      | [only] => only
      | _ => Typ.temp(TypTuple(args))
      };
    Typ.temp(TypParamAp(head, argument));
  };
};

let rec below_ctr =
        (name: string, entries: list(Ctx.entry)): list(Ctx.entry) =>
  switch (entries) {
  | [] => []
  | [ConstructorEntry({name: found, _}), ...rest] when found == name => rest
  | [_, ...rest] => below_ctr(name, rest)
  };

let alias_of_ctr = (ctx: Ctx.t, name: string): option((string, Typ.t)) =>
  switch (Ctx.lookup_ctr(ctx, name)) {
  | None => None
  | Some({typ, _}) =>
    switch (Ctx.result_head_name_of(typ)) {
    | None => None
    | Some(alias) =>
      switch (
        Ctx.lookup_alias(
          {
            ...ctx,
            entries: below_ctr(name, ctx.entries),
          },
          alias,
        )
      ) {
      | None => None
      | Some(definition) => Some((alias, definition))
      }
    }
  };

let ctr_payload_ty = (ctx: Ctx.t, name: string): Typ.t =>
  switch (Ctx.lookup_ctr(ctx, name)) {
  | None => gap
  | Some({typ, _}) =>
    let (_, schema) = peel_poly(typ);
    switch (Typ.term_of(schema)) {
    | Arrow(payload, _) => payload
    | _ => gap
    };
  };

let rec under_type_binders = (definition: Typ.t, inner: Typ.t): Typ.t => {
  let (term, rewrap) = Typ.unwrap(definition);
  switch (term) {
  | TypFun(binder, body) =>
    TypFun(binder, under_type_binders(body, inner)) |> rewrap
  | _ => inner
  };
};

let rec applied_body = (ty: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(ty)) {
  | Parens(inner) => applied_body(inner)
  | TypParamAp(head, _) =>
    switch (Typ.term_of(SliceQuery.strip(head))) {
    | TypFun(_, body) => Some(SliceQuery.strip(body))
    | _ => applied_body(head)
    }
  | _ => None
  };

let rec with_named_variants =
        (ctx: Ctx.t, own: Typ.t, asked: list(ConstructorMap.variant(Typ.t)))
        : Typ.t => {
  let (term, rewrap) = Typ.unwrap(own);
  switch (term) {
  | TypFun(binder, body) =>
    TypFun(binder, with_named_variants(ctx, body, asked)) |> rewrap
  | Parens(inner) =>
    Parens(with_named_variants(ctx, inner, asked)) |> rewrap
  | Sum(variants) =>
    let merge = (payload, extra) =>
      switch (payload, extra) {
      | (Some(p), Some(q)) => Some(Typ.meet_gap(ctx, p, q))
      | (None, q) => q
      | (p, None) => p
      };
    let named = (n, variant: ConstructorMap.variant(Typ.t)) =>
      switch (variant) {
      | Variant(m, _, _) => m == n
      | BadEntry(_) => false
      };
    let merged =
      List.map(
        (variant: ConstructorMap.variant(Typ.t)) =>
          switch (variant) {
          | Variant(n, ann, payload) =>
            switch (List.find_opt(named(n), asked)) {
            | Some(Variant(_, _, extra)) =>
              ConstructorMap.Variant(n, ann, merge(payload, extra))
            | _ => variant
            }
          | BadEntry(_) => variant
          },
        variants,
      );
    let added =
      List.filter(
        (variant: ConstructorMap.variant(Typ.t)) =>
          switch (variant) {
          | Variant(n, _, _) => !List.exists(named(n), variants)
          | BadEntry(_) => false
          },
        asked,
      );
    Sum(merged @ added) |> rewrap;
  | _ => own
  };
};

let ctr_demands =
    (
      ~resolved: option((string, Typ.t))=None,
      ~keep_payload=false,
      ~applied=false,
      ctx: Ctx.t,
      name: string,
      payload: Typ.t,
      result: Typ.t,
    )
    : Ctx.t => {
  let ctr =
    SliceGamma.ctr(
      name,
      !applied && SliceQuery.is_gap(payload)
        ? result : SliceQuery.mk_arrow(payload, result),
    );
  let expanded =
    keep_payload
    && (
      switch (Typ.term_of(SliceQuery.strip(result))) {
      | Sum(_) => true
      | _ => false
      }
    );
  switch (resolved == None ? alias_of_ctr(ctx, name) : resolved) {
  | None => ctr
  | Some((alias, definition)) =>
    SliceGamma.join(
      ctx,
      ctr,
      SliceGamma.alias(
        alias,
        mask_definition(
          ctx,
          ~against=definition,
          result,
          {
            let own =
              expanded
                ? variant_shape(ctx, definition, name)
                : variant_only(ctx, definition, name, payload);
            let asked =
              (
                switch (Typ.term_of(definition)) {
                | TypFun(_) => applied_body(SliceQuery.strip(result))
                | _ => None
                }
              )
              |> Option.value(~default=SliceQuery.strip(result));
            switch (Typ.term_of(asked)) {
            | Sum(variants) => with_named_variants(ctx, own, variants)
            | _ => own
            };
          },
        ),
      ),
    )
  };
};

let definition_shape = (definition: Typ.t): Typ.t => {
  let rec shape = (definition: Typ.t): Typ.t => {
    let (term, rewrap) = Typ.unwrap(definition);
    switch (term) {
    | TypFun(binder, body) => TypFun(binder, shape(body)) |> rewrap
    | _ => gap
    };
  };
  shape(definition);
};

let rec align_vars =
        (ctx: Ctx.t, keep: string => bool, demand: Typ.t, definition: Typ.t)
        : Typ.t => {
  let demand = SliceQuery.strip(demand);
  let definition = SliceQuery.strip(definition);
  switch (Typ.term_of(definition)) {
  | _ when SliceQuery.is_gap(demand) => demand
  | Var(name) when keep(name) => definition
  | _ =>
    let parts = Typ.children(demand);
    let kids = Typ.children(definition);
    if (SliceQuery.same_former(demand, definition)
        && List.length(parts) == List.length(kids)) {
      Typ.rebuild(demand, List.map2(align_vars(ctx, keep), parts, kids))
      |> Option.value(~default=demand);
    } else {
      let unfolded = SliceQuery.whnf(ctx, definition);
      unfolded == definition
        ? demand : align_vars(ctx, keep, demand, unfolded);
    };
  };
};

let rec module_of = (ty: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(ty)) {
  | Parens(inner) => module_of(inner)
  | TypParamAp(head, _) => module_of(head)
  | ProdProjection(m, _) => Some(m)
  | _ => None
  };

let qualify_members = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  switch (module_of(ty)) {
  | None => ty
  | Some(m) =>
    let member = name =>
      (ProdProjection(m, Typ.temp(Label(name))): Typ.term) |> Typ.temp;
    let resolves = name =>
      !
        Typ.fast_equal(
          Typ.weak_head_normalize(ctx, member(name)),
          member(name),
        );
    Typ.map_term(
      ~f_typ=
        (continue, t: Typ.t) =>
          switch (Typ.term_of(t)) {
          | Var(name)
              when Ctx.lookup_alias(ctx, name) == None && resolves(name) =>
            member(name)
          | _ => continue(t)
          },
      Typ.weak_head_normalize(ctx, ty),
    );
  };

let instantiated_overlap =
    (ctx: Ctx.t, demand: Typ.t, occurrence: Typ.t, definition: Typ.t): Typ.t =>
  switch (Typ.term_of(definition)) {
  | TypFun(_) =>
    let unfolded =
      module_of(occurrence) == None
        ? SliceQuery.whnf(ctx, occurrence) : qualify_members(ctx, occurrence);
    let abstract = name =>
      switch (Ctx.lookup_tvar(ctx, name)) {
      | Some(Abstract) => true
      | _ => false
      };
    under_type_binders(
      definition,
      SliceQuery.overlap(
        ctx,
        align_vars(ctx, abstract, demand, unfolded),
        unfolded,
      ),
    );
  | _ => SliceQuery.overlap(ctx, demand, definition)
  };

let rec param_demand =
        (ctx: Ctx.t, param: string, demand: Typ.t, definition: Typ.t)
        : option(Typ.t) => {
  let demand = SliceQuery.strip(demand);
  let definition = SliceQuery.strip(definition);
  switch (Typ.term_of(definition)) {
  | _ when SliceQuery.is_gap(demand) => None
  | Var(name) when name == param => Some(demand)
  | _ =>
    let parts = Typ.children(demand);
    let kids = Typ.children(definition);
    if (SliceQuery.same_former(demand, definition)
        && List.length(parts) == List.length(kids)) {
      List.fold_left2(
        (found, part, kid) =>
          switch (found) {
          | Some(_) => found
          | None => param_demand(ctx, param, part, kid)
          },
        None,
        parts,
        kids,
      );
    } else {
      let unfolded = SliceQuery.whnf(ctx, definition);
      unfolded == definition
        ? None : param_demand(ctx, param, demand, unfolded);
    };
  };
};

let rec align_schema = (ctx: Ctx.t, schema: Typ.t, query: Typ.t): Typ.t => {
  let shape = SliceQuery.strip(schema);
  let query = SliceQuery.strip(query);
  let unfoldable =
    switch (Typ.term_of(shape), Typ.term_of(query)) {
    | (
        TypParamAp(_) | ProdProjection(_),
        Prod(_) | Arrow(_) | List(_) | Sum(_),
      ) =>
      true
    | (Var(name), Prod(_) | Arrow(_) | List(_) | Sum(_)) =>
      Ctx.lookup_alias(ctx, name) != None
    | _ => false
    };
  if (SliceQuery.is_gap(query)) {
    schema;
  } else if (SliceQuery.same_former(shape, query)) {
    let kids = Typ.children(shape);
    let parts = Typ.children(query);
    List.length(kids) == List.length(parts)
      ? Typ.rebuild(shape, List.map2(align_schema(ctx), kids, parts))
        |> Option.value(~default=schema)
      : schema;
  } else if (unfoldable) {
    let unfolded = SliceQuery.whnf(ctx, shape);
    unfolded == shape ? schema : align_schema(ctx, unfolded, query);
  } else {
    schema;
  };
};

let rec alias_body = (ty: Typ.t): Typ.t =>
  switch (Typ.term_of(ty)) {
  | TypFun(_, inner) => alias_body(inner)
  | _ => ty
  };

let rec alias_params = (ty: Typ.t): list(string) =>
  switch (Typ.term_of(ty)) {
  | TypFun(binder, inner) => TPat.tyvars_of(binder) @ alias_params(inner)
  | _ => []
  };

let qualified_name = (ty: Typ.t): option(string) =>
  switch (Typ.term_of(ty)) {
  | ProdProjection({term: Var(m), _}, {term: Label(t), _}) =>
    Some(m ++ "." ++ t)
  | _ => None
  };

let qualified_definition = (ctx: Ctx.t, ty: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(Typ.weak_head_normalize(ctx, ty))) {
  | Unknown(_) => None
  | _ => Some(qualify_members(ctx, ty))
  };

let module_members = (gamma: Ctx.t, m: string): (Ctx.t, list(string)) => {
  let prefix = m ++ ".";
  let n = String.length(prefix);
  List.fold_left(
    ((members, names), entry: Ctx.entry) =>
      switch (entry) {
      | TVarEntry({name, kind: Singleton(ty), _})
          when String.length(name) > n && String.sub(name, 0, n) == prefix =>
        let member = String.sub(name, n, String.length(name) - n);
        (
          SliceGamma.join(Ctx.empty, members, SliceGamma.alias(member, ty)),
          [name, ...names],
        );
      | _ => (members, names)
      },
    (SliceGamma.empty, []),
    gamma.entries,
  );
};

let head_name = (head: Typ.t): option(string) =>
  switch (Typ.term_of(head)) {
  | Var(name) => Some(name)
  | _ => qualified_name(head)
  };

let head_definition = (ctx: Ctx.t, head: Typ.t): option(Typ.t) =>
  switch (Typ.term_of(head)) {
  | Var(name) => Ctx.lookup_alias(ctx, name)
  | _ => qualified_definition(ctx, head)
  };

let rec alias_demands =
        (ctx: Ctx.t, ~omitted=Id.Set.empty, demand: Typ.t, ty: Typ.t): Ctx.t => {
  let named = (head: Typ.t, occurrence: Typ.t): Ctx.t =>
    switch (head_name(head), head_definition(ctx, head)) {
    | (Some(name), Some(definition)) =>
      let body =
        SliceQuery.is_gap(demand) || Typ.names_a_definition(ctx, demand)
          ? definition_shape(definition)
          : instantiated_overlap(ctx, demand, occurrence, definition);
      SliceGamma.alias(
        name,
        mask_definition(
          ctx,
          ~against=definition,
          SliceQuery.is_gap(demand) ? occurrence : demand,
          body,
        ),
      );
    | _ => SliceGamma.empty
    };
  if (Id.Set.mem(Typ.rep_id(ty), omitted)) {
    SliceGamma.empty;
  } else {
    switch (Typ.term_of(ty)) {
    | Parens(inner) => alias_demands(ctx, ~omitted, demand, inner)
    | Var(_) => named(ty, ty)
    | ProdProjection(_) when qualified_name(ty) != None => named(ty, ty)
    | TypParamAp(head, args) when head_name(head) != None =>
      let args =
        switch (Typ.term_of(SliceQuery.strip(args))) {
        | TypTuple(items) => items
        | _ => [args]
        };
      let params =
        switch (head_definition(ctx, head)) {
        | Some(definition) =>
          List.map(
            p => param_demand(ctx, p, demand, alias_body(definition)),
            alias_params(definition),
          )
        | None => []
        };
      let arg_demand = i =>
        switch (List.nth_opt(params, i)) {
        | Some(Some(d)) => d
        | _ => gap
        };
      List.fold_left(
        (acc, (i, arg)) =>
          SliceGamma.join(
            ctx,
            acc,
            alias_demands(ctx, ~omitted, arg_demand(i), arg),
          ),
        named(head, ty),
        List.mapi((i, arg) => (i, arg), args),
      );
    | _ =>
      let parts = Typ.children(SliceQuery.strip(demand));
      let kids = Typ.children(ty);
      let demands =
        List.length(parts) == List.length(kids)
          ? parts : List.map(_ => gap, kids);
      List.fold_left2(
        (acc, part, kid) =>
          SliceGamma.join(ctx, acc, alias_demands(ctx, ~omitted, part, kid)),
        SliceGamma.empty,
        demands,
        kids,
      );
    };
  };
};

let alias_shapes = (ctx: Ctx.t, ty: Typ.t): Ctx.t =>
  alias_demands(ctx, ty, ty);

let rec syn = (env: env, e: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  if (SliceQuery.is_gap(query)) {
    nothing(e);
  } else {
    switch (Exp.term_of(e)) {
    | Parens(inner)
    | Projector(_, inner) =>
      let r = syn(env, inner, query);
      r.kept ? r : nothing(e);
    | Var(x) => syn_var(env, e, x, query)
    | Constructor(name, _) => syn_ctor(env, e, name, query)
    | Ap(_, fn, arg) => syn_ap(env, e, fn, arg, query)
    | TypAp(fn, arg) => syn_typ_ap(env, e, fn, arg, query)
    | DeferredAp(fn, args) => syn_deferred_ap(env, e, fn, args, query)
    | Fun(p, body, _, _) => syn_lam(env, e, p, body, query)
    | TypAbs(binder, body, _) => syn_tlam(env, e, binder, body, query)
    | FixF(p, body, _) => syn_fix(env, e, p, body, query)
    | Tuple(items) => syn_tuple(env, e, items, query)
    | TupLabel(label, inner) => syn_tup_label(env, e, label, inner, query)
    | ListLit(items) => syn_list_lit(env, e, items, query)
    | Cons(head, tail) => syn_cons(env, e, head, tail, query)
    | ListConcat(left, right) => syn_list_concat(env, e, left, right, query)
    | Let(p, def, body) => syn_let(env, e, p, def, body, query)
    | TyAlias(binder, definition, body) =>
      syn_ty_alias(env, e, binder, definition, body, query)
    | Match(scrut, rules) => syn_match(env, e, scrut, rules, query)
    | If(cond, then_, else_) => syn_if(env, e, cond, then_, else_, query)
    | Seq(left, right) =>
      let r = syn(env, right, query);
      {
        ...r,
        omitted: union(r.omitted, omit_exp(left)),
      };
    | Asc(inner, ann) => syn_asc(env, e, inner, ann, query)
    | Use(_, body) =>
      let r = syn(env, body, query);
      {
        ...r,
        kept: true,
      };
    | Test(body) => {
        ...keep(ty_at(env, e)),
        omitted: omit_exp(body),
      }
    | HintedTest(hint, body) => {
        ...keep(ty_at(env, e)),
        omitted: union(omit_exp(hint), omit_exp(body)),
      }
    | Filter(kind, body) =>
      let r = syn(env, body, query);
      {
        ...r,
        kept: true,
        omitted: union(r.omitted, filter_kind_ids(kind)),
      };
    | UnOp(_, arg) => {
        ...keep(syn_ty_at(env, e)),
        omitted: omit_exp(arg),
      }
    | BinOp(_, left, right) => {
        ...keep(syn_ty_at(env, e)),
        omitted: union(omit_exp(left), omit_exp(right)),
      }
    | Dot(receiver, field) => syn_dot(env, e, receiver, field, query)
    | TupleExtension(left, right) =>
      syn_tuple_extension(env, e, left, right, query)
    | EmptyHole
    | MultiHole(_)
    | Invalid(_) => keep(gap)
    | Atom(c) =>
      switch (Operators.replace_literal(c, None, ctx.use_mode)) {
      | L(c) => keep(Typ.temp(Atom(Atom.cls_of_t(c))))
      | R(_) => keep(gap)
      }
    | Label(_)
    | ExplicitNonlabel
    | BuiltinFun(_)
    | LivelitName(_)
    | Undefined
    | Deferral(_)
    | DynamicErrorHole(_, _)
    | Closure(_, _)
    | DrvQuote(_, _) =>
      let psi = ty_at(env, e);
      {
        ...keep(psi),
        gamma: alias_shapes(ctx, psi),
      };
    | Forall(p, body) => {
        ...keep(ty_at(env, e)),
        omitted: union(omit_pat(p), omit_exp(body)),
      }
    | Theorem(p, def, body) =>
      let r = syn(env, body, query);
      {
        ...r,
        kept: true,
        omitted: unions([r.omitted, omit_pat(p), omit_exp(def)]),
      };
    | Module(items) =>
      syn_module(env, e, items, query, ~members=SliceGamma.empty)
    | ModuleExp(mp, def, body) =>
      syn_module_let(env, e, mp, def, body, query)
    | ProofObject(_) => keep(ty_at(env, e))
    };
  };
}

and filter_kind_ids = (kind: TermBase.stepper_filter_kind_t): Id.Set.t =>
  switch (kind) {
  | Filter({pat, _}) => omit_exp(pat)
  | Residue(_, _) => Id.Set.empty
  }

and syn_var = (env: env, e: Exp.t, x: Var.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let id =
    switch (Ctx.lookup_var(ctx, x)) {
    | Some({id, _}) => id
    | None => Id.invalid
    };
  {
    kept: true,
    omitted: Id.Set.empty,
    gamma: SliceGamma.var(~id, x, query),
    psi: query,
  };
}

and syn_ctor = (env: env, e: Exp.t, name: string, query: Typ.t): t =>
  switch (Ctx.lookup_ctr(ctx_at(env, e), name)) {
  | None when Ctx.lookup_var(ctx_at(env, e), name) != None =>
    syn_var(env, e, name, query)
  | None => {
      ...syn_known_ctor(env, e, name, query),
      gamma: SliceGamma.empty,
    }
  | Some(_) => syn_known_ctor(env, e, name, query)
  }

and syn_known_ctor = (env: env, e: Exp.t, name: string, query: Typ.t): t => {
  let (gamma, psi) =
    known_ctor(ctx_at(env, e), ty_at(env, e), name, query);
  {
    kept: true,
    omitted: Id.Set.empty,
    gamma,
    psi,
  };
}

and known_ctor =
    (ctx: Ctx.t, ctor_ty: Typ.t, name: string, query: Typ.t): (Ctx.t, Typ.t) => {
  let (_, schema) = peel_poly(SliceQuery.whnf(ctx, ctor_ty));
  let stripped = SliceQuery.strip(query);
  let (binder, demand) =
    switch (Typ.term_of(stripped)) {
    | Poly(binder, body) => (Some(binder), body)
    | _ => (None, stripped)
    };
  let applied =
    switch (Typ.term_of(schema)) {
    | Arrow(_, _) => true
    | _ => false
    };
  let (asked, result) =
    applied ? SliceQuery.arrow(ctx, demand) : (gap, demand);
  let payload =
    Typ.meet_gap(
      ctx,
      asked,
      SliceQuery.variant(ctx, result, name) |> Option.value(~default=gap),
    );
  let instantiated_explicitly =
    switch (binder) {
    | None => false
    | Some(b) =>
      List.exists(
        part => TPat.tyvar_of_utpat(part) != None,
        TPat.binders_of(b),
      )
    };
  let supplied =
    switch (Typ.term_of(SliceQuery.whnf(ctx, result))) {
    | Sum(_) =>
      switch (alias_of_ctr(ctx, name)) {
      | Some((alias, definition)) =>
        applied_alias(ctx, alias, definition, name, payload)
      | None => variant_only(ctx, result, name, payload)
      }
    | _ => result
    };
  let body = applied ? SliceQuery.mk_arrow(payload, supplied) : supplied;
  (
    ctr_demands(
      ~keep_payload=instantiated_explicitly,
      ~applied,
      ctx,
      name,
      asked,
      result,
    ),
    switch (binder) {
    | Some(binder) => SliceQuery.mk_poly(binder, body)
    | None => body
    },
  );
}

and instantiated = (ctx: Ctx.t, ty: Typ.t): Typ.t =>
  switch (Typ.term_of(SliceQuery.whnf(ctx, ty))) {
  | Poly(_, body) => instantiated(ctx, body)
  | _ => ty
  }

and syn_ap = (env: env, e: Exp.t, fn: Exp.t, arg: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let demand = SliceQuery.mk_arrow(gap, query);
  let fn_ty = ty_at(env, fn);
  let fn_query =
    switch (peel_poly(SliceQuery.whnf(ctx, fn_ty))) {
    | ([], _) => demand
    | (bound, schema) =>
      let (inlined, _) =
        Typ.collect_constraints(
          ~replace_bound=true,
          ctx,
          bound,
          schema,
          demand,
        );
      switch (Typ.term_of(SliceQuery.whnf(ctx, fn_ty))) {
      | Poly(binder, _) => SliceQuery.mk_poly(gap_tpat(binder), inlined)
      | _ => inlined
      };
    };
  let f = syn(env, fn, fn_query);
  let (_, cod) = SliceQuery.arrow(ctx, instantiated(ctx, f.psi));
  {
    kept: f.kept,
    omitted: union(f.omitted, omit_exp(arg)),
    gamma: f.gamma,
    psi: cod,
  };
}

and syn_typ_ap = (env: env, e: Exp.t, fn: Exp.t, arg: Typ.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  switch (Typ.term_of(SliceQuery.whnf(ctx, syn_ty_at(env, fn)))) {
  | Unknown(_) =>
    let f = syn(env, fn, SliceQuery.mk_poly(TPat.fresh(EmptyHole), query));
    {
      kept: f.kept,
      omitted: union(f.omitted, SliceQuery.omit_typ(ctx, gap, arg)),
      gamma: f.gamma,
      psi: snd(peel_poly(f.psi)),
    };
  | Poly(_) when SliceQuery.is_gap(syn_ty_at(env, e)) => nothing(e)
  | Poly(_) => syn_typ_ap_known(env, e, fn, arg, query)
  | _ => nothing(e)
  };
}

and syn_typ_ap_known =
    (env: env, e: Exp.t, fn: Exp.t, arg: Typ.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let fn_ty = SliceQuery.whnf(ctx, ty_at(env, fn));
  let (bound, schema) = peel_poly(fn_ty);
  let schema = align_schema(ctx, schema, query);
  let (inlined, constraints) =
    Typ.collect_constraints(~replace_bound=true, ctx, bound, schema, query);
  let body = schema_query(bound, schema, inlined);
  let fn_query =
    switch (Typ.term_of(fn_ty)) {
    | Poly(binder, _) =>
      SliceQuery.mk_poly(masked_binder(ctx, constraints, binder), body)
    | _ => body
    };
  let unbound_query =
    switch (Typ.term_of(fn_ty)) {
    | Poly(binder, _) => SliceQuery.mk_poly(binder, query)
    | _ => query
    };
  let f = syn(env, fn, bound == [] ? unbound_query : fn_query);
  let demands = List.map(binder_demand(ctx, constraints), bound);
  let arg_query =
    switch (Typ.term_of(arg), bound) {
    | (TypTuple(args), _) when List.length(args) == List.length(bound) =>
      Typ.temp(TypTuple(demands))
    | (_, [only]) => binder_demand(ctx, constraints, only)
    | _ => Typ.meet_gap_all(ctx, List.map(snd, constraints))
    };
  let written =
    switch (Typ.term_of(arg), bound) {
    | (TypTuple(args), _) when List.length(args) == List.length(bound) => args
    | (_, [_only]) => [arg]
    | _ => List.map(_ => gap, bound)
    };
  let binders =
    switch (Typ.term_of(fn_ty)) {
    | Poly(binder, _) => TPat.binders_of(binder)
    | _ => []
    };
  let (_, f_body) = peel_poly(f.psi);
  let psi =
    bound == []
      ? f_body
      : List.length(binders) == List.length(written)
        && List.length(binders) == List.length(demands)
          ? Typ.subst_many(
              List.map2(
                (w, d) => SliceQuery.overlap(ctx, d, w),
                written,
                demands,
              ),
              binders,
              f_body,
            )
          : inlined;
  let dropped = SliceQuery.omit_typ(ctx, arg_query, arg);
  {
    kept: f.kept,
    omitted: union(f.omitted, dropped),
    gamma:
      SliceGamma.join(
        ctx,
        SliceGamma.join(
          ctx,
          f.gamma,
          alias_demands(ctx, ~omitted=dropped, arg_query, arg),
        ),
        expanded_sum_demands(ctx, fn, schema, query),
      ),
    psi,
  };
}

and expanded_sum_demands =
    (ctx: Ctx.t, fn: Exp.t, schema: Typ.t, query: Typ.t): Ctx.t =>
  switch (Exp.term_of(fn)) {
  | Constructor(name, _) =>
    let result =
      switch (Typ.term_of(schema)) {
      | Arrow(_, _) => snd(SliceQuery.arrow(ctx, query))
      | _ => query
      };
    switch (Typ.term_of(SliceQuery.strip(result))) {
    | Sum(_) =>
      SliceGamma.without_ctrs(
        ctr_demands(~keep_payload=true, ctx, name, gap, result),
        [name],
      )
    | _ => SliceGamma.empty
    };
  | _ => SliceGamma.empty
  }

and syn_deferred_ap =
    (env: env, e: Exp.t, fn: Exp.t, args: list(Exp.t), query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let (deferred_dom, result) = SliceQuery.arrow(ctx, query);
  let supplied_count = List.length(List.filter(Exp.is_deferral, args));
  let demands = SliceQuery.prod(ctx, deferred_dom, supplied_count);
  let rec distribute = (args, demands) =>
    switch (args) {
    | [] => []
    | [arg, ...rest] =>
      if (Exp.is_deferral(arg)) {
        switch (demands) {
        | [] => [gap, ...distribute(rest, [])]
        | [demand, ...others] => [demand, ...distribute(rest, others)]
        };
      } else {
        [gap, ...distribute(rest, demands)];
      }
    };
  let fn_query =
    SliceQuery.mk_arrow(
      SliceQuery.mk_prod(distribute(args, demands)),
      result,
    );
  let f = syn(env, fn, fn_query);
  let omitted =
    List.fold_left(
      (acc, arg) => Exp.is_deferral(arg) ? acc : union(acc, omit_exp(arg)),
      f.omitted,
      args,
    );
  {
    kept: f.kept,
    omitted,
    gamma: f.gamma,
    psi: SliceQuery.overlap(ctx, query, ty_at(env, e)),
  };
}

and syn_lam = (env: env, e: Exp.t, p: Pat.t, body: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let (domain, codomain) = SliceQuery.arrow(ctx, query);
  let b = syn(env, body, codomain);
  let ps = slice_pat(env, p, ~query=domain, ~demands=b.gamma);
  {
    kept: true,
    omitted: union(b.omitted, ps.omitted),
    gamma:
      SliceGamma.join(
        ctx,
        ps.gamma,
        SliceGamma.without(b.gamma, binders(p)),
      ),
    psi: SliceQuery.mk_arrow(ps.supplied, b.psi),
  };
}

and syn_tlam =
    (env: env, e: Exp.t, binder: TPat.t, body: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let (_, inner) = SliceQuery.poly(ctx, query);
  let b = syn(env, body, inner);
  let names = TPat.tyvars_of(binder);
  let used =
    mentions_tvar(names, b.psi)
    || List.exists(
         name => List.mem(name, retained_tvars(b.omitted, body)),
         names,
       );
  {
    kept: true,
    omitted: union(b.omitted, used ? Id.Set.empty : tpat_omissions(binder)),
    gamma: SliceGamma.without_tvars(b.gamma, names),
    psi: SliceQuery.mk_poly(used ? binder : gap_tpat(binder), b.psi),
  };
}

and syn_fix = (env: env, _e: Exp.t, p: Pat.t, body: Exp.t, query: Typ.t): t => {
  let ps = slice_pat(env, p, ~query, ~demands=SliceGamma.empty);
  {
    kept: true,
    omitted: union(omit_exp(body), ps.omitted),
    gamma: ps.gamma,
    psi: ps.supplied,
  };
}

and syn_tuple = (env: env, e: Exp.t, items: list(Exp.t), query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let demands = tuple_demands(ctx, items, query);
  let results: list(t) =
    List.map2((item, demand) => syn(env, item, demand), items, demands);
  {
    kept: true,
    omitted: unions(List.map((r: t) => r.omitted, results)),
    gamma: SliceGamma.join_all(ctx, List.map((r: t) => r.gamma, results)),
    psi: SliceQuery.mk_prod(List.map((r: t) => r.psi, results)),
  };
}

and tuple_demands =
    (ctx: Ctx.t, items: list(Exp.t), query: Typ.t): list(Typ.t) => {
  let labels =
    List.map(
      (item: Exp.t) =>
        switch (Exp.term_of(item)) {
        | TupLabel({term: Label(name), _}, _) => Some(name)
        | _ => None
        },
      items,
    );
  let shadowed = shadowed_labels(labels);
  let positional = surviving_positions(ctx, shadowed, query);
  List.map2(
    ((label, dropped), demand) =>
      switch (label) {
      | Some(name) when dropped =>
        SliceQuery.is_gap(query) ? gap : SliceQuery.mk_tup_label(name, gap)
      | _ when dropped => gap
      | Some(name) =>
        let labelled = SliceQuery.labelled(ctx, query, name);
        SliceQuery.is_gap(labelled)
          ? demand : SliceQuery.mk_tup_label(name, labelled);
      | None => demand
      },
    List.combine(labels, shadowed),
    positional,
  );
}

and syn_tup_label =
    (env: env, e: Exp.t, label: Exp.t, inner: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let (name, payload) = SliceQuery.tup_label(ctx, query);
  let r = syn(env, inner, payload);
  {
    kept: true,
    omitted: r.omitted,
    gamma: r.gamma,
    psi:
      switch (name, Exp.term_of(label)) {
      | (Some(name), _) => SliceQuery.mk_tup_label(name, r.psi)
      | (None, Label(name)) => SliceQuery.mk_tup_label(name, r.psi)
      | _ => r.psi
      },
  };
}

and syn_list_lit = (env: env, e: Exp.t, items: list(Exp.t), query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let element = SliceQuery.list_elem(ctx, query);
  let (omitted, gamma, psi) =
    List.fold_left(
      ((omitted, gamma, psi), item) => {
        let residual = SliceQuery.residual(ctx, element, psi);
        let r = syn(env, item, residual);
        (
          union(omitted, r.omitted),
          SliceGamma.join(ctx, gamma, r.gamma),
          Typ.meet_gap(ctx, psi, own_psi(env, item, r)),
        );
      },
      (Id.Set.empty, SliceGamma.empty, gap),
      items,
    );
  {
    kept: true,
    omitted,
    gamma,
    psi: SliceQuery.mk_list(psi),
  };
}

and syn_cons = (env: env, e: Exp.t, head: Exp.t, tail: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let element = SliceQuery.list_elem(ctx, query);
  let h = syn(env, head, element);
  let supplied = SliceQuery.mk_list(own_syn_psi(env, head, h));
  let residual = SliceQuery.residual(ctx, query, supplied);
  let tl = syn(env, tail, residual);
  {
    kept: true,
    omitted: union(h.omitted, tl.omitted),
    gamma: SliceGamma.join(ctx, h.gamma, tl.gamma),
    psi: Typ.meet_gap(ctx, supplied, own_syn_psi(env, tail, tl)),
  };
}

and syn_list_concat =
    (env: env, e: Exp.t, left: Exp.t, right: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let shape = SliceQuery.mk_list(gap);
  let demand = SliceQuery.residual(ctx, query, shape);
  let l = syn(env, left, demand);
  let residual = SliceQuery.residual(ctx, demand, l.psi);
  let r = syn(env, right, residual);
  {
    kept: true,
    omitted: union(l.omitted, r.omitted),
    gamma: SliceGamma.join(ctx, l.gamma, r.gamma),
    psi: Typ.meet_gap(ctx, shape, Typ.meet_gap(ctx, l.psi, r.psi)),
  };
}

and syn_asc = (env: env, e: Exp.t, inner: Exp.t, ann: Typ.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let supplied = SliceQuery.overlap(ctx, query, ann);
  let residual = SliceQuery.residual(ctx, query, supplied);
  let r = syn(env, inner, residual);
  let dropped = SliceQuery.omit_typ(ctx, query, ann);
  {
    kept: true,
    omitted: union(r.omitted, dropped),
    gamma:
      SliceGamma.join(
        ctx,
        r.gamma,
        alias_demands(ctx, ~omitted=dropped, query, ann),
      ),
    psi: Typ.meet_gap(ctx, supplied, r.psi),
  };
}

and explains = (ctx: Ctx.t, query: Typ.t, psi: Typ.t): bool =>
  !SliceQuery.is_empty(SliceQuery.overlap(ctx, query, psi))
  || SliceQuery.is_empty(query)
  && !SliceQuery.is_gap(query)
  && !SliceQuery.is_gap(SliceQuery.whnf(ctx, psi))
  && Typ.meet(ctx, query, psi) != None
  || SliceQuery.is_empty(query)
  && !SliceQuery.is_gap(query)
  && !SliceQuery.is_gap(psi)
  && SliceQuery.formers_match(query, psi)

and syn_if =
    (
      env: env,
      e: Exp.t,
      cond: Exp.t,
      then_: Exp.t,
      else_: Exp.t,
      query: Typ.t,
    )
    : t => {
  let ctx = ctx_at(env, e);
  let branch = (b: Exp.t, q: Typ.t): t => {
    let r = syn(env, b, q);
    let b_ty = Typ.normalize(ctx, ty_at(env, b));
    let context_typed =
      !SliceQuery.is_gap(ana_at(env, b))
      && !SliceQuery.is_gap(b_ty)
      && Typ.fast_equal(b_ty, Typ.normalize(ctx, ana_at(env, b)))
      && explains(ctx, q, b_ty);
    explains(ctx, q, r.psi)
      ? r
      : context_typed
          ? witness_branch(env, b)
          : {
            kept: false,
            omitted: omit_exp(b),
            gamma: SliceGamma.empty,
            psi: gap,
          };
  };
  let then_ty = Typ.normalize(ctx, ty_at(env, then_));
  let else_ty = Typ.normalize(ctx, ty_at(env, else_));
  let else_first =
    !Typ.fast_equal(then_ty, else_ty)
    && (
      switch (Typ.meet(ctx, then_ty, else_ty)) {
      | Some(met) => Typ.fast_equal(Typ.normalize(ctx, met), else_ty)
      | None => false
      }
    );
  let (first, second) = else_first ? (else_, then_) : (then_, else_);
  let first_r = branch(first, query);
  let first_psi = own_psi(env, first, first_r);
  let residual =
    first_r.kept ? SliceQuery.residual(ctx, query, first_psi) : query;
  let second_r = branch(second, residual);
  let psi = Typ.meet_gap(ctx, first_psi, own_psi(env, second, second_r));
  let (t_, f_) = else_first ? (second_r, first_r) : (first_r, second_r);
  let fixed = ty_at(env, e);
  let differs = (b: Exp.t) =>
    !
      Typ.fast_equal(
        Typ.normalize(ctx, ty_at(env, b)),
        Typ.normalize(ctx, fixed),
      );
  let witness =
    SliceQuery.is_gap(ana_at(env, e))
    || SliceQuery.is_gap(SliceQuery.residual(ctx, query, psi))
      ? None : List.find_opt(differs, [then_, else_]);
  let (t_, f_, psi) =
    switch (witness) {
    | None => (t_, f_, psi)
    | Some(_) => (
        witness_branch(env, then_),
        witness_branch(env, else_),
        psi,
      )
    };
  {
    kept: true,
    omitted: unions([omit_exp(cond), t_.omitted, f_.omitted]),
    gamma: SliceGamma.join(ctx, t_.gamma, f_.gamma),
    psi,
  };
}

and syn_let =
    (env: env, e: Exp.t, p: Pat.t, def: Exp.t, body: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let b = syn(env, body, query);
  let ps = slice_pat(env, p, ~query=gap, ~demands=b.gamma);
  let def_query = SliceQuery.residual(ctx, ps.phi, ps.supplied);
  let d = syn(env, def, def_query);
  {
    kept: b.kept,
    omitted: unions([b.omitted, ps.omitted, d.omitted]),
    gamma:
      SliceGamma.join_all(
        ctx,
        [ps.gamma, d.gamma, SliceGamma.without(b.gamma, binders(p))],
      ),
    psi: b.psi,
  };
}

and syn_module_let =
    (
      env: env,
      e: Exp.t,
      mp: TermBase.mpat_t,
      def: Exp.t,
      body: Exp.t,
      query: Typ.t,
    )
    : t => {
  let ctx = ctx_at(env, e);
  let p = ExpandModule.mpat_to_pat(mp);
  let b = syn(env, body, query);
  let (members, qualified) = module_members_of(b.gamma, p);
  let ps = slice_pat(env, p, ~query=gap, ~demands=b.gamma);
  let def_query = SliceQuery.residual(ctx, ps.phi, ps.supplied);
  let d = syn_module_def(env, def, def_query, members);
  let named =
    qualified == [] ? ps.omitted : Id.Set.diff(ps.omitted, omit_pat(p));
  {
    kept: b.kept,
    omitted: unions([b.omitted, named, d.omitted]),
    gamma:
      SliceGamma.join_all(
        ctx,
        [
          ps.gamma,
          d.gamma,
          SliceGamma.without_tvars(
            SliceGamma.without(b.gamma, binders(p)),
            qualified,
          ),
        ],
      ),
    psi: b.psi,
  };
}

and module_members_of = (gamma: Ctx.t, p: Pat.t): (Ctx.t, list(string)) =>
  switch (binders(p)) {
  | [m] => module_members(gamma, m)
  | _ => (SliceGamma.empty, [])
  }

and syn_module_def = (env: env, def: Exp.t, query: Typ.t, members: Ctx.t): t =>
  switch (Exp.term_of(def)) {
  | Parens(inner) => syn_module_def(env, inner, query, members)
  | Module(items) when members.entries != [] =>
    syn_module(env, def, items, query, ~members)
  | _ => syn(env, def, query)
  }

and syn_ty_alias =
    (
      env: env,
      e: Exp.t,
      binder: TPat.t,
      definition: Typ.t,
      body: Exp.t,
      query: Typ.t,
    )
    : t => {
  let ctx = ctx_at(env, e);
  let names = TPat.tyvars_of(binder);
  let name =
    switch (TPat.alias_head(binder)) {
    | Some((name, _)) => name
    | None =>
      switch (names) {
      | [name, ..._] => name
      | [] => ""
      }
    };
  let body_ty = ty_at(env, body);
  let escapes =
    (
      switch (Typ.term_of(SliceQuery.strip(query))) {
      | TypFun(_) => true
      | _ => false
      }
    )
    && mentions_tvar([name], body_ty);
  let b = syn(env, body, escapes ? body_ty : query);
  let demand = SliceGamma.alias_demand(b.gamma, name);
  let demanded = Ctx.lookup_alias(b.gamma, name) != None;
  let own =
    demanded
      ? alias_omissions(ctx, ~gamma=b.gamma, demand, binder, definition)
      : Id.Set.empty;
  let omitted =
    demanded
      ? union(b.omitted, own)
      : unions([
          b.omitted,
          note(TPat.rep_id(binder)),
          note(Typ.rep_id(definition)),
        ]);
  {
    kept: b.kept,
    omitted,
    gamma:
      SliceGamma.join(
        ctx,
        SliceGamma.without_ctrs(
          SliceGamma.without_tvars(b.gamma, [name]),
          kept_constructors(omitted, definition),
        ),
        referenced_aliases(
          ctx,
          ~omitted=own,
          name,
          demanded,
          demand,
          definition,
        ),
      ),
    psi: b.psi,
  };
}

and referenced_aliases =
    (
      ctx: Ctx.t,
      ~omitted: Id.Set.t,
      name: string,
      demanded: bool,
      demand: Typ.t,
      definition: Typ.t,
    )
    : Ctx.t => {
  let body = alias_body;
  let params = alias_params;
  demanded && !SliceQuery.is_gap(body(demand))
    ? SliceGamma.without_tvars(
        alias_demands(
          ctx,
          ~omitted,
          align_vars(
            ctx,
            p => List.mem(p, params(demand)),
            body(demand),
            body(definition),
          ),
          body(definition),
        ),
        [name],
      )
    : SliceGamma.empty;
}

and syn_match =
    (
      env: env,
      e: Exp.t,
      scrut: Exp.t,
      rules: list((Pat.t, Exp.t)),
      query: Typ.t,
    )
    : t => {
  let ctx = ctx_at(env, e);
  let self_supplied = ((_, body): (Pat.t, Exp.t)) =>
    SliceQuery.is_gap(
      SliceQuery.residual(ctx, query, syn_ty_at(env, body)),
    );
  let ordered =
    List.filter(self_supplied, rules)
    @ List.filter(r => !self_supplied(r), rules);
  let (omitted, gamma, psi, scrut_demand) =
    List.fold_left(
      ((omitted, gamma, psi, scrut_demand), (p, body)) => {
        let residual =
          SliceQuery.is_gap(psi)
            ? query : SliceQuery.residual(ctx, query, psi);
        if (SliceQuery.is_gap(residual)) {
          (
            unions([omitted, omit_pat(p), omit_exp(body)]),
            gamma,
            psi,
            scrut_demand,
          );
        } else {
          let b = syn(env, body, residual);
          if (!explains(ctx, residual, b.psi)
              || !Typ.is_consistent(ctx, syn_ty_at(env, body), residual)) {
            (
              unions([omitted, omit_pat(p), omit_exp(body)]),
              gamma,
              psi,
              scrut_demand,
            );
          } else {
            let ps = slice_pat(env, p, ~query=gap, ~demands=b.gamma);
            (
              unions([omitted, ps.omitted, b.omitted]),
              SliceGamma.join_all(
                ctx,
                [gamma, ps.gamma, SliceGamma.without(b.gamma, binders(p))],
              ),
              Typ.meet_gap(ctx, psi, b.psi),
              Typ.meet_gap(
                ctx,
                scrut_demand,
                SliceQuery.residual(ctx, ps.phi, ps.supplied),
              ),
            );
          };
        };
      },
      (Id.Set.empty, SliceGamma.empty, gap, gap),
      ordered,
    );
  let fixed = ty_at(env, e);
  let differs = (body: Exp.t) =>
    !
      Typ.fast_equal(
        Typ.normalize(ctx, ty_at(env, body)),
        Typ.normalize(ctx, fixed),
      );
  let witnessed =
    !SliceQuery.is_gap(ana_at(env, e))
    && !SliceQuery.is_gap(SliceQuery.residual(ctx, query, psi))
    && List.exists(((_, body)) => differs(body), rules);
  let (omitted, gamma, psi) =
    witnessed
      ? List.fold_left(
          ((omitted, gamma, psi), (p, body)) => {
            let b = witness_branch(env, body);
            let ps = slice_pat(env, p, ~query=gap, ~demands=b.gamma);
            (
              unions([omitted, ps.omitted, b.omitted]),
              SliceGamma.join_all(
                ctx,
                [gamma, ps.gamma, SliceGamma.without(b.gamma, binders(p))],
              ),
              psi,
            );
          },
          (Id.Set.empty, SliceGamma.empty, psi),
          rules,
        )
      : (omitted, gamma, psi);
  let s = syn(env, scrut, scrut_demand);
  {
    kept: true,
    omitted: union(omitted, s.omitted),
    gamma: SliceGamma.join(ctx, gamma, s.gamma),
    psi,
  };
}

and syn_dot =
    (env: env, e: Exp.t, receiver: Exp.t, field: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let receiver_ty = Typ.desugar_sig(ctx, ty_at(env, receiver));
  let field_name =
    switch (Exp.term_of(field)) {
    | Label(name)
    | Var(name) => Some(name)
    | _ => None
    };
  let tuple_demand = (receiver_ty: Typ.t, query: Typ.t) => {
    let labels = Typ.get_labels(ctx, receiver_ty);
    switch (field_name) {
    | None => gap
    | Some(name) when labels == [] => SliceQuery.mk_tup_label(name, query)
    | Some(name) =>
      SliceQuery.mk_prod(
        List.map(
          fun
          | Some(label) when label == name =>
            SliceQuery.mk_tup_label(label, query)
          | Some(_)
          | None => gap,
          labels,
        ),
      )
    };
  };
  let demand =
    switch (Typ.term_of(Typ.normalize(ctx, receiver_ty))) {
    | List(_) when SliceQuery.is_gap(query) => gap
    | List({term: Prod(_), _} as element) =>
      SliceQuery.mk_list(
        tuple_demand(element, SliceQuery.list_elem(ctx, query)),
      )
    | List(_) => SliceQuery.mk_list(gap)
    | _ => tuple_demand(receiver_ty, query)
    };
  let r = syn(env, receiver, demand);
  {
    kept: true,
    omitted: r.omitted,
    gamma: r.gamma,
    psi: SliceQuery.overlap(ctx, query, syn_ty_at(env, e)),
  };
}

and syn_tuple_extension =
    (env: env, e: Exp.t, left: Exp.t, right: Exp.t, query: Typ.t): t => {
  let ctx = ctx_at(env, e);
  let labels_of = (side: Exp.t) => Typ.get_labels(ctx, ty_at(env, side));
  let left_labels = labels_of(left);
  let right_labels = labels_of(right);
  let unlabelled =
    List.for_all(label => label == None, left_labels @ right_labels);
  let positions =
    SliceQuery.prod(
      ctx,
      query,
      List.length(left_labels) + List.length(right_labels),
    );
  let unnamed_at = index =>
    switch (List.nth_opt(positions, index)) {
    | Some(part) =>
      switch (Typ.term_of(SliceQuery.strip(part))) {
      | TupLabel(label, inner) when SliceQuery.is_gap(label) => inner
      | _ => gap
      }
    | None => gap
    };
  let positional_at = index =>
    switch (List.nth_opt(positions, index)) {
    | Some(part) =>
      switch (Typ.term_of(SliceQuery.strip(part))) {
      | TupLabel(label, inner) when SliceQuery.is_gap(label) => inner
      | TupLabel(_) => gap
      | _ => part
      }
    | None => gap
    };
  let restrict =
      (~overridden=[], ~offset=0, labels: list(option(string)), demand) =>
    labels == []
      ? SliceQuery.is_gap(query) ? gap : SliceQuery.mk_prod([])
      : SliceQuery.mk_prod(
          List.mapi(
            index =>
              fun
              | Some(label) when List.mem(Some(label), overridden) =>
                SliceQuery.mk_tup_label(label, gap)
              | Some(label) => {
                  let named = SliceQuery.labelled(ctx, demand, label);
                  SliceQuery.mk_tup_label(
                    label,
                    SliceQuery.is_gap(named)
                      ? unnamed_at(offset + index) : named,
                  );
                }
              | None => positional_at(offset + index),
            labels,
          ),
        );
  let (left_query, right_query) =
    if (unlabelled) {
      let parts =
        SliceQuery.prod(
          ctx,
          query,
          List.length(left_labels) + List.length(right_labels),
        );
      let take = (n, items) => List.filteri((i, _) => i < n, items);
      let drop = (n, items) => List.filteri((i, _) => i >= n, items);
      (
        SliceQuery.mk_prod(take(List.length(left_labels), parts)),
        SliceQuery.mk_prod(drop(List.length(left_labels), parts)),
      );
    } else {
      (
        restrict(~overridden=right_labels, left_labels, query),
        restrict(~offset=List.length(left_labels), right_labels, query),
      );
    };
  let l = syn(env, left, left_query);
  let r = syn(env, right, right_query);
  {
    kept: true,
    omitted: union(l.omitted, r.omitted),
    gamma: SliceGamma.join(ctx, l.gamma, r.gamma),
    psi: Typ.meet_gap(ctx, l.psi, r.psi),
  };
}

and slice_pat =
    (env: env, p: Pat.t, ~query: Typ.t, ~demands: Ctx.t): pat_slice => {
  let ctx = pat_ctx_at(env, p);
  let composite = (~omitted, ~gamma, ~phi, ~supplied) =>
    pat_keep(~query, ~phi)
      ? {
        kept: true,
        omitted,
        gamma,
        phi,
        supplied,
      }
      : nothing_pat(p);
  let plain = (~supplied=gap, ()) =>
    SliceQuery.is_gap(query)
      ? nothing_pat(p)
      : {
        kept: true,
        omitted: Id.Set.empty,
        gamma: SliceGamma.empty,
        phi: gap,
        supplied,
      };
  switch (Pat.term_of(p)) {
  | Parens(inner)
  | Projector(_, inner) =>
    let r = slice_pat(env, inner, ~query, ~demands);
    r.kept ? r : nothing_pat(p);
  | Var(x) =>
    let phi = SliceGamma.demand(demands, x);
    SliceQuery.is_gap(phi)
      ? nothing_pat(p)
      : {
        kept: true,
        omitted: Id.Set.empty,
        gamma: SliceGamma.empty,
        phi,
        supplied: gap,
      };
  | Wild
  | EmptyHole
  | Invalid(_)
  | MultiHole(_) => plain()
  | Atom(_) => plain(~supplied=pat_syn_ty_at(env, p), ())
  | Label(_)
  | ExplicitNonlabel => {
      kept: true,
      omitted: Id.Set.empty,
      gamma: SliceGamma.empty,
      phi: gap,
      supplied: pat_ty_at(env, p),
    }
  | Tuple(items) =>
    let queries = pat_tuple_demands(ctx, items, query);
    let results =
      List.map2(
        (item, q) => slice_pat(env, item, ~query=q, ~demands),
        items,
        queries,
      );
    composite(
      ~omitted=unions(List.map((r: pat_slice) => r.omitted, results)),
      ~gamma=
        SliceGamma.join_all(
          ctx,
          List.map((r: pat_slice) => r.gamma, results),
        ),
      ~phi={
        let phis = List.map((r: pat_slice) => r.phi, results);
        List.for_all(is_demandless, phis) ? gap : SliceQuery.mk_prod(phis);
      },
      ~supplied=
        SliceQuery.mk_prod(List.map((r: pat_slice) => r.supplied, results)),
    );
  | TupLabel(label, inner) =>
    let (name, payload) = SliceQuery.tup_label(ctx, query);
    let r = slice_pat(env, inner, ~query=payload, ~demands);
    let wrap = (ty: Typ.t) =>
      switch (name, Pat.term_of(label)) {
      | (Some(name), _) => SliceQuery.mk_tup_label(name, ty)
      | (None, Label(name)) => SliceQuery.mk_tup_label(name, ty)
      | _ => ty
      };
    let phi = SliceQuery.is_gap(r.phi) ? gap : wrap(r.phi);
    pat_keep(~query, ~phi)
      ? {
        kept: true,
        omitted: r.omitted,
        gamma: r.gamma,
        phi,
        supplied: wrap(r.supplied),
      }
      : {
        kept: false,
        omitted: omit_pat(inner),
        gamma: SliceGamma.empty,
        phi: gap,
        supplied: wrap(gap),
      };
  | ListLit(items) =>
    let element = SliceQuery.list_elem(ctx, query);
    let first =
      List.map(
        item => slice_pat(env, item, ~query=element, ~demands),
        items,
      );
    let need =
      Typ.meet_gap_all(ctx, List.map((r: pat_slice) => r.phi, first));
    let (results, _) =
      List.fold_left(
        ((results, supplied), item) => {
          let asked =
            Typ.meet_gap(
              ctx,
              element,
              SliceQuery.residual(ctx, need, supplied),
            );
          let r = slice_pat(env, item, ~query=asked, ~demands);
          (results @ [r], Typ.meet_gap(ctx, supplied, r.supplied));
        },
        ([], gap),
        items,
      );
    composite(
      ~omitted=unions(List.map((r: pat_slice) => r.omitted, results)),
      ~gamma=
        SliceGamma.join_all(
          ctx,
          List.map((r: pat_slice) => r.gamma, results),
        ),
      ~phi={
        let element =
          Typ.meet_gap_all(ctx, List.map((r: pat_slice) => r.phi, results));
        is_demandless(element) ? gap : SliceQuery.mk_list(element);
      },
      ~supplied=
        SliceQuery.mk_list(
          Typ.meet_gap_all(
            ctx,
            List.map((r: pat_slice) => r.supplied, results),
          ),
        ),
    );
  | Cons(head, tail) =>
    let t = slice_pat(env, tail, ~query, ~demands);
    let element = SliceQuery.list_elem(ctx, Typ.meet_gap(ctx, query, t.phi));
    let h = slice_pat(env, head, ~query=element, ~demands);
    composite(
      ~omitted=union(h.omitted, t.omitted),
      ~gamma=SliceGamma.join(ctx, h.gamma, t.gamma),
      ~phi=
        is_demandless(h.phi)
          ? t.phi : Typ.meet_gap(ctx, SliceQuery.mk_list(h.phi), t.phi),
      ~supplied=
        Typ.meet_gap(ctx, SliceQuery.mk_list(h.supplied), t.supplied),
    );
  | Asc({term: Ap(head, arg), _}, ann)
      when
        switch (Pat.term_of(head)) {
        | Var(_) => true
        | _ => false
        } =>
    let h = slice_pat(env, head, ~query, ~demands);
    let (domain, codomain) =
      SliceQuery.arrow(ctx, Typ.meet_gap(ctx, query, h.phi));
    let a = slice_pat(env, arg, ~query=domain, ~demands);
    let supplied =
      SliceQuery.mk_arrow(
        a.supplied,
        SliceQuery.overlap(ctx, codomain, ann),
      );
    if (!h.kept && SliceQuery.is_gap(codomain)) {
      nothing_pat(p);
    } else {
      {
        kept: true,
        omitted:
          unions([
            h.omitted,
            a.omitted,
            SliceQuery.omit_typ(ctx, codomain, ann),
          ]),
        gamma: SliceGamma.join(ctx, h.gamma, a.gamma),
        phi: h.phi,
        supplied,
      };
    };
  | Asc(inner, ann) =>
    let r = slice_pat(env, inner, ~query=gap, ~demands);
    let rec binds_only = (p: Pat.t) =>
      switch (Pat.term_of(p)) {
      | Var(_) => true
      | Parens(inner)
      | Projector(_, inner) => binds_only(inner)
      | _ => false
      };
    let demanded =
      is_demandless(r.phi)
      || !binds_only(inner)
      && !Typ.is_consistent(ctx, r.phi, Typ.desugar_sig(ctx, ann))
        ? query : Typ.meet_gap(ctx, query, r.phi);
    let rec constructed = (p: Pat.t) =>
      switch (Pat.term_of(p)) {
      | Constructor(_, _) => true
      | Parens(inner)
      | Projector(_, inner) => constructed(inner)
      | Ap(head, _) => constructed(head)
      | _ => false
      };
    let ann_query =
      constructed(inner)
        ? Typ.subtract_uncollapsed(ctx, demanded, r.supplied) : demanded;
    if (!r.kept && SliceQuery.is_gap(ann_query)) {
      nothing_pat(p);
    } else {
      {
        kept: true,
        omitted: union(r.omitted, SliceQuery.omit_typ(ctx, ann_query, ann)),
        gamma:
          SliceGamma.join(
            ctx,
            r.gamma,
            alias_demands(
              ctx,
              ~omitted=SliceQuery.omit_typ(ctx, ann_query, ann),
              ann_query,
              ann,
            ),
          ),
        phi: r.phi,
        supplied:
          SliceQuery.overlap(ctx, ann_query, Typ.desugar_sig(ctx, ann)),
      };
    };
  | Constructor(name, _) =>
    slice_ctor_pat(env, p, name, None, ~query, ~demands)
  | Ap(head, arg) =>
    switch (Pat.term_of(head)) {
    | Constructor(name, _) =>
      slice_ctor_pat(env, p, name, Some(arg), ~query, ~demands)
    | _ =>
      let h = slice_pat(env, head, ~query, ~demands);
      let a = slice_pat(env, arg, ~query=gap, ~demands);
      composite(
        ~omitted=union(h.omitted, a.omitted),
        ~gamma=SliceGamma.join(ctx, h.gamma, a.gamma),
        ~phi=h.phi,
        ~supplied=h.supplied,
      );
    }
  };
}

and pat_tuple_demands =
    (ctx: Ctx.t, items: list(Pat.t), query: Typ.t): list(Typ.t) => {
  let labels =
    List.map(
      (item: Pat.t) =>
        switch (Pat.term_of(item)) {
        | TupLabel({term: Label(name), _}, _) => Some(name)
        | _ => None
        },
      items,
    );
  let shadowed = shadowed_labels(labels);
  let positional = surviving_positions(ctx, shadowed, query);
  List.map2(
    ((label, dropped), demand) =>
      switch (label) {
      | Some(name) when dropped =>
        SliceQuery.is_gap(query) ? gap : SliceQuery.mk_tup_label(name, gap)
      | _ when dropped => gap
      | Some(name) =>
        let labelled = SliceQuery.labelled(ctx, query, name);
        SliceQuery.is_gap(labelled)
          ? demand : SliceQuery.mk_tup_label(name, labelled);
      | None => demand
      },
    List.combine(labels, shadowed),
    positional,
  );
}

and shadowed_labels = (labels: list(option(string))): list(bool) =>
  List.mapi(
    (index, label) =>
      switch (label) {
      | None => false
      | Some(name) =>
        List.exists(
          earlier => earlier == Some(name),
          List.filteri((j, _) => j < index, labels),
        )
      },
    labels,
  )

and surviving_positions =
    (ctx: Ctx.t, shadowed: list(bool), query: Typ.t): list(Typ.t) => {
  let survivors = List.length(List.filter(dropped => !dropped, shadowed));
  let (demands, _) =
    List.fold_left(
      ((acc, remaining), dropped) =>
        switch (dropped, remaining) {
        | (true, _)
        | (false, []) => ([gap, ...acc], remaining)
        | (false, [next, ...rest]) => ([next, ...acc], rest)
        },
      ([], SliceQuery.prod(ctx, query, survivors)),
      shadowed,
    );
  List.rev(demands);
}

and alias_named_by =
    (ctx: Ctx.t, ty: Typ.t, ctor: string): option((string, Typ.t)) => {
  let head =
    switch (Typ.term_of(SliceQuery.strip(ty))) {
    | Var(name) => Some(name)
    | TypParamAp({term: Var(name), _}, _) => Some(name)
    | _ => None
    };
  switch (head) {
  | None => None
  | Some(name) =>
    switch (Ctx.lookup_alias(ctx, name)) {
    | Some(definition)
        when
          SliceQuery.variant(ctx, definition, ctor) != None
          || variant_payload(definition, ctor) != gap =>
      Some((name, definition))
    | _ => None
    }
  };
}

and slice_ctor_pat =
    (
      env: env,
      p: Pat.t,
      name: string,
      arg: option(Pat.t),
      ~query: Typ.t,
      ~demands: Ctx.t,
    )
    : pat_slice => {
  let ctx = pat_ctx_at(env, p);
  let (_, pat_schema) = peel_poly(SliceQuery.whnf(ctx, pat_ty_at(env, p)));
  switch (arg, Typ.term_of(pat_schema)) {
  | (None, Arrow(_, _)) when SliceQuery.is_gap(query) => nothing_pat(p)
  | (None, Arrow(_, _)) =>
    let (gamma, psi) = known_ctor(ctx, pat_ty_at(env, p), name, query);
    {
      kept: true,
      omitted: Id.Set.empty,
      gamma,
      phi: psi,
      supplied: psi,
    };
  | _ => slice_applied_ctor_pat(env, p, ctx, name, arg, ~query, ~demands)
  };
}

and slice_applied_ctor_pat =
    (
      env: env,
      p: Pat.t,
      ctx: Ctx.t,
      name: string,
      arg: option(Pat.t),
      ~query: Typ.t,
      ~demands: Ctx.t,
    )
    : pat_slice => {
  let payload_query =
    SliceQuery.variant(ctx, query, name) |> Option.value(~default=gap);
  let a =
    switch (arg) {
    | None => {
        kept: false,
        omitted: Id.Set.empty,
        gamma: SliceGamma.empty,
        phi: gap,
        supplied: gap,
      }
    | Some(arg) => slice_pat(env, arg, ~query=payload_query, ~demands)
    };
  let supplies_shape =
    !SliceQuery.is_gap(query)
    && (
      Ctx.lookup_ctr(ctx, name) != None
      || SliceQuery.variant(ctx, query, name) != None
    )
    && explains(ctx, query, pat_syn_ty_at(env, p));
  if (!a.kept && !supplies_shape) {
    nothing_pat(p);
  } else {
    let payload_supplied =
      Typ.meet_gap(
        ctx,
        a.supplied,
        SliceQuery.overlap(ctx, a.phi, ctr_payload_ty(ctx, name)),
      );
    let annotated = alias_named_by(ctx, pat_ty_at(env, p), name);
    switch (alias_of_ctr(ctx, name)) {
    | None => {
        kept: true,
        omitted: a.omitted,
        gamma: a.gamma,
        phi: a.phi,
        supplied: a.supplied,
      }
    | Some((scoped, scoped_definition)) =>
      let shadowed =
        switch (annotated) {
        | Some((found, _)) => found != scoped
        | None => false
        };
      let (alias, definition) =
        switch (annotated) {
        | Some(resolved) when shadowed => resolved
        | _ => (scoped, scoped_definition)
        };
      {
        kept: true,
        omitted: a.omitted,
        gamma:
          SliceGamma.join(
            ctx,
            a.gamma,
            ctr_demands(
              ~resolved=Some((alias, definition)),
              ctx,
              name,
              switch (Typ.term_of(SliceQuery.strip(query))) {
              | Sum(_) => Typ.meet_gap(ctx, payload_query, a.phi)
              | _ => a.phi
              },
              gap,
            ),
          ),
        phi: applied_alias(ctx, alias, definition, name, a.phi),
        supplied:
          applied_alias(ctx, alias, definition, name, payload_supplied),
      };
    };
  };
}

and exp_children = (e: Exp.t): list(Exp.t) =>
  switch (Exp.term_of(e)) {
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | Undefined
  | Deferral(_)
  | Atom(_)
  | DrvQuote(_, _)
  | Constructor(_, _)
  | Label(_)
  | ExplicitNonlabel
  | LivelitName(_)
  | Var(_)
  | BuiltinFun(_) => []
  | Module(items) =>
    List.filter_map(
      (item: Mod.t) =>
        switch (item.term) {
        | ModLet(_, inner)
        | ModExp(inner)
        | ModuleMod(_, inner) => Some(inner)
        | _ => None
        },
      items,
    )
  | DynamicErrorHole(inner, _)
  | ProofObject(inner)
  | Forall(_, inner)
  | Closure(_, inner)
  | Parens(inner)
  | Projector(_, inner)
  | Test(inner)
  | TypAp(inner, _)
  | Asc(inner, _)
  | Use(_, inner)
  | TyAlias(_, _, inner)
  | UnOp(_, inner)
  | TypAbs(_, inner, _)
  | FixF(_, inner, _)
  | Fun(_, inner, _, _) => [inner]
  | Filter(kind, inner) =>
    switch (kind) {
    | Filter({pat, _}) => [pat, inner]
    | Residue(_, _) => [inner]
    }
  | Ap(_, left, right)
  | BinOp(_, left, right)
  | Cons(left, right)
  | ListConcat(left, right)
  | Seq(left, right)
  | HintedTest(left, right)
  | TupLabel(left, right)
  | Dot(left, right)
  | TupleExtension(left, right)
  | Theorem(_, left, right)
  | ModuleExp(_, left, right)
  | Let(_, left, right) => [left, right]
  | DeferredAp(fn, args) => [fn, ...args]
  | ListLit(items)
  | Tuple(items) => items
  | If(cond, then_, else_) => [cond, then_, else_]
  | Match(scrut, rules) => [scrut, ...List.map(snd, rules)]
  }

and tvar_occurrences = (names: list(string), ty: Typ.t): Id.Set.t =>
  switch (Typ.term_of(ty)) {
  | Var(name) when List.mem(name, names) => note(Typ.rep_id(ty))
  | _ =>
    List.fold_left(
      (acc, child) => union(acc, tvar_occurrences(names, child)),
      Id.Set.empty,
      Typ.children(ty),
    )
  }

and ctr_result_types = (ctx: Ctx.t, gamma: Ctx.t, alias: string): list(Typ.t) =>
  List.filter_map(
    (entry: Ctx.entry) =>
      switch (entry) {
      | ConstructorEntry({name, typ, _}) =>
        switch (alias_of_ctr(ctx, name)) {
        | Some((found, _)) when found == alias =>
          let (_, schema) = peel_poly(typ);
          switch (Typ.term_of(schema)) {
          | Arrow(_, result) => Some(result)
          | _ => Some(schema)
          };
        | _ => None
        }
      | _ => None
      },
    gamma.entries,
  )

and alias_kept_params =
    (~gamma=Ctx.empty, ~ctx=Ctx.empty, demand: Typ.t, binder: TPat.t)
    : list(string) => {
  let rec body = (ty: Typ.t): Typ.t =>
    switch (Typ.term_of(ty)) {
    | TypFun(_, inner) => body(inner)
    | _ => ty
    };
  switch (TPat.alias_head(binder)) {
  | Some((alias, params)) =>
    let mentioned = [body(demand), ...ctr_result_types(ctx, gamma, alias)];
    List.filter_map(
      param =>
        switch (TPat.tyvar_of_utpat(param)) {
        | Some(name)
            when List.exists(ty => mentions_tvar([name], ty), mentioned) =>
          Some(name)
        | _ => None
        },
      params,
    );
  | None => []
  };
}

and alias_omissions =
    (
      ctx: Ctx.t,
      ~gamma=Ctx.empty,
      ~in_module=false,
      demand: Typ.t,
      binder: TPat.t,
      definition: Typ.t,
    )
    : Id.Set.t => {
  let body_omitted = SliceQuery.omit_typ(ctx, demand, definition);
  let params =
    switch (TPat.alias_head(binder)) {
    | Some((_, params)) => List.filter_map(TPat.tyvar_of_utpat, params)
    | None => []
    };
  let surviving =
    in_module && constructors_demanded(gamma, definition)
      ? params
      : params
        |> List.filter(name =>
             survives_in(body_omitted, name, definition)
             || !survives_in(Id.Set.empty, name, definition)
             && constructors_demanded(gamma, definition)
           );
  union(
    body_omitted,
    alias_binder_omissions(~gamma, ~ctx, ~also=surviving, demand, binder),
  );
}

and defined_constructors = (ty: Typ.t): list(string) =>
  switch (Typ.term_of(SliceQuery.strip(ty))) {
  | TypFun(_, body)
  | Rec(_, body) => defined_constructors(body)
  | Sum(variants) =>
    List.filter_map(
      fun
      | ConstructorMap.Variant(name, _, _) => Some(name)
      | ConstructorMap.BadEntry(_) => None,
      variants,
    )
  | _ => []
  }

and kept_constructors = (omitted: Id.Set.t, ty: Typ.t): list(string) =>
  Id.Set.mem(Typ.rep_id(ty), omitted)
    ? []
    : (
      switch (Typ.term_of(ty)) {
      | Parens(inner)
      | TypFun(_, inner)
      | Rec(_, inner) => kept_constructors(omitted, inner)
      | Sum(variants) =>
        List.filter_map(
          fun
          | ConstructorMap.Variant(name, ann, _)
              when !Id.Set.mem(SliceQuery.variant_id(ann.ids), omitted) =>
            Some(name)
          | _ => None,
          variants,
        )
      | _ => []
      }
    )

and shadowed_constructors =
    (gamma: Ctx.t, name: string, defined: list(string)): bool =>
  List.exists(
    ctr => !List.mem(ctr, defined),
    defined_constructors(SliceGamma.alias_demand(gamma, name)),
  )

and constructors_demanded = (gamma: Ctx.t, definition: Typ.t): bool => {
  let defined = defined_constructors(definition);
  List.exists(
    (entry: Ctx.entry) =>
      switch (entry) {
      | ConstructorEntry({name, typ, _}) when List.mem(name, defined) =>
        let (_, schema) = peel_poly(typ);
        let result =
          switch (Typ.term_of(schema)) {
          | Arrow(_, result) => result
          | _ => schema
          };
        !SliceQuery.is_gap(result);
      | _ => false
      },
    gamma.entries,
  );
}

and survives_in = (omitted: Id.Set.t, name: string, ty: Typ.t): bool =>
  !Id.Set.mem(Typ.rep_id(ty), omitted)
  && (
    switch (Typ.term_of(ty)) {
    | Var(found) => found == name
    | _ => List.exists(survives_in(omitted, name), Typ.children(ty))
    }
  )

and alias_binder_omissions =
    (
      ~gamma=Ctx.empty,
      ~ctx=Ctx.empty,
      ~also=[],
      demand: Typ.t,
      binder: TPat.t,
    )
    : Id.Set.t => {
  let kept = also @ alias_kept_params(~gamma, ~ctx, demand, binder);
  switch (TPat.alias_head(binder)) {
  | Some((_, params)) when params != [] =>
    List.fold_left(
      (acc, param) =>
        switch (TPat.tyvar_of_utpat(param)) {
        | Some(name) when List.mem(name, kept) => acc
        | _ => union(acc, note(TPat.rep_id(param)))
        },
      Id.Set.empty,
      params,
    )
  | _ => Id.Set.empty
  };
}

and alias_name = (binder: TPat.t): string =>
  switch (TPat.alias_head(binder)) {
  | Some((name, _)) => name
  | None =>
    switch (TPat.tyvars_of(binder)) {
    | [name, ..._] => name
    | [] => ""
    }
  }

and witness_branch = (env: env, b: Exp.t): t => {
  let r = syn(env, b, ty_at(env, b));
  Id.Set.mem(Exp.rep_id(b), r.omitted)
    ? {
      ...r,
      kept: true,
      omitted:
        union(
          Id.Set.remove(Exp.rep_id(b), r.omitted),
          sibling_omissions(b, b),
        ),
    }
    : r;
}

and sibling_omissions = (e: Exp.t, child: Exp.t): Id.Set.t =>
  List.fold_left(
    (acc, c) =>
      Exp.rep_id(c) == Exp.rep_id(child) ? acc : union(acc, omit_exp(c)),
    Id.Set.empty,
    exp_children(e),
  )

and focused = (env: env, e: Exp.t, descent: list(Id.t), query: Typ.t): t => {
  let (r, _) =
    ana_up_from(
      env,
      e,
      descent,
      at => {
        let r = syn(env, at, query);
        (r, SliceQuery.residual(ctx_at(env, at), query, r.psi));
      },
    );
  r;
}

and lam_residual = (env: env, e: Exp.t, child: Exp.t, inner: t): Typ.t =>
  switch (Exp.term_of(e)) {
  | Fun(p, body, _, _) when Exp.rep_id(body) == Exp.rep_id(child) =>
    let ps = slice_pat(env, p, ~query=gap, ~demands=inner.gamma);
    SliceQuery.residual(ctx_at(env, e), ps.phi, ps.supplied);
  | _ => gap
  }

and climb =
    (env: env, e: Exp.t, child: Exp.t, inner: t, demand: Typ.t): (t, Typ.t) => {
  let pending = lam_residual(env, e, child, inner);
  let (r, up) =
    SliceQuery.is_gap(demand)
      ? (discharge(env, e, child, inner), gap)
      : ana_step(env, e, child, inner, demand);
  let up =
    switch (Exp.term_of(e)) {
    | Module(items) =>
      member_residuals(env, e, items, child, inner, demand)
      |> Option.value(~default=up)
    | _ => up
    };
  SliceQuery.is_gap(pending)
    ? (r, up) : (r, SliceQuery.mk_arrow(pending, demand));
}

and member_residuals =
    (
      env: env,
      e: Exp.t,
      items: list(Mod.t),
      child: Exp.t,
      inner: t,
      demand: Typ.t,
    )
    : option(Typ.t) => {
  let ctx = ctx_at(env, e);
  let is_child = (c: Exp.t) => Exp.rep_id(c) == Exp.rep_id(child);
  let holds = (item: Mod.t) =>
    switch (item.term) {
    | ModLet(_, inner)
    | ModExp(inner)
    | ModuleMod(_, inner) => is_child(inner)
    | _ => false
    };
  let rec prefix = before =>
    fun
    | [] => List.rev(before)
    | [item, ...after] =>
      holds(item) ? List.rev(before) : prefix([item, ...before], after);
  let (residuals, _) =
    List.fold_right(
      (item: Mod.t, (residuals, gamma)) => {
        let unmet =
          switch (item.term) {
          | ModLet(p, def) =>
            switch (binders(p)) {
            | [member, ..._] =>
              let wanted = SliceGamma.demand(gamma, member);
              SliceQuery.is_gap(wanted)
                ? []
                : {
                  let missing =
                    SliceQuery.residual(
                      ctx,
                      wanted,
                      syn(env, def, wanted).psi,
                    );
                  SliceQuery.is_gap(missing) ? [] : [(member, missing)];
                };
            | [] => []
            }
          | _ => []
          };
        let (_, gamma) =
          module_item(env, ctx, gap, item, (Id.Set.empty, gamma));
        (unmet @ residuals, gamma);
      },
      prefix([], items),
      ([], inner.gamma),
    );
  residuals == []
    ? None
    : Some(
        SliceQuery.mk_prod(
          List.filter_map(
            (item: Mod.t) =>
              switch (item.term) {
              | ModLet(p, inner) =>
                switch (binders(p)) {
                | [member, ..._] =>
                  let own = is_child(inner) ? demand : gap;
                  let wanted =
                    switch (List.assoc_opt(member, residuals)) {
                    | Some(missing) => Typ.meet_gap(ctx, own, missing)
                    | None => own
                    };
                  Some(
                    SliceQuery.is_gap(wanted)
                      ? gap : SliceQuery.mk_tup_label(member, wanted),
                  );
                | [] => None
                }
              | _ => None
              },
            items,
          ),
        ),
      );
}

and labelled_item = (e: Exp.t, body_id: Id.t): option(Exp.t) =>
  switch (Exp.term_of(e)) {
  | Tuple(items) =>
    List.find_opt(
      item =>
        switch (Exp.term_of(item)) {
        | TupLabel(_, body) => Exp.rep_id(body) == body_id
        | _ => false
        },
      items,
    )
  | _ => None
  }

and discharge =
    (~keep_binder=false, env: env, e: Exp.t, child: Exp.t, inner: t): t => {
  let ctx = ctx_at(env, e);
  let is_child = (c: Exp.t) => Exp.rep_id(c) == Exp.rep_id(child);
  let base = {
    kept: true,
    omitted: union(inner.omitted, sibling_omissions(e, child)),
    gamma: inner.gamma,
    psi: inner.psi,
  };
  let under_binder = (p: Pat.t, omitted: Id.Set.t): t => {
    let ps = slice_pat(env, p, ~query=gap, ~demands=inner.gamma);
    {
      kept: true,
      omitted: union(omitted, ps.omitted),
      gamma:
        SliceGamma.join(
          ctx,
          ps.gamma,
          SliceGamma.without(inner.gamma, binders(p)),
        ),
      psi: inner.psi,
    };
  };
  switch (Exp.term_of(e)) {
  | Parens(body)
      when
        is_child(body)
        && !(env.keep_focus && Exp.rep_id(body) == env.focus)
        && Id.Set.mem(Exp.rep_id(body), inner.omitted) => {
      ...base,
      kept: inner.kept,
      omitted: union(base.omitted, omit_exp(e)),
    }
  | Asc(body, ann) when is_child(body) => {
      ...base,
      omitted: union(base.omitted, SliceQuery.omit_typ(ctx, gap, ann)),
    }
  | Let(p, def, body) when is_child(body) =>
    let ps = slice_pat(env, p, ~query=gap, ~demands=inner.gamma);
    let d = syn(env, def, SliceQuery.residual(ctx, ps.phi, ps.supplied));
    {
      kept: true,
      omitted: unions([inner.omitted, ps.omitted, d.omitted]),
      gamma:
        SliceGamma.join_all(
          ctx,
          [ps.gamma, d.gamma, SliceGamma.without(inner.gamma, binders(p))],
        ),
      psi: inner.psi,
    };
  | Let(p, _, _) => {
      ...base,
      omitted: union(base.omitted, omit_pat(p)),
    }
  | ModuleExp(mp, def, body) when is_child(body) =>
    let p = ExpandModule.mpat_to_pat(mp);
    let (members, qualified) = module_members_of(inner.gamma, p);
    let ps = slice_pat(env, p, ~query=gap, ~demands=inner.gamma);
    let d =
      syn_module_def(
        env,
        def,
        SliceQuery.residual(ctx, ps.phi, ps.supplied),
        members,
      );
    let named =
      qualified == [] ? ps.omitted : Id.Set.diff(ps.omitted, omit_pat(p));
    {
      kept: true,
      omitted: unions([inner.omitted, named, d.omitted]),
      gamma:
        SliceGamma.join_all(
          ctx,
          [
            ps.gamma,
            d.gamma,
            SliceGamma.without_tvars(
              SliceGamma.without(inner.gamma, binders(p)),
              qualified,
            ),
          ],
        ),
      psi: inner.psi,
    };
  | ModuleExp(mp, _, _) => {
      ...base,
      omitted: union(base.omitted, omit_pat(ExpandModule.mpat_to_pat(mp))),
    }
  | Fun(p, _, _, _)
  | FixF(p, _, _) => under_binder(p, base.omitted)
  | TypAbs(binder, body, _) =>
    let names = TPat.tyvars_of(binder);
    let used =
      mentions_tvar(names, inner.psi)
      || List.exists(
           name => List.mem(name, retained_tvars(inner.omitted, body)),
           names,
         );
    {
      ...base,
      omitted:
        union(base.omitted, used ? Id.Set.empty : tpat_omissions(binder)),
      gamma: SliceGamma.without_tvars(inner.gamma, names),
    };
  | TyAlias(binder, definition, _) =>
    let name = alias_name(binder);
    let demand = SliceGamma.alias_demand(inner.gamma, name);
    let demanded = Ctx.lookup_alias(inner.gamma, name) != None;
    let own =
      demanded
        ? alias_omissions(
            ctx,
            ~gamma=inner.gamma,
            demand,
            binder,
            definition,
          )
        : Id.Set.empty;
    {
      ...base,
      omitted:
        demanded
          ? union(base.omitted, own)
          : unions([
              base.omitted,
              note(TPat.rep_id(binder)),
              note(Typ.rep_id(definition)),
            ]),
      gamma:
        SliceGamma.join(
          ctx,
          SliceGamma.without_tvars(inner.gamma, [name]),
          referenced_aliases(
            ctx,
            ~omitted=own,
            name,
            demanded,
            demand,
            definition,
          ),
        ),
    };
  | Module(items) =>
    let holds = (item: Mod.t) =>
      switch (item.term) {
      | ModLet(_, inner)
      | ModExp(inner)
      | ModuleMod(_, inner) => is_child(inner)
      | _ => false
      };
    let rec split = (before, rest) =>
      switch (rest) {
      | [] => (List.rev(before), [])
      | [item, ...after] =>
        holds(item)
          ? (List.rev(before), after) : split([item, ...before], after)
      };
    let (prefix, suffix) = split([], items);
    let binder =
      switch (keep_binder ? None : List.find_opt(holds, items)) {
      | Some({term: ModLet(p, _), _}) => omit_pat(p)
      | Some({term: ModuleMod(mp, _), _}) =>
        omit_pat(ExpandModule.mpat_to_pat(mp))
      | _ => Id.Set.empty
      };
    let (omitted, gamma) =
      List.fold_right(
        module_item(env, ctx, gap),
        prefix,
        (union(inner.omitted, binder), inner.gamma),
      );
    {
      kept: true,
      omitted:
        List.fold_left(
          (acc, item: Mod.t) => union(acc, note(Mod.rep_id(item))),
          omitted,
          suffix,
        ),
      gamma,
      psi: inner.psi,
    };
  | Match(_, rules)
      when List.for_all(((_, body)) => !is_child(body), rules) => {
      ...base,
      omitted:
        List.fold_left(
          (acc, (p, _)) => union(acc, omit_pat(p)),
          base.omitted,
          rules,
        ),
    }
  | Match(scrut, rules) =>
    switch (List.find_opt(((_, body)) => is_child(body), rules)) {
    | None => base
    | Some((p, _)) =>
      let ps = slice_pat(env, p, ~query=gap, ~demands=inner.gamma);
      let s = syn(env, scrut, SliceQuery.residual(ctx, ps.phi, ps.supplied));
      let siblings =
        List.fold_left(
          (acc, (q, body)) =>
            Pat.rep_id(q) == Pat.rep_id(p)
              ? acc : unions([acc, omit_pat(q), omit_exp(body)]),
          Id.Set.empty,
          rules,
        );
      {
        kept: true,
        omitted: unions([inner.omitted, siblings, ps.omitted, s.omitted]),
        gamma:
          SliceGamma.join_all(
            ctx,
            [
              ps.gamma,
              s.gamma,
              SliceGamma.without(inner.gamma, binders(p)),
            ],
          ),
        psi: inner.psi,
      };
    }
  | TupLabel(_, body) when is_child(body) => {
      ...base,
      omitted: inner.omitted,
    }
  | TypAp(fn, arg) =>
    switch (Typ.term_of(SliceQuery.whnf(ctx, ty_at(env, fn)))) {
    | Poly(_) => {
        ...base,
        omitted: union(base.omitted, SliceQuery.omit_typ(ctx, gap, arg)),
      }
    | _ => {
        ...base,
        omitted:
          union(
            base.omitted,
            Id.Set.remove(
              Typ.rep_id(arg),
              SliceQuery.omit_typ(ctx, gap, arg),
            ),
          ),
      }
    }
  | DeferredAp(fn, args) when Exp.is_deferral(child) =>
    let position =
      List.fold_left(
        ((index, found), arg) =>
          Exp.is_deferral(arg)
            ? (
              index + 1,
              Exp.rep_id(arg) == Exp.rep_id(child) ? index : found,
            )
            : (index, found),
        (0, 0),
        args,
      )
      |> snd;
    let deferrals = List.length(List.filter(Exp.is_deferral, args));
    let domain =
      SliceQuery.mk_prod(
        List.init(deferrals, i => i == position ? inner.psi : gap),
      );
    let f = syn(env, fn, SliceQuery.mk_arrow(domain, gap));
    {
      kept: true,
      omitted:
        List.fold_left(
          (acc, arg) =>
            Exp.is_deferral(arg) ? acc : union(acc, omit_exp(arg)),
          union(inner.omitted, f.omitted),
          args,
        ),
      gamma: SliceGamma.join(ctx, inner.gamma, f.gamma),
      psi: inner.psi,
    };
  | _ => base
  };
}

and query_has_label = (ctx: Ctx.t, query: Typ.t, name: string): bool => {
  let labelled = item =>
    switch (SliceQuery.tup_label(ctx, item)) {
    | (Some(found), _) => found == name
    | _ => false
    };
  switch (Typ.term_of(SliceQuery.whnf(ctx, query))) {
  | Prod(items) => List.exists(labelled, items)
  | _ => labelled(query)
  };
}

and syn_module =
    (env: env, e: Exp.t, items: list(Mod.t), query: Typ.t, ~members: Ctx.t)
    : t => {
  let ctx = ctx_at(env, e);
  let member_ctrs =
    List.filter_map(
      (entry: Ctx.entry) =>
        switch (entry) {
        | ConstructorEntry({name, _}) => Some(name)
        | _ => None
        },
      members.entries,
    );
  let item_members = (item: Mod.t): list(Var.t) =>
    switch (item.term) {
    | ModLet(p, _) => binders(p)
    | ModuleMod(mp, _) => binders(ExpandModule.mpat_to_pat(mp))
    | _ => []
    };
  let (omitted, gamma, _) =
    List.fold_right(
      (item, (omitted, gamma, later)) => {
        let names = item_members(item);
        let shadowed = List.exists(name => List.mem(name, later), names);
        let (omitted, gamma) =
          module_item(
            env,
            ctx,
            shadowed ? gap : query,
            item,
            (omitted, gamma),
          );
        (omitted, gamma, names @ later);
      },
      items,
      (Id.Set.empty, members, []),
    );
  {
    kept: true,
    omitted,
    gamma:
      SliceGamma.without_tvars(
        gamma,
        List.filter_map(
          (entry: Ctx.entry) =>
            switch (entry) {
            | TVarEntry({name, _})
                when !shadowed_constructors(gamma, name, member_ctrs) =>
              Some(name)
            | _ => None
            },
          members.entries,
        ),
      ),
    psi: syn_ty_at(env, e),
  };
}

and module_item =
    (
      env: env,
      ctx: Ctx.t,
      query: Typ.t,
      item: Mod.t,
      (omitted: Id.Set.t, gamma: Ctx.t),
    )
    : (Id.Set.t, Ctx.t) =>
  switch (item.term) {
  | ModLet(p, def) =>
    module_binding(env, ctx, query, item, p, def, (omitted, gamma))
  | ModuleMod(mp, def) =>
    module_binding(
      env,
      ctx,
      query,
      item,
      ExpandModule.mpat_to_pat(mp),
      def,
      (omitted, gamma),
    )
  | ModType(binder, definition) =>
    let name = alias_name(binder);
    if (Ctx.lookup_alias(gamma, name) == None) {
      (union(omitted, note(Mod.rep_id(item))), gamma);
    } else {
      let demand = SliceGamma.alias_demand(gamma, name);
      let inside = typ_ctx_at(env, definition, ctx);
      let own =
        alias_omissions(
          inside,
          ~gamma,
          ~in_module=true,
          demand,
          binder,
          definition,
        );
      (
        union(omitted, own),
        SliceGamma.join(
          ctx,
          shadowed_constructors(
            gamma,
            name,
            defined_constructors(definition),
          )
            ? gamma : SliceGamma.without_tvars(gamma, [name]),
          referenced_aliases(
            inside,
            ~omitted=own,
            name,
            true,
            demand,
            definition,
          ),
        ),
      );
    };
  | ModExp(inner) =>
    let r = syn(env, inner, gap);
    (union(omitted, r.omitted), SliceGamma.join(ctx, gamma, r.gamma));
  | Invalid(_)
  | EmptyHole
  | MultiHole(_) => (omitted, gamma)
  }

and module_binding =
    (
      env: env,
      ctx: Ctx.t,
      query: Typ.t,
      item: Mod.t,
      p: Pat.t,
      def: Exp.t,
      (omitted: Id.Set.t, gamma: Ctx.t),
    )
    : (Id.Set.t, Ctx.t) => {
  let member =
    switch (binders(p)) {
    | [name, ..._] => name
    | [] => ""
    };
  let demand =
    Typ.meet_gap(
      ctx,
      SliceQuery.labelled(ctx, query, member),
      SliceGamma.demand(gamma, member),
    );
  if (!query_has_label(ctx, query, member) && SliceQuery.is_gap(demand)) {
    (union(omitted, note(Mod.rep_id(item))), gamma);
  } else {
    let d = syn(env, def, demand);
    (
      union(omitted, d.omitted),
      SliceGamma.join(ctx, SliceGamma.without(gamma, [member]), d.gamma),
    );
  };
}

and retained_tvars = (omitted: Id.Set.t, e: Exp.t): list(string) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, x) =>
          Id.Set.mem(Exp.rep_id(x), omitted) ? x : continue(x),
      ~f_pat=
        (continue, x) =>
          Id.Set.mem(Pat.rep_id(x), omitted) ? x : continue(x),
      ~f_typ=
        (continue, t) =>
          if (Id.Set.mem(Typ.rep_id(t), omitted)) {
            t;
          } else {
            switch (Typ.term_of(t)) {
            | Var(name) => found := [name, ...found^]
            | _ => ()
            };
            continue(t);
          },
      e,
    );
  found^;
}

and index_of = (children: list(Exp.t), child: Exp.t): int => {
  let rec go = (index, children) =>
    switch (children) {
    | [] => 0
    | [c, ...rest] =>
      Exp.rep_id(c) == Exp.rep_id(child) ? index : go(index + 1, rest)
    };
  go(0, children);
}

and embed_at = (arity: int, index: int, demand: Typ.t): Typ.t =>
  SliceQuery.mk_prod(List.init(arity, i => i == index ? demand : gap))

and pattern_of = (e: Exp.t): option(Pat.t) =>
  switch (Exp.term_of(e)) {
  | Fun(p, _, _, _)
  | FixF(p, _, _)
  | Let(p, _, _)
  | Theorem(p, _, _)
  | Forall(p, _) => Some(p)
  | _ => None
  }

and ana_pat_at =
    (
      env: env,
      e: Exp.t,
      ~pat_focus: Id.t,
      ~pat_focus_var: option(string),
      query: Typ.t,
    )
    : (t, Typ.t) =>
  switch (Exp.term_of(e), pattern_of(e)) {
  | (Match(scrut, rules), _) =>
    switch (
      List.find_map(
        ((p, _)) =>
          pat_lift(p, pat_focus, query) |> Option.map(lifted => (p, lifted)),
        rules,
      )
    ) {
    | None => (nothing(e), gap)
    | Some((p, lifted)) =>
      let s = syn(env, scrut, lifted);
      let rules_omitted =
        List.fold_left(
          (acc, (q, body)) =>
            Pat.rep_id(q) == Pat.rep_id(p)
              ? union(acc, omit_exp(body))
              : unions([acc, omit_pat(q), omit_exp(body)]),
          Id.Set.empty,
          rules,
        );
      (
        {
          kept: true,
          omitted:
            unions([rules_omitted, s.omitted, SliceQuery.note(pat_focus)]),
          gamma: s.gamma,
          psi: gap,
        },
        gap,
      );
    }
  | (_, None) => (nothing(e), gap)
  | (_, Some(p)) =>
    let lifted = pat_lift(p, pat_focus, query) |> Option.value(~default=gap);
    let demands =
      switch (pat_focus_var) {
      | None => SliceGamma.empty
      | Some(x) => SliceGamma.var(x, query)
      };
    let ps = slice_pat(env, p, ~query=lifted, ~demands);
    let ctx = ctx_at(env, e);
    (
      {
        kept: true,
        omitted:
          List.fold_left(
            (acc, c) => union(acc, omit_exp(c)),
            union(ps.omitted, SliceQuery.note(pat_focus)),
            exp_children(e),
          ),
        gamma: SliceGamma.without(ps.gamma, binders(p)),
        psi: gap,
      },
      SliceQuery.supplies(ctx, lifted, ps.supplied) ? gap : lifted,
    );
  }

and focused_ana_pat =
    (
      env: env,
      e: Exp.t,
      descent: list(Id.t),
      ~pat_focus: Id.t,
      ~pat_focus_var: option(string),
      query: Typ.t,
    )
    : t => {
  let (r, _) =
    ana_up_from(env, e, descent, at =>
      ana_pat_start(env, at, ~pat_focus, ~pat_focus_var, query)
    );
  r;
}

and ana_pat_start =
    (
      env: env,
      e: Exp.t,
      ~pat_focus: Id.t,
      ~pat_focus_var: option(string),
      query: Typ.t,
    )
    : (t, Typ.t) => {
  let (at, unexplained) =
    ana_pat_at(env, e, ~pat_focus, ~pat_focus_var, query);
  switch (Exp.term_of(e)) {
  | Fun(_, _, _, _) when !SliceQuery.is_gap(unexplained) => (
      at,
      SliceQuery.mk_arrow(unexplained, gap),
    )
  | _ => (at, gap)
  };
}

and pat_lift = (p: Pat.t, focus: Id.t, query: Typ.t): option(Typ.t) =>
  if (List.mem(focus, IdTagged.ids(p))) {
    Some(query);
  } else {
    let sub = inner => pat_lift(inner, focus, query);
    let first = items =>
      List.fold_left(
        (acc, item) =>
          switch (acc) {
          | Some(_) => acc
          | None => sub(item)
          },
        None,
        items,
      );
    switch (Pat.term_of(p)) {
    | Parens(inner)
    | Projector(_, inner)
    | Asc(inner, _) => sub(inner)
    | Tuple(items) =>
      let arity = List.length(items);
      let rec go = (index, items) =>
        switch (items) {
        | [] => None
        | [item, ...rest] =>
          switch (sub(item)) {
          | Some(q) =>
            Some(
              SliceQuery.mk_prod(List.init(arity, j => j == index ? q : gap)),
            )
          | None => go(index + 1, rest)
          }
        };
      go(0, items);
    | TupLabel(label, inner) =>
      switch (sub(inner)) {
      | None => None
      | Some(q) =>
        switch (Pat.term_of(label)) {
        | Label(name) => Some(SliceQuery.mk_tup_label(name, q))
        | _ => Some(q)
        }
      }
    | ListLit(items) =>
      switch (first(items)) {
      | None => None
      | Some(q) => Some(SliceQuery.mk_list(q))
      }
    | Cons(head, tail) =>
      switch (sub(head)) {
      | Some(q) => Some(SliceQuery.mk_list(q))
      | None => sub(tail)
      }
    | _ => None
    };
  }

and focused_ana = (env: env, e: Exp.t, descent: list(Id.t), query: Typ.t): t => {
  let (r, _) =
    ana_up_from(env, e, descent, at =>
      (
        {
          kept: false,
          omitted: omit_exp(at),
          gamma: alias_shapes(ctx_at(env, at), query),
          psi: gap,
        },
        query,
      )
    );
  r;
}

and ana_up_from =
    (env: env, e: Exp.t, descent: list(Id.t), at_end: Exp.t => (t, Typ.t))
    : (t, Typ.t) =>
  switch (descent) {
  | [] => at_end(e)
  | [next, ...rest] =>
    switch (List.find_opt(c => Exp.rep_id(c) == next, exp_children(e))) {
    | None =>
      switch (labelled_item(e, next)) {
      | Some(item) =>
        let (inner, demand) = ana_up_from(env, item, descent, at_end);
        climb(env, e, item, inner, demand);
      | None => ana_up_from(env, e, rest, at_end)
      }
    | Some(child) =>
      let (inner, demand) = ana_up_from(env, child, rest, at_end);
      climb(env, e, child, inner, demand);
    }
  }
and element_demand = (env: env, e: Exp.t, demand: Typ.t): Typ.t => {
  let ctx = ctx_at(env, e);
  let ana = ana_at(env, e);
  switch (Typ.term_of(SliceQuery.whnf(ctx, ana))) {
  | List(_) => SliceQuery.mk_list(demand)
  | _ when SliceQuery.is_gap(ana) => SliceQuery.mk_list(demand)
  | _ => demand
  };
}

and ana_step =
    (env: env, e: Exp.t, child: Exp.t, inner: t, demand: Typ.t): (t, Typ.t) => {
  let ctx = ctx_at(env, e);
  let is_child = (c: Exp.t) => Exp.rep_id(c) == Exp.rep_id(child);
  let shell = discharge(~keep_binder=true, env, e, child, inner);
  let locally = (~omitted=Id.Set.empty, ~gamma=SliceGamma.empty, ()) => (
    {
      kept: true,
      omitted: union(shell.omitted, omitted),
      gamma: SliceGamma.join(ctx, shell.gamma, gamma),
      psi: inner.psi,
    },
    gap,
  );
  switch (Exp.term_of(e)) {
  | Asc(body, ann) when is_child(body) =>
    let dropped = SliceQuery.omit_typ(ctx, demand, ann);
    (
      {
        kept: true,
        omitted: union(inner.omitted, dropped),
        gamma:
          SliceGamma.join(
            ctx,
            inner.gamma,
            alias_demands(ctx, ~omitted=dropped, demand, ann),
          ),
        psi: inner.psi,
      },
      gap,
    );
  | Ap(_, fn, arg) when is_child(arg) =>
    let f = syn(env, fn, SliceQuery.mk_arrow(demand, gap));
    (
      {
        kept: true,
        omitted: union(inner.omitted, f.omitted),
        gamma: SliceGamma.join(ctx, inner.gamma, f.gamma),
        psi: inner.psi,
      },
      gap,
    );
  | Ap(_, fn, _) when is_child(fn) => (
      shell,
      snd(SliceQuery.arrow(ctx, demand)),
    )
  | DeferredAp(_, _) when Exp.is_deferral(child) => (
      {
        ...
          discharge(
            env,
            e,
            child,
            {
              ...inner,
              psi: demand,
            },
          ),
        psi: inner.psi,
      },
      gap,
    )
  | Parens(_)
  | Projector(_, _)
  | Use(_, _)
  | Filter(_, _) => (shell, demand)
  | Fun(_, body, _, _) when is_child(body) => (
      shell,
      SliceQuery.mk_arrow(gap, demand),
    )
  | TypAbs(binder, body, _) when is_child(body) => (
      shell,
      SliceQuery.mk_poly(gap_tpat(binder), demand),
    )
  | FixF(p, body, _) when is_child(body) =>
    let ps = slice_pat(env, p, ~query=demand, ~demands=inner.gamma);
    (
      {
        kept: true,
        omitted:
          unions([inner.omitted, sibling_omissions(e, child), ps.omitted]),
        gamma:
          SliceGamma.join(
            ctx,
            SliceGamma.without(inner.gamma, binders(p)),
            ps.gamma,
          ),
        psi: inner.psi,
      },
      SliceQuery.residual(ctx, demand, ps.supplied),
    );
  | Dot(receiver, _) when is_child(receiver) => (
      {
        kept: true,
        omitted: inner.omitted,
        gamma: inner.gamma,
        psi: inner.psi,
      },
      gap,
    )
  | If(cond, then_, else_)
      when !is_child(cond) && SliceQuery.is_gap(ana_at(env, e)) =>
    let other = is_child(then_) ? else_ : then_;
    let o = syn(env, other, demand);
    (
      {
        kept: true,
        omitted:
          union(Id.Set.diff(shell.omitted, omit_exp(other)), o.omitted),
        gamma: SliceGamma.join(ctx, shell.gamma, o.gamma),
        psi: inner.psi,
      },
      SliceQuery.residual(ctx, demand, own_psi(env, other, o)),
    );
  | If(cond, _, _) when !is_child(cond) => (shell, demand)
  | Seq(left, _) when !is_child(left) => (shell, demand)
  | Let(p, def, _) when is_child(def) =>
    let ps = slice_pat(env, p, ~query=demand, ~demands=SliceGamma.empty);
    (
      {
        kept: true,
        omitted:
          unions([inner.omitted, sibling_omissions(e, child), ps.omitted]),
        gamma: SliceGamma.join(ctx, inner.gamma, ps.gamma),
        psi: inner.psi,
      },
      SliceQuery.residual(ctx, demand, ps.supplied),
    );
  | Let(_, _, _) => (shell, demand)
  | ModuleExp(mp, def, _) when is_child(def) =>
    let ps =
      slice_pat(
        env,
        ExpandModule.mpat_to_pat(mp),
        ~query=demand,
        ~demands=SliceGamma.empty,
      );
    (
      {
        kept: true,
        omitted:
          unions([inner.omitted, sibling_omissions(e, child), ps.omitted]),
        gamma: SliceGamma.join(ctx, inner.gamma, ps.gamma),
        psi: inner.psi,
      },
      SliceQuery.residual(ctx, demand, ps.supplied),
    );
  | ModuleExp(_, _, _) => (shell, demand)
  | Match(scrut, _) when !is_child(scrut) => (shell, demand)
  | TyAlias(_, _, _) => (shell, demand)
  | Tuple(items) => (
      shell,
      embed_at(List.length(items), index_of(items, child), demand),
    )
  | TupLabel(label, body) when is_child(body) => (
      shell,
      switch (Exp.term_of(label)) {
      | Label(name) => SliceQuery.mk_tup_label(name, demand)
      | _ => demand
      },
    )
  | Module(items) =>
    let member_of = (item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, _) =>
        switch (binders(p)) {
        | [member, ..._] => Some(member)
        | [] => None
        }
      | _ => None
      };
    let holds_child = (item: Mod.t) =>
      switch (item.term) {
      | ModLet(_, inner) => is_child(inner)
      | _ => false
      };
    (
      shell,
      SliceQuery.mk_prod(
        List.filter_map(
          (item: Mod.t) =>
            switch (member_of(item)) {
            | None => None
            | Some(member) =>
              Some(
                holds_child(item)
                  ? SliceQuery.mk_tup_label(member, demand) : gap,
              )
            },
          items,
        ),
      ),
    );
  | ListLit(_) => (shell, element_demand(env, e, demand))
  | Cons(head, _) when is_child(head) => (
      shell,
      element_demand(env, e, demand),
    )
  | Cons(head, _) =>
    let element = SliceQuery.list_elem(ctx, demand);
    let h =
      Typ.is_consistent(ctx, syn_ty_at(env, head), element)
        ? syn(env, head, element) : nothing(head);
    (
      {
        kept: true,
        omitted: union(inner.omitted, h.omitted),
        gamma: SliceGamma.join(ctx, inner.gamma, h.gamma),
        psi: inner.psi,
      },
      SliceQuery.is_gap(ana_at(env, e))
        ? gap
        : SliceQuery.residual(
            ctx,
            demand,
            SliceQuery.mk_list(own_syn_psi(env, head, h)),
          ),
    );
  | ListConcat(_, _) => (shell, demand)
  | _ => locally()
  };
};
