/* A program's statics as slicing sees it: the info map, its root term, and the ids a slice keeps or omits. */

open Util;
open Slicer;

type t = {
  map: Statics.Map.t,
  term: Exp.t,
  ctx: Ctx.t,
};

type node = (Id.t, side);

type labelled = {
  tuple: Id.t,
  marks: list(Id.t),
  value: Id.t,
};

let labelled_entries = (info: Info.t): list(labelled) => {
  let of_entries = (tuple, entries: list(Slicer.written_entry)) =>
    List.filter_map(entries, ~f=entry =>
      switch (Slicer.label_marks(entry)) {
      | [] => None
      | marks =>
        Some({
          tuple,
          marks,
          value: TupleEntry.value(entry),
        })
      }
    );
  switch (info) {
  | InfoExp({ user_term: { term: Tuple(es), _ } as e, _ }) =>
    of_entries(Exp.rep_id(e), List.map(es, ~f=Slicer.exp_entry))
  | InfoExp({ user_term: { term: DeferredAp(_, args), _ } as e, _ }) =>
    of_entries(Exp.rep_id(e), List.map(args, ~f=Slicer.exp_entry))
  | InfoPat({ user_term: { term: Tuple(ps), _ } as p, _ }) =>
    of_entries(Pat.rep_id(p), List.map(ps, ~f=Slicer.pat_entry))
  | InfoTyp({ user_term: { term: Prod(ts), _ } as t, _ }) =>
    of_entries(Typ.rep_id(t), List.map(ts, ~f=TupleEntry.map(Typ.rep_id)))
  | _ => []
  };
};

let marked_entry = (map: Statics.Map.t, id: Id.t): option(labelled) => {
  let find = tuple =>
    Id.Map.find(map, tuple)
    |> Option.value_map(~default=[], ~f=labelled_entries)
    |> List.find(~f=entry => List.mem(entry.marks, id, ~equal=Id.equal));
  switch (Id.Map.find(map, id)) {
  | Some(InfoLabel({ ancestors, _ })) =>
    List.hd(ancestors) |> Option.bind(~f=find)
  | Some(info) when !Id.equal(Info.id_of(info), id) => find(id)
  | _ => None
  };
};

let trace = (~ana=Typ.temp(Unknown(SynSwitch)), ctx: Ctx.t, term: Exp.t): t => {
  let (map, _) = Statics.mk_uncached((ana, ctx, term, Id.Map.empty));
  {
    map,
    term,
    ctx,
  };
};

let of_map = (map: Statics.Map.t): option(t) =>
  Id.Map.fold(map, ~init=None, ~f=(~key as _, ~data, found) =>
    switch (found, data) {
    | (None, Info.InfoExp({ ancestors: [], user_term, ctx, _ })) =>
      Some({
        map,
        term: user_term,
        ctx,
      })
    | _ => found
    }
  );

let view = (r: t, (id, side): node): option(Typ.t) =>
  switch (Id.Map.find(r.map, id), side) {
  | (Some(InfoExp(e)), Syn) => Some(e.elab_syn_ty)
  | (Some(InfoExp(e)), Ana) => Some(e.ana)
  | (Some(InfoPat(p)), Syn) => Some(p.ty)
  | (Some(InfoPat(p)), Ana) => Some(p.ana)
  | (Some(InfoTyp(t)), _) => Some(t.user_term)
  | _ => None
  };

let mismatched = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ marks, _ })) =>
    List.exists(
      marks,
      ~f=
        fun
        | ExpectationMismatch(_) => true
        | _ => false,
    )
  | _ => false
  };

let is_item = (info: Info.t): bool =>
  switch (info) {
  | InfoExp({ cls: Mod(_), _ }) => true
  | _ => false
  };

let item = (map: Statics.Map.t, id: Id.t): bool =>
  Id.Map.find(map, id) |> Option.exists(~f=is_item);

let supplies = (map: Statics.Map.t, item: Id.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id), Id.Map.find(map, item)) {
  | (Some(InfoExp(_)), Some(InfoExp({ user_term, _ }))) =>
    switch (Exp.term_of(user_term)) {
    | Let(_, def, _) => Id.equal(Exp.rep_id(def), id)
    | TyAlias(_)
    | Use(_) => false
    | _ => true
    }
  | _ => true
  };

type sugar =
  | Function(list(Id.t))
  | Ascription(Id.t);

let rec named_binder = (p: Pat.t): option(Id.t) =>
  switch (Pat.term_of(p)) {
  | Var(_)
  | Wild => Some(Pat.rep_id(p))
  | Parens(p)
  | Projector(_, p)
  | Asc(p, _) => named_binder(p)
  | _ => None
  };

let sugar_of = (map: Statics.Map.t, id: Id.t): option(sugar) => {
  let is_pattern = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat(_)) => true
    | _ => false
    };
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ ancestors: [user, name, ..._], user_term, _ }))
      when is_pattern(user) && is_pattern(name) =>
    switch (Exp.term_of(user_term)) {
    | Asc(_) => Some(Ascription(user))
    | _ =>
      let binder =
        switch (Id.Map.find(map, name)) {
        | Some(InfoPat({ user_term, _ })) => named_binder(user_term)
        | _ => None
        };
      Some(Function([user, Option.value(binder, ~default=name)]));
    }
  | _ => None
  };
};

let sugar_host = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoPat(_)) => true
  | _ => Option.is_some(sugar_of(map, id))
  };

let sugar_binder = (map: Statics.Map.t, ids: list(Id.t)): list(Id.t) =>
  List.filter_map(ids, ~f=sugar_of(map))
  |> List.concat_map(
       ~f=
         fun
         | Function(ids) => ids
         | Ascription(user) => [user],
     );

let written_hosts = (map: Statics.Map.t, info: Info.t): list(Id.t) => {
  let sugar = sugar_host(map);
  let is_expression = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp(_)) => !sugar(id)
    | _ => false
    };
  let rec go = (within, ancestors) =>
    switch (ancestors) {
    | [] => []
    | [a, ...rest] when is_expression(a) => [a, ...go(true, rest)]
    | [a, ...rest] when within && sugar(a) => go(within, rest)
    | [a, ...rest] =>
      switch (sugar_of(map, a)) {
      | Some(Function(_)) => go(within, rest)
      | Some(Ascription(user)) => [user, ...go(within, rest)]
      | None => [a, ...go(within, rest)]
      }
    };
  let ancestors =
    switch (info) {
    | InfoPat({ cls: Pat(ApFunc), ancestors: [_, ...rest], _ }) => rest
    | _ => Info.ancestors_of(info)
    };
  switch (sugar_of(map, Info.id_of(info))) {
  | Some(_) =>
    sugar_binder(map, [Info.id_of(info)])
    @ List.filter(ancestors, ~f=a => !sugar(a))
  | None => go(is_expression(Info.id_of(info)), ancestors)
  };
};

let compute_hosts = (map: Statics.Map.t, info: Info.t): list(Id.t) => {
  let item = item(map);
  let label_marks = (child, host) =>
    Id.Map.find(map, host)
    |> Option.value_map(~default=[], ~f=labelled_entries)
    |> List.find(~f=entry => List.mem(entry.marks, child, ~equal=Id.equal))
    |> Option.value_map(~default=[], ~f=entry => entry.marks);
  let rec outward = (child, ancestors) =>
    switch (ancestors) {
    | [] => []
    | [a, ...rest] when Id.equal(a, Info.id_of(info)) =>
      outward(child, rest)
    | [a, ...rest] when item(a) =>
      item(child) || !supplies(map, a, child)
        ? outward(a, rest) : [a, ...outward(a, rest)]
    | [a, ...rest] =>
      List.filter(label_marks(child, a), ~f=m => !Id.equal(m, child))
      @ [a, ...outward(a, rest)]
    };
  outward(Info.id_of(info), written_hosts(map, info));
};

let known_hosts:
  ref(
    list((Statics.Map.t, Stdlib.Hashtbl.t(Id.t, (Info.t, list(Id.t))))),
  ) =
  ref([]);

let hosts_table = (map: Statics.Map.t) =>
  switch (known_hosts^) {
  | [(m, table), ..._] when phys_equal(m, map) => table
  | recent =>
    let (same, others) =
      List.partition_tf(recent, ~f=((m, _)) => phys_equal(m, map));
    let entry =
      switch (same) {
      | [entry, ..._] => entry
      | [] => (map, Stdlib.Hashtbl.create(256))
      };
    known_hosts := [entry, ...List.take(others, 3)];
    snd(entry);
  };

let hosts_of = (map: Statics.Map.t, info: Info.t): list(Id.t) => {
  let table = hosts_table(map);
  let id = Info.id_of(info);
  switch (Stdlib.Hashtbl.find_opt(table, id)) {
  | Some((known, hosts)) when phys_equal(known, info) => hosts
  | _ =>
    let hosts =
      switch (info) {
      | InfoLabel(_) =>
        marked_entry(map, id)
        |> Option.value_map(~default=[], ~f=entry => entry.marks)
        |> List.filter(~f=mark => !Id.equal(mark, id))
        |> List.append(_, compute_hosts(map, info))
      | _ => compute_hosts(map, info)
      };
    Stdlib.Hashtbl.replace(table, id, (info, hosts));
    hosts;
  };
};

let within = (map: Statics.Map.t, ~outer: Id.t, id: Id.t): bool =>
  Id.equal(outer, id)
  || Id.Map.find(map, id)
  |> Option.exists(~f=info =>
       List.mem(hosts_of(map, info), outer, ~equal=Id.equal)
     );

let exports = (map: Statics.Map.t): Id.Map.t(Id.t) =>
  Id.Map.fold(map, ~init=Id.Map.empty, ~f=(~key, ~data, acc) =>
    switch (data) {
    | InfoExp({ user_term: { term: Module(items), _ }, _ }) =>
      List.fold(
        ModuleHelpers.export_surface(~module_id=key, items),
        ~init=acc,
        ~f=(acc, (id, binder)) =>
        Id.Map.set(acc, ~key=id, ~data=binder)
      )
    | _ => acc
    }
  );

let rec annotation_binders = (p: Pat.t): list(TPat.t) =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Projector(_, p) => annotation_binders(p)
  | Asc(p, t) =>
    annotation_binders(p)
    @ (
      switch (Typ.term_of(t)) {
      | Poly(tp, _) when ImplicitQuantification.is_implicit_tpat(tp) =>
        TPat.binders_of(tp)
      | _ => []
      }
    )
  | _ => []
  };

type quantifier = {
  named_by: Id.t,
  shape: option(Id.t),
  binders: list(Id.t),
  copies: list((Id.t, list(Id.t))),
  uses: list((Id.t, Id.t)),
  mentions: list((Id.t, Id.t)),
  within: list((Id.t, list(Id.t))),
  checked_against: option(Id.t),
};

let rec implicit_poly = (p: Pat.t): option(Id.t) =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Projector(_, p) => implicit_poly(p)
  | Asc(_, { term: Poly(tp, _), _ } as t)
      when
        ImplicitQuantification.is_implicit_tpat(tp)
        && !ImplicitQuantification.has_implicit_id(IdTagged.ids(p)) =>
    Some(Typ.rep_id(t))
  | Asc(p, _) => implicit_poly(p)
  | _ => None
  };

let rec signature_line = (p: Pat.t): option(Id.t) =>
  switch (Pat.term_of(p)) {
  | Asc(_) when ImplicitQuantification.has_implicit_id(IdTagged.ids(p)) =>
    Some(Pat.rep_id(p))
  | Asc(p, _)
  | Parens(p)
  | Projector(_, p) => signature_line(p)
  | _ => None
  };

let rec written_types = (p: Pat.t): list(Typ.t) =>
  switch (Pat.term_of(p)) {
  | Asc(inner, t) =>
    ImplicitQuantification.has_implicit_id(IdTagged.ids(p))
      ? written_types(inner) : written_types(inner) @ [t]
  | Parens(p)
  | Projector(_, p) => written_types(p)
  | Tuple(entries) =>
    List.concat_map(entries, ~f=e => written_types(TupleEntry.value(e)))
  | ListLit(ps) => List.concat_map(ps, ~f=written_types)
  | Cons(a, b)
  | Ap(a, b) => written_types(a) @ written_types(b)
  | _ => []
  };

let parameter_types = (e: Exp.t): list((list(Id.t), Typ.t)) => {
  let rec go = (functions, e: Exp.t) =>
    switch (Exp.term_of(e)) {
    | Fun(p, body, _, _) =>
      let functions = [Exp.rep_id(e), ...functions];
      List.map(written_types(p), ~f=t => (functions, t))
      @ go(functions, body);
    | Parens(e)
    | Projector(_, e) => go(functions, e)
    | Asc(e, t) => go(functions, e) @ [(functions, t)]
    | _ => []
    };
  go([], e);
};

let quantifiers = (map: Statics.Map.t): list(quantifier) => {
  let named_at =
    Id.Map.fold(map, ~init=Id.Map.empty, ~f=(~key, ~data, acc) =>
      switch (data) {
      | InfoTPat({ user_term, _ })
          when Id.is_implicit(key) && Id.equal(key, TPat.rep_id(user_term)) =>
        List.fold(IdTagged.ids(user_term), ~init=acc, ~f=(acc, place) =>
          Id.Map.add_multi(acc, ~key=place, ~data=key)
        )
      | _ => acc
      }
    );
  let copies_of = (b: TPat.t): list(Id.t) =>
    IdTagged.ids(b)
    |> List.concat_map(~f=place =>
         Id.Map.find(named_at, place) |> Option.value(~default=[])
       )
    |> List.cons(TPat.rep_id(b));
  let binder_of = (binders: list(TPat.t), t: Typ.t): option(Id.t) =>
    switch (Id.Map.find(map, Typ.rep_id(t))) {
    | Some(InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
      let means = (id, b) =>
        Id.equal(id, TPat.rep_id(b))
        || Id.is_implicit(id)
        && TPat.tyvar_of_utpat(b)
        |> Option.exists(~f=y =>
             String.equal(TyVar.written(x), TyVar.written(y))
           );
      Ctx.lookup_tvar_id(ctx, x)
      |> Option.bind(~f=id => List.find(binders, ~f=means(id)))
      |> Option.map(~f=TPat.rep_id);
    | _ => None
    };
  let rec in_order = (binders, t: Typ.t): list((Id.t, Id.t)) =>
    (
      switch (binder_of(binders, t)) {
      | Some(binder) => [(binder, Typ.rep_id(t))]
      | None => []
      }
    )
    @ List.concat_map(TypWalk.parts(t), ~f=in_order(binders));
  let quantified = (ctx, p, def) => {
    let (p, def) =
      switch (def) {
      | Some(def) when Option.is_some(FunctionSugar.detect(p)) =>
        let (p, def) = FunctionSugar.desugar(p, def);
        (p, Some(def));
      | _ => (p, def)
      };
    let (p', own) = ImplicitQuantification.quantify_pat(~ctx, ~def?, p);
    let binders =
      switch (own, def) {
      | ([_, ..._], Some(def)) =>
        switch (
          ImplicitQuantification.wrap_exp(
            ~ctx,
            ~ana=Unknown(SynSwitch) |> Typ.temp,
            ~own,
            ~scope=ImplicitQuantification.empty_scope,
            ~chain=ImplicitQuantification.empty_chain,
            def,
          )
        ) {
        | Some(({ term: TypFun(tp, _, _), _ }, _)) => TPat.binders_of(tp)
        | _ => []
        }
      | _ => annotation_binders(p')
      };
    let in_types = List.concat_map(~f=in_order(binders));
    let in_annotation = in_types(written_types(p));
    let parameters = Option.value_map(def, ~default=[], ~f=parameter_types);
    let in_definition = in_types(List.map(parameters, ~f=snd));
    let is_annotated = List.is_empty(own);
    switch (named_binder(p), binders) {
    | (Some(name), [_, ..._]) => [
        {
          named_by: name,
          shape: implicit_poly(p'),
          binders: List.map(binders, ~f=TPat.rep_id),
          copies: List.map(binders, ~f=b => (TPat.rep_id(b), copies_of(b))),
          uses: is_annotated ? in_annotation : in_annotation @ in_definition,
          mentions: is_annotated ? in_definition : [],
          checked_against: is_annotated ? None : signature_line(p),
          within:
            is_annotated
              ? []
              : List.concat_map(parameters, ~f=((functions, t)) =>
                  in_order(binders, t)
                  |> List.map(~f=((_, use)) => (use, functions))
                ),
        },
      ]
    | _ => []
    };
  };
  Id.Map.fold(map, ~init=[], ~f=(~key, ~data, acc) =>
    (
      switch (data) {
      | InfoExp({ user_term: { term: Let(p, def, _), _ } as e, ctx, _ })
          when Id.equal(key, Exp.rep_id(e)) =>
        quantified(ctx, p, Some(def))
      | InfoMod({ user_term: { term: ModLet(p, def), _ } as item, ctx, _ })
          when Id.equal(key, IdTagged.rep_id(item)) =>
        quantified(ctx, p, Some(def))
      | InfoSig({ user_term: { term: SigLet(p), _ } as item, ctx, _ })
          when Id.equal(key, IdTagged.rep_id(item)) =>
        quantified(ctx, p, None)
      | _ => []
      }
    )
    @ acc
  );
};

let at_written = (written: Id.Map.t(Id.t), kept: Id.Set.t): Id.Set.t =>
  Id.Map.is_empty(written)
    ? kept
    : Id.Set.map(kept, ~f=id =>
        Id.Map.find(written, id) |> Option.value(~default=id)
      );

let rec quantified_in = (whole: Typ.t, q: Typ.t): Id.Set.t => {
  let whole = TypGap.unparen(whole);
  let q = TypGap.unparen(q);
  let parts = TypGap.children(whole);
  let asked = TypGap.children(q);
  Slicer.is_gap(q)
    ? Id.Set.empty
    : Id.Set.union_list([
        switch (Typ.term_of(whole)) {
        | Poly(tp, _) =>
          Id.Set.of_list(
            List.concat_map(TPat.binders_of(tp), ~f=b => IdTagged.ids(b)),
          )
        | _ => Id.Set.empty
        },
        ...List.length(parts) == List.length(asked)
             ? List.map2_exn(parts, asked, ~f=quantified_in) : [],
      ]);
};

let rec variables_in = (t: Typ.t): Id.Set.t =>
  Id.Set.union_list([
    switch (Typ.term_of(t)) {
    | Var(x) =>
      switch (TyVar.site(x)) {
      | Some(Binder(id)) => Id.Set.singleton(id)
      | _ => Id.Set.empty
      }
    | _ => Id.Set.empty
    },
    ...List.map(TypWalk.parts(t), ~f=variables_in),
  ]);

let with_named_binders = (map: Statics.Map.t, kept: Id.Set.t): Id.Set.t => {
  let rec binders_around = (hosts: list(Id.t)): list(Id.t) =>
    switch (hosts) {
    | [] => []
    | [host, ...rest] =>
      switch (Id.Map.find(map, host)) {
      | Some(InfoTyp({ user_term: { term: Poly(tp, _), _ }, _ })) =>
        List.map(TPat.binders_of(tp), ~f=TPat.rep_id) @ binders_around(rest)
      | Some(
          InfoTyp({ user_term: { term: Parens(_), _ }, _ }) | InfoTPat(_),
        ) =>
        binders_around(rest)
      | _ => []
      }
    };
  let binders_with = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoTPat({ ancestors, _ })) => [
        id,
        ...binders_around(ancestors),
      ]
    | _ => []
    };
  let quantifying = (info: Info.t) =>
    switch (info) {
    | InfoExp({ user_term: { term: TypFun(tp, _, _), _ }, elab_syn_ty, _ }) =>
      Some((TPat.binders_of(tp), elab_syn_ty))
    | InfoTyp({ user_term: { term: Poly(tp, _), _ } as ty, _ }) =>
      Some((TPat.binders_of(tp), ty))
    | _ => None
    };
  let holder_of = place =>
    Id.Map.find(map, place)
    |> Option.value_map(~default=[], ~f=Info.all_ancestors_of)
    |> List.find(~f=host =>
         Id.Map.find(map, host)
         |> Option.bind(~f=quantifying)
         |> Option.is_some
       );
  let supplying = (ctx, ana, at) =>
    Id.Set.to_list(kept)
    |> List.filter(~f=id => !Id.is_implicit(id))
    |> List.filter_map(~f=id =>
         Id.Map.find(map, id)
         |> Option.bind(~f=quantifying)
         |> Option.filter(~f=((_, ty)) => Typ.is_consistent(ctx, ana, ty))
         |> Option.bind(~f=((binders, _)) => List.nth(binders, at))
         |> Option.map(~f=TPat.rep_id)
       );
  let is_kept_at = place =>
    Option.for_all(holder_of(place), ~f=Id.Set.mem(kept));
  let named = (~supplied, binder) =>
    TPat.place_of_name(binder)
    |> Option.filter(~f=place =>
         List.is_empty(supplied) || is_kept_at(place)
       )
    |> Option.value_map(~default=[], ~f=binders_with);
  Id.Set.to_list(kept)
  |> List.filter(~f=Id.is_implicit)
  |> List.concat_map(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoTPat({ user_term, _ })) =>
         let supplied =
           switch (holder_of(id) |> Option.bind(~f=Id.Map.find(map))) {
           | Some(
               InfoExp({
                 user_term: { term: TypFun(tp, _, _), _ },
                 ana,
                 ctx,
                 _,
               }),
             ) =>
             fst(MatchedTyp.poly_pair_tolerant(ctx, ana))
             |> Option.bind(~f=_ =>
                  TPat.binders_of(tp)
                  |> List.findi(~f=(_, b) => Id.equal(TPat.rep_id(b), id))
                )
             |> Option.value_map(~default=[], ~f=((at, _)) =>
                  supplying(ctx, ana, at)
                )
           | _ => []
           };
         supplied @ named(~supplied, user_term);
       | _ => []
       }
     )
  |> List.fold(~init=kept, ~f=Id.Set.add);
};

let uses_of = (uses: list((Id.t, Id.t)), b: Id.t): list(Id.t) =>
  List.filter_map(uses, ~f=((binder, use)) =>
    Id.equal(binder, b) ? Some(use) : None
  );

let with_quantifiers =
    (
      quantifiers: list(quantifier),
      ~checked: Id.t => bool,
      ~whole: Typ.t,
      ~query: Typ.t,
      kept: Id.Set.t,
    )
    : Id.Set.t => {
  let queried = lazy(quantified_in(whole, query));
  let named = lazy(variables_in(query));
  let add_first = (uses, acc, b) =>
    switch (uses_of(uses, b)) {
    | [first, ..._] => Id.Set.add(acc, first)
    | [] => acc
    };
  let place = (acc, { named_by, binders, uses, mentions, _ } as q) => {
    let copies = b =>
      List.Assoc.find(q.copies, b, ~equal=Id.equal)
      |> Option.value(~default=[b]);
    let is_in = (ids, b) => List.exists(copies(b), ~f=Id.Set.mem(ids));
    let is_queried = List.exists(binders, ~f=is_in(Lazy.force(queried)));
    let is_type_asked = is_queried || Id.Set.mem(kept, named_by);
    let is_poly = Option.exists(q.shape, ~f=Id.Set.mem(kept));
    let is_used = (uses, b) =>
      List.exists(uses_of(uses, b), ~f=Id.Set.mem(kept));
    let asked = List.filter(binders, ~f=is_in(kept));
    let is_matched =
      Option.exists(q.checked_against, ~f=checked)
      && List.exists(binders, ~f=b =>
           is_in(kept, b)
           || is_used(uses, b)
           || is_in(Lazy.force(named), b)
         );
    let ordered =
      if (is_queried || is_matched) {
        binders;
      } else if (!is_type_asked) {
        [];
      } else if (List.is_empty(asked) && is_poly) {
        List.take(binders, 1);
      } else {
        asked;
      };
    let missing =
      List.filter(binders, ~f=b =>
        is_used(mentions, b) || is_in(Lazy.force(named), b)
      );
    let is_named =
      !List.is_empty(ordered)
      || !List.is_empty(missing)
      || List.exists(binders, ~f=is_used(uses));
    let acc =
      List.fold(
        List.concat_map(asked, ~f=copies),
        ~init=acc,
        ~f=Id.Set.remove,
      );
    let acc = is_named ? Id.Set.add(acc, named_by) : acc;
    let acc = List.fold(missing, ~init=acc, ~f=add_first(uses));
    List.fold(ordered, ~init=acc, ~f=add_first(uses));
  };
  let with_functions = (acc, { within, _ }) =>
    List.concat_map(within, ~f=((use, functions)) =>
      Id.Set.mem(acc, use) ? functions : []
    )
    |> List.fold(~init=acc, ~f=Id.Set.add);
  List.fold(quantifiers, ~init=kept, ~f=(acc, q) =>
    with_functions(place(acc, q), q)
  );
};

let rec unwrapped = (p: Pat.t): Pat.t =>
  switch (Pat.term_of(p)) {
  | Parens(p)
  | Projector(_, p) => unwrapped(p)
  | _ => p
  };

let bound_ids = (p: Pat.t): list(Id.t) =>
  List.map(Pat.bindings(p), ~f=({ id, _ }) => id);

type definition = {
  def: Exp.t,
  ids: list(Id.t),
};

type definitions = Id.Map.t(definition);

let unannotated_definitions = (map: Statics.Map.t): definitions => {
  let rec binders = (p: Pat.t): list(Id.t) =>
    switch (Pat.term_of(p)) {
    | Var(_) => [Pat.rep_id(p)]
    | Parens(p)
    | Projector(_, p) => binders(p)
    | Tuple(entries) =>
      List.concat_map(entries, ~f=e => binders(TupleEntry.value(e)))
    | ListLit(ps) => List.concat_map(ps, ~f=binders)
    | Cons(a, b) => binders(a) @ binders(b)
    | _ => []
    };
  let define = (acc, p, def) => {
    let (p, whole) =
      Option.is_some(FunctionSugar.detect(p))
        ? FunctionSugar.desugar(p, def) : (p, def);
    List.fold(binders(p), ~init=acc, ~f=(acc, b) =>
      Id.Map.set(
        acc,
        ~key=b,
        ~data={
          def: whole,
          ids: [Exp.rep_id(whole), Exp.rep_id(def)],
        },
      )
    );
  };
  Id.Map.fold(map, ~init=Id.Map.empty, ~f=(~key as _, ~data, acc) =>
    switch (data) {
    | InfoExp({ user_term: { term: Let(p, def, _), _ }, _ })
    | InfoMod({ user_term: { term: ModLet(p, def), _ }, _ }) =>
      define(acc, p, def)
    | _ => acc
    }
  );
};

let uses_behind =
    (
      map: Statics.Map.t,
      definitions: definitions,
      ~found: (Id.t, option(definition)) => bool,
      e: Exp.t,
    )
    : option(list(Id.t)) => {
  let seen = ref(Id.Set.empty);
  let uses = ref(None);
  let is_builtin = f =>
    switch (Exp.term_of(Exp.strip_wrappers(f))) {
    | Var(x) =>
      Id.Map.find(map, Exp.rep_id(Exp.strip_wrappers(f)))
      |> Option.bind(~f=info => Ctx.lookup_var(Info.ctx_of(info), x))
      |> Option.exists(~f=({ id, _ }: Ctx.var_entry) =>
           !Id.Map.mem(map, id)
         )
    | _ => false
    };
  let rec visit = (through, e: Exp.t): unit =>
    ignore(
      Exp.map_term(
        ~f_exp=
          (continue, e) => {
            if (Option.is_none(uses^)) {
              switch (Exp.term_of(e)) {
              | Asc(_) => ()
              | Let(_, _, body)
              | Seq(_, body) => visit(through, body)
              | Ap(_, f, arg) =>
                visit(through, f);
                if (is_builtin(f)) {
                  visit(through, arg);
                };
              | If(_, a, b) =>
                visit(through, a);
                visit(through, b);
              | Var(x) => use(through, e, x)
              | _ => ignore(continue(e))
              };
            };
            e;
          },
        e,
      ),
    )
  and use = (through, e, x) =>
    switch (Id.Map.find(map, Exp.rep_id(e))) {
    | Some(info) =>
      Ctx.lookup_var(Info.ctx_of(info), x)
      |> Option.iter(~f=({ id, _ }: Ctx.var_entry) =>
           if (!Id.Set.mem(seen^, id)) {
             seen := Id.Set.add(seen^, id);
             let through = [Exp.rep_id(e), ...through];
             let definition = Id.Map.find(definitions, id);
             if (found(id, definition)) {
               uses := Some(through);
             } else {
               Option.iter(definition, ~f=({ def, _ }) =>
                 visit(through, def)
               );
             };
           }
         )
    | None => ()
    };
  visit([], e);
  uses^;
};

let rests_on_itself =
    (map: Statics.Map.t, definitions: definitions, ~case: Id.t, arm: Id.t)
    : bool => {
  let around =
    Id.Map.find(map, case)
    |> Option.value_map(~default=[], ~f=Info.ancestors_of)
    |> Id.Set.of_list;
  let is_around = (_, definition) =>
    Option.exists(definition, ~f=({ ids, _ }) =>
      List.exists(ids, ~f=Id.Set.mem(around))
    );
  switch (Id.Map.find(map, arm)) {
  | Some(InfoExp({ user_term, _ })) =>
    uses_behind(map, definitions, ~found=is_around, user_term)
    |> Option.is_some
  | _ => false
  };
};

type own_typing = {
  whole: Id.t,
  parts: list((option(int), list(Id.t))),
  within: list(Id.t),
};

let own_typings =
    (map: Statics.Map.t, definitions: definitions): list(own_typing) => {
  let is_expected = e =>
    switch (Id.Map.find(map, Exp.rep_id(e))) {
    | Some(InfoExp({ ana, _ })) => !Slicer.is_unknown(ana)
    | _ => false
    };
  let part = (~among, i, p: Pat.t, def: Exp.t) =>
    switch (Pat.term_of(unwrapped(p))) {
    | Var(_) when is_expected(def) && Exp.is_fun(def) =>
      uses_behind(
        map,
        definitions,
        ~found=(id, _) => List.mem(among, id, ~equal=Id.equal),
        def,
      )
      |> Option.map(~f=uses => ((i, uses), Exp.rep_id(def)))
    | _ => None
    };
  let of_let = (p, def) => {
    let inner = Exp.strip_wrappers(def);
    let among = bound_ids(p);
    let found =
      switch (Pat.term_of(unwrapped(p)), Exp.term_of(inner)) {
      | (Tuple(ps), Tuple(defs)) when List.length(ps) == List.length(defs) =>
        List.map2_exn(ps, defs, ~f=(p, def) =>
          (TupleEntry.value(p), TupleEntry.value(def))
        )
        |> List.filter_mapi(~f=(i, (p, def)) =>
             part(~among, Some(i), p, def)
           )
      | _ => Option.to_list(part(~among, None, p, def))
      };
    switch (found) {
    | [] => []
    | _ => [
        {
          whole: Exp.rep_id(def),
          parts: List.map(found, ~f=fst),
          within: [
            Exp.rep_id(def),
            Exp.rep_id(inner),
            ...List.map(found, ~f=snd),
          ],
        },
      ]
    };
  };
  Id.Map.fold(map, ~init=[], ~f=(~key, ~data, acc) =>
    switch (data) {
    | InfoExp({ user_term: { term: Let(p, def, _), _ } as e, _ })
        when Id.equal(key, Exp.rep_id(e)) =>
      of_let(p, def) @ acc
    | _ => acc
    }
  );
};

let own_typing_uses =
    (typings: list(own_typing), ~expected: Id.t => Typ.t): Id.Set.t =>
  List.concat_map(
    typings,
    ~f=({ whole, parts, _ }) => {
      let q = expected(whole);
      let asked = i =>
        switch (i) {
        | None => !Slicer.is_gap(q)
        | Some(i) =>
          List.nth(TypGap.entries(q), i)
          |> Option.exists(~f=e => !Slicer.is_gap(TupleEntry.value(e)))
        };
      List.concat_map(parts, ~f=((i, uses)) => asked(i) ? uses : []);
    },
  )
  |> Id.Set.of_list;

let binders_signed =
    (
      map: Statics.Map.t,
      quantifiers: list(quantifier),
      ~queried: Id.Set.t,
      kept: Id.Set.t,
    )
    : Id.Set.t => {
  let is_queried = q =>
    List.exists(q.copies, ~f=((_, copies)) =>
      List.exists(copies, ~f=Id.Set.mem(queried))
    );
  let all_named = q =>
    List.filter_map(q.binders, ~f=b => List.hd(uses_of(q.uses, b)));
  let is_used = q =>
    List.exists(q.uses, ~f=((_, use)) => Id.Set.mem(kept, use));
  let signature_of = line =>
    switch (Id.Map.find(map, line)) {
    | Some(InfoPat({ user_term, _ })) =>
      let places =
        annotation_binders(user_term) |> List.concat_map(~f=IdTagged.ids);
      List.find(quantifiers, ~f=q =>
        Option.is_none(q.checked_against)
        && List.exists(q.binders, ~f=List.mem(places, ~equal=Id.equal))
      );
    | _ => None
    };
  List.filter(quantifiers, ~f=q => is_queried(q) && is_used(q))
  |> List.concat_map(~f=q =>
       switch (Option.bind(q.checked_against, ~f=signature_of)) {
       | Some(signature) when is_used(signature) =>
         all_named(q) @ all_named(signature)
       | _ => []
       }
     )
  |> Id.Set.of_list;
};

let given_label = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ label_inference: Some(SingletonLabelInference(_)), _ })) =>
    true
  | _ => false
  };

let rec takes_label = (map: Statics.Map.t, id: Id.t): bool =>
  given_label(map, id)
  || Id.Map.find(map, id)
  |> Option.map(~f=Info.ancestors_of)
  |> Option.bind(~f=List.find(~f=a => !Id.equal(a, id)))
  |> Option.exists(~f=parent =>
       switch (Id.Map.find(map, parent)) {
       | Some(Info.InfoExp({ user_term: { term: Parens(_), _ }, _ })) =>
         takes_label(map, parent)
       | _ => false
       }
     );

let names_one = (whole: Typ.t): option(Typ.t) =>
  switch (TypGap.entries(whole)) {
  | [entry] when Option.is_some(TypGap.entry_name(entry)) =>
    Some(TypGap.rebuild_entries(whole, (_, e) => TypGap.without_value(e)))
  | _ => None
  };

let expects_one_label = (info: Info.t): bool =>
  switch (info) {
  | InfoExp({ ctx, ana, _ }) =>
    Option.is_some(names_one(MatchedTyp.head(ctx, ana)))
  | _ => false
  };

let type_nodes = (map: Statics.Map.t, ty: Typ.t): Id.Set.t => {
  let sources = TypSource.nodes(map);
  let found = ref([]);
  let _ =
    Typ.map_term(
      ~f_typ=
        (continue, t) => {
          found := [Typ.rep_id(t), ...sources(IdTagged.ids(t))] @ found^;
          continue(t);
        },
      ty,
    );
  Id.Set.of_list(found^);
};

type label_evidence = {
  written: bool,
  expecting: Id.t,
  expected: Typ.t,
  annotation: option(Id.Set.t),
  decides: list(Id.t),
  evidence: list((Id.t, Typ.t)),
};

let label_evidence = (map: Statics.Map.t): list(label_evidence) => {
  let expected_label = (info: Info.t): Typ.t =>
    switch (info) {
    | InfoExp({ ctx, ana, _ }) =>
      names_one(MatchedTyp.head(ctx, ana))
      |> Option.value(~default=TypGap.gap)
    | _ => TypGap.gap
    };
  let rec label_added_within = (e: Exp.t) =>
    given_label(map, Exp.rep_id(e))
    || List.exists(
         LabeledTupleStaticsHelpers.value_positions(e),
         ~f=label_added_within,
       );
  let writes_label = (info: Info.t): option(Typ.t) =>
    switch (info) {
    | InfoExp({ user_term: { term: Match(_) | If(_), _ }, _ }) => None
    | InfoExp({ user_term, ctx, syn_ty, elab_syn_ty, _ })
        when !Typ.is_unknown(syn_ty) && !label_added_within(user_term) =>
      names_one(MatchedTyp.head(ctx, elab_syn_ty))
    | _ => None
    };
  let typed = arm => {
    let id = Exp.rep_id(arm);
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ syn_ty, elab_syn_ty, _ })) when !Typ.is_unknown(syn_ty) =>
      Some((id, elab_syn_ty))
    | _ => None
    };
  };
  Id.Map.to_alist(map)
  |> List.filter_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term, ctx, _ })
           when
             Id.equal(id, Exp.rep_id(user_term)) && expects_one_label(info) =>
         let arms =
           (
             switch (Exp.term_of(user_term)) {
             | If(_, a, b) => [a, b]
             | Match(_, rules) => List.map(rules, ~f=snd)
             | _ => []
             }
           )
           |> List.filter_map(~f=typed);
         switch (Slicer.first_conflict(ctx, arms), writes_label(info)) {
         | ([], Some(label)) =>
           Some({
             written: true,
             expecting: id,
             expected: expected_label(info),
             annotation:
               switch (Exp.term_of(Exp.strip_wrappers(user_term))) {
               | Asc(_, ty) => Some(type_nodes(map, ty))
               | _ => None
               },
             decides: [id],
             evidence: [(id, label)],
           })
         | ([], None) => None
         | (evidence, _) =>
           Some({
             written: false,
             expecting: id,
             expected: expected_label(info),
             annotation: None,
             decides: List.map(arms, ~f=fst),
             evidence,
           })
         };
       | _ => None
       }
     );
};

let path_to_label = (map: Statics.Map.t, id: Id.t): list(Id.t) => {
  let expects_label = a =>
    Id.Map.find(map, a) |> Option.exists(~f=expects_one_label);
  Id.Map.find(map, id)
  |> Option.value_map(~default=[], ~f=hosts_of(map))
  |> List.take_while(~f=expects_label);
};

let label_passed_from = (map: Statics.Map.t, id: Id.t): Id.t =>
  List.last(path_to_label(map, id)) |> Option.value(~default=id);

let rec binder_host = (r: t, ancestors: list(Id.t)): option(Info.t) =>
  switch (ancestors) {
  | [] => None
  | [a, ...rest] =>
    switch (Id.Map.find(r.map, a)) {
    | Some(InfoTPat(_)) => binder_host(r, rest)
    | host => host
    }
  };

let ctx_at = (r: t, id: Id.t): Ctx.t =>
  switch (Id.Map.find(r.map, id)) {
  | Some(InfoTPat({ ancestors, ctx, _ })) =>
    switch (binder_host(r, ancestors)) {
    | Some(InfoExp({ user_term, _ })) =>
      switch (Exp.term_of(user_term)) {
      | TyAlias(_, _, body) =>
        switch (Id.Map.find(r.map, Exp.rep_id(body))) {
        | Some(info) => Info.ctx_of(info)
        | None => ctx
        }
      | _ => ctx
      }
    | _ => ctx
    }
  | Some(info) => Info.ctx_of(info)
  | None => r.ctx
  };

let shaped_for = (r: t, (id, _) as n: node, q: Typ.t): Typ.t =>
  switch (Id.Map.find(r.map, id), view(r, n)) {
  | (Some(InfoExp(_) | InfoPat(_)), Some(ty))
      when TypGap.computed(q) && !TypGap.computed(ty) =>
    let whnf = Typ.weak_head_normalize(ctx_at(r, id), q);
    switch (Typ.term_of(whnf)) {
    | Unknown(_) => q
    | _ => whnf
    };
  | _ => q
  };

let builds_tuple = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term, _ })) =>
    switch (Exp.term_of(user_term)) {
    | Parens(_)
    | Var(_)
    | Asc(_)
    | Let(_)
    | TyAlias(_)
    | Use(_)
    | Ap(_)
    | TypAp(_)
    | If(_)
    | Match(_)
    | Seq(_)
    | Filter(_)
    | Dot(_)
    | ModuleExp(_) => false
    | _ => true
    }
  | Some(InfoPat({ user_term, _ })) =>
    switch (Pat.term_of(user_term)) {
    | Parens(_)
    | Var(_)
    | Asc(_) => false
    | _ => true
    }
  | _ => true
  };

let rec oriented_bare =
        (~builds: bool, ctx: Ctx.t, whole: Typ.t, asked: Typ.t, q: Typ.t)
        : Typ.t =>
  switch (Typ.term_of(whole), Typ.term_of(asked)) {
  | _ when Slicer.is_gap(q) => q
  | (_, ProdProjection(product, label)) =>
    let projected =
      switch (Label.name(label)) {
      | Some(name) => TypGap.named_value(product, name)
      | None => Some(TypGap.gap)
      };
    Slicer.is_gap(product) || Option.exists(projected, ~f=Slicer.is_gap)
      ? TypGap.gap : q;
  | (ProdExtension(left, right), Prod(_)) =>
    Slicer.extension(ctx, left, right, asked)
    |> Option.value_map(~default=q, ~f=((a, b)) =>
         Typ.temp(ProdExtension(a, b))
       )
  | (Prod(_), ProdExtension(left, right))
      when !builds && (Slicer.is_gap(left) || Slicer.is_gap(right)) => q
  | (Prod(_), ProdExtension(left, right)) =>
    let labelled = name =>
      List.find_map([right, left], ~f=TypGap.named_value(_, name));
    List.concat_map([right, left], ~f=TypGap.entries)
    |> List.for_all(~f=e => Option.is_none(TypGap.entry_name(e)))
      ? q
      : TypGap.rebuild_entries(whole, (_, item) =>
          Option.bind(TypGap.entry_name(item), ~f=labelled)
          |> Option.value_map(
               ~default=TypGap.gap_entry,
               ~f=TypGap.with_value(item),
             )
        );
  | (a, b)
      when
        Poly.equal(Typ.cls_of_term(a), Typ.cls_of_term(b))
        && !List.is_empty(TypGap.children(whole))
        && List.length(TypGap.children(whole))
        == List.length(TypGap.children(asked)) =>
    let parts = TypGap.children(whole);
    TypGap.rebuild(asked, (i, sub) =>
      oriented_bare(~builds=false, ctx, List.nth_exn(parts, i), sub, sub)
    );
  | _ => q
  };

let oriented_to =
    (~builds: bool=false, ctx: Ctx.t, ty: Typ.t, q: Typ.t): Typ.t =>
  Slicer.is_gap(q)
    ? q
    : oriented_bare(~builds, ctx, TypGap.unparen(ty), TypGap.unparen(q), q);

let oriented = (r: t, (id, _) as n: node, q: Typ.t): Typ.t =>
  switch (view(r, n)) {
  | Some(ty) =>
    oriented_to(~builds=builds_tuple(r.map, id), ctx_at(r, id), ty, q)
  | None => q
  };

let is_ascription = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoPat({ user_term: { term: Asc(_), _ }, cls, _ })) =>
    !Poly.equal(cls, Cls.Pat(ApFunc))
  | _ => false
  };

let header_of = (map: Statics.Map.t, id: Id.t): option(Id.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoPat({ cls: Pat(ApFunc), ancestors: [f, ..._], _ })) =>
    Some(f)
  | _ => None
  };

let named_function = (map: Statics.Map.t, f: Id.t): list(Id.t) =>
  switch (Id.Map.find(map, f)) {
  | Some(InfoPat({ user_term, _ })) =>
    Option.to_list(named_binder(user_term))
  | _ => []
  };

let rule_at = (r: t, (id, side) as n: node): Slicer.fn => {
  let header = header_of(r.map, id);
  let (id, side): node =
    switch (header) {
    | Some(f) => (f, is_ascription(r.map, f) ? Ana : side)
    | None => n
    };
  let info = Id.Map.find(r.map, id);
  let rule = Option.bind(info, ~f=Info.rule_slicer);
  let syn =
    switch (info, rule) {
    | (_, Some(s)) => s.syn
    | (Some(InfoTPat(_)), None) => Slicer.up(id, q => q)
    | _ => Slicer.default(id).syn
    };
  let rule =
    switch (side, info) {
    | (Syn, _)
    | (Ana, Some(InfoTyp(_))) => syn
    | (Ana, None) => ((_, _) => Slicer.gap)
    | (Ana, Some(i)) =>
      let parent = List.find(Info.ancestors_of(i), ~f=a => !Id.equal(a, id));
      Slicer.ana(
        ~me=id,
        ~parent,
        rule,
        Option.value(Info.ana_slicer_of(i), ~default=Slicer.Made),
      );
    };
  switch (header) {
  | Some(f) => (
      (eng, q) => Slicer.keep(named_function(r.map, f), [rule(eng, q)])
    )
  | None => rule
  };
};

let slicer = (r: t, n: node): Slicer.fn => {
  let rule = rule_at(r, n);
  let omissible =
    switch (Id.Map.find(r.map, fst(n))) {
    | Some(InfoTyp(_)) => Slicer.is_unknown
    | _ => Slicer.is_gap
    };
  (eng, q) => omissible(q) ? Slicer.gap : rule(eng, shaped_for(r, n, q));
};

let ancestors_closed = (map: Statics.Map.t, kept: Id.Set.t): Id.Set.t => {
  let seen = Stdlib.Hashtbl.create(256);
  let rec visit = id =>
    if (!Stdlib.Hashtbl.mem(seen, id)) {
      Stdlib.Hashtbl.replace(seen, id, ());
      switch (Id.Map.find(map, id)) {
      | Some(info) =>
        visit(Info.id_of(info));
        List.iter(hosts_of(map, info), ~f=visit);
      | None => ()
      };
    };
  Id.Set.iter(kept, ~f=visit);
  Stdlib.Hashtbl.fold((id, (), acc) => Id.Set.add(acc, id), seen, kept);
};

let without_idle_items =
    (map: Statics.Map.t, ~probe: Id.t, kept: Id.Set.t): Id.Set.t => {
  let item = item(map);
  let used =
    Id.Set.fold(
      kept,
      ~init=Id.Set.empty,
      ~f=
        Fn.flip((id, acc) =>
          switch (Id.Map.find(map, id)) {
          | Some(info) when !is_item(info) =>
            switch (hosts_of(map, info)) {
            | [host, ..._] when item(host) && supplies(map, host, id) =>
              Id.Set.add(acc, host)
            | _ => acc
            }
          | _ => acc
          }
        ),
    );
  Id.Set.filter(kept, ~f=id =>
    !item(id) || Id.Set.mem(used, id) || Id.equal(id, probe)
  );
};

let binder_used = (map: Statics.Map.t, id: Id.t): option(Id.t) => {
  let binder = (ctx, x) =>
    Ctx.lookup_var(ctx, x) |> Option.map(~f=(v: Ctx.var_entry) => v.id);
  switch (Id.Map.find(map, id)) {
  | Some(
      InfoExp({
        user_term: { term: Var(x) | Constructor(x, _), _ },
        ctx,
        _,
      }),
    ) =>
    binder(ctx, x)
  | Some(InfoTyp({ user_term: { term: Var(x), _ }, ctx, _ })) =>
    binder(ctx, TyVar.written(x))
  | _ => None
  };
};

let exported = (map: Statics.Map.t, ~signed: Id.t => bool, info: Info.t): bool => {
  let is_module = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term: { term: Module(_), _ }, _ })) => true
    | _ => false
    };
  let rec go = ancestors =>
    switch (ancestors) {
    | [] => false
    | [a, ...rest] =>
      switch (Id.Map.find(map, a)) {
      | Some(InfoPat(_)) => go(rest)
      | Some(InfoTyp(_) | InfoSig(_)) => signed(a)
      | Some(host) when is_item(host) =>
        List.find(rest, ~f=is_module)
        |> Option.value_map(~default=true, ~f=signed)
      | _ => false
      }
    };
  go(
    List.filter(Info.ancestors_of(info), ~f=a =>
      !Id.equal(a, Info.id_of(info))
    ),
  );
};

let without_idle_binders =
    (map: Statics.Map.t, ~probe: Id.t, ~signed: Id.t => bool, kept: Id.Set.t)
    : Id.Set.t => {
  let used =
    Id.Set.to_list(kept)
    |> List.filter_map(~f=binder_used(map))
    |> Id.Set.of_list;
  let idle = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat({ user_term: { term: Var(_), _ }, _ }) as info) =>
      !Id.Set.mem(used, id)
      && !
           exported(
             map,
             ~signed=Id.equal(id, probe) ? signed : (_ => true),
             info,
           )
    | _ => false
    };
  let is_pattern = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat(_)) => true
    | _ => false
    };
  let binding_site = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat(_) as info) =>
      Info.ancestors_of(info)
      |> List.drop_while(~f=is_pattern)
      |> (hosts => List.take(hosts, 1))
    | _ => []
    };
  let names =
    Id.Set.to_list(kept)
    |> List.concat_map(~f=id =>
         Id.Set.mem(used, id) ? binding_site(id) : [id]
       )
    |> sugar_binder(map)
    |> Id.Set.of_list;
  Id.Set.filter(kept, ~f=id => !idle(id)) |> Id.Set.union(names);
};

let labelled_part = (whole: Typ.t, name: string): Typ.t =>
  TypGap.only_entry(whole, name, ~value=TypGap.gap);

let present_order = (~holes=false, e: Exp.t): list(Id.t) => {
  let acc = ref([]);
  let add = id => acc := [id, ...acc^];
  let _ =
    Exp.map_term(
      ~f_exp=
        (continue, e) => {
          switch (Exp.term_of(e)) {
          | EmptyHole when !holes => ()
          | _ => add(Exp.rep_id(e))
          };
          continue(e);
        },
      ~f_pat=
        (continue, p) => {
          switch (Pat.term_of(p)) {
          | EmptyHole when !holes => ()
          | _ => add(Pat.rep_id(p))
          };
          continue(p);
        },
      ~f_typ=
        (continue, t) => {
          switch (Typ.term_of(t)) {
          | Unknown(_) => ()
          | _ => add(Typ.rep_id(t))
          };
          switch (Typ.term_of(t)) {
          | Sum(variants) =>
            List.iter(
              variants,
              ~f=
                fun
                | ConstructorMap.Variant(_, { ids: [id, ..._], _ }, _) =>
                  add(id)
                | Variant(_)
                | BadEntry(_) => (),
            )
          | _ => ()
          };
          continue(t);
        },
      ~f_tpat=
        (continue, tp) => {
          switch (tp.term) {
          | EmptyHole when !holes => ()
          | _ => add(TPat.rep_id(tp))
          };
          continue(tp);
        },
      ~f_mod=
        (continue, m) => {
          switch (m.term) {
          | EmptyHole when !holes => ()
          | _ => add(IdTagged.rep_id(m))
          };
          continue(m);
        },
      ~f_mpat=
        (continue, p) => {
          switch (p.term) {
          | EmptyHole when !holes => ()
          | _ => add(MPat.rep_id(p))
          };
          continue(p);
        },
      ~f_sig=
        (continue, i) => {
          switch (i.term) {
          | EmptyHole when !holes => ()
          | _ => add(IdTagged.rep_id(i))
          };
          continue(i);
        },
      ~f_label=
        (continue, l) => {
          switch (l.term) {
          | EmptyHole when !holes => ()
          | _ => add(Label.rep_id(l))
          };
          continue(l);
        },
      ~f_eq=
        eq => {
          List.iter(eq.ids, ~f=add);
          eq;
        },
      e,
    );
  List.rev(acc^);
};

let present_ids = (e: Exp.t): Id.Set.t => Id.Set.of_list(present_order(e));

let written_ids = (e: Exp.t): Id.Set.t =>
  Id.Set.of_list(present_order(~holes=true, e));

let is_module = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term: { term: Module(_), _ }, _ })) => true
  | _ => false
  };

let at_arms = (map: Statics.Map.t, case: Id.t, q: TypSlice.t): TypSlice.t =>
  switch (Id.Map.find(map, case)) {
  | Some(InfoExp({ user_term: { term: ListLit(_), _ }, _ })) =>
    TypSlice.of_typ(Slicer.part(TypSlice.typ(q), 0))
  | _ => q
  };

let branch_leaves = (map: Statics.Map.t, id: Id.t): list((Id.t, Typ.t)) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term, _ })) =>
    switch (LabeledTupleStaticsHelpers.value_leaves(user_term)) {
    | [_, _, ..._] as leaves =>
      List.filter_map(leaves, ~f=leaf =>
        switch (Id.Map.find(map, Exp.rep_id(leaf))) {
        | Some(InfoExp({ elab_syn_ty, _ })) =>
          Some((Exp.rep_id(leaf), elab_syn_ty))
        | _ => None
        }
      )
    | _ => []
    }
  | _ => []
  };

let member_values = (e: Exp.t): list((string, Exp.t)) =>
  switch (Exp.term_of(e)) {
  | Module(items) =>
    List.filter_map(items, ~f=(item: Mod.t) =>
      switch (item.term) {
      | ModLet(p, def) =>
        switch (Pat.term_of(Pat.strip_wrappers(p))) {
        | Var(name) => Some((name, def))
        | _ => None
        }
      | _ => None
      }
    )
  | _ => []
  };

type nested_clash = {
  clashing: list(Id.t),
  met: list((Id.t, Typ.t)),
  evidence: list((node, Typ.t)),
};

let nested_clashes =
    (map: Statics.Map.t, ~joined: Typ.t, id: Id.t): list(nested_clash) => {
  let info_of = (e: Exp.t) =>
    switch (Id.Map.find(map, Exp.rep_id(e))) {
    | Some(InfoExp(info)) => Some(info)
    | _ => None
    };
  let clash = (joined: Typ.t, e: Exp.t, parts: list(Exp.t)) =>
    switch (info_of(e)) {
    | Some({ ctx, _ }) =>
      let arms =
        List.filter_map(parts, ~f=part =>
          Option.map(info_of(part), ~f=info =>
            (Exp.rep_id(part), info.elab_syn_ty)
          )
        );
      switch (Slicer.conflicting_pair(ctx, arms)) {
      | None => []
      | Some(((i, _, a), (j, _, b))) =>
        let evidence = [((i, Slicer.Syn), a), ((j, Slicer.Syn), b)];
        let clashing =
          List.filter(arms, ~f=((_, ty)) =>
            !Typ.is_consistent(ctx, ty, joined)
          )
          |> List.map(~f=fst);
        let met = List.map(arms, ~f=((id, _)) => (id, joined));
        [
          {
            clashing,
            met,
            evidence,
          },
        ];
      };
    | None => []
    };
  let is_untyped = (e: Exp.t) =>
    Option.exists(info_of(e), ~f=info => Typ.is_unknown(info.elab_syn_ty));
  let entry_part = (joined: Typ.t, i, entry: TupleEntry.t(Exp.t)) => {
    let parts = TypGap.entries(TypGap.unparen(joined));
    let named =
      TupleEntry.known_label_name(entry)
      |> Option.bind(~f=name =>
           List.find(parts, ~f=part =>
             Option.exists(TypGap.entry_name(part), ~f=String.equal(name))
           )
         );
    Option.first_some(named, List.nth(parts, i))
    |> Option.value_map(~default=TypGap.gap, ~f=TupleEntry.value);
  };
  let signed_clash = (e: Exp.t, name, value: Exp.t, joined: Typ.t) =>
    switch (info_of(e), info_of(value)) {
    | (Some({ ana, ctx, _ }), Some({ elab_syn_ty, _ }))
        when !Typ.is_consistent(ctx, elab_syn_ty, joined) =>
      let expected = Slicer.shaped(ctx, ana);
      TypGap.entries(expected)
      |> List.find_mapi(~f=(slot, entry) =>
           Option.some_if(
             Option.exists(TypGap.entry_name(entry), ~f=String.equal(name)),
             slot,
           )
         )
      |> Option.value_map(~default=[], ~f=slot =>
           [
             {
               clashing: [Exp.rep_id(value)],
               met: [],
               evidence: [
                 (
                   (Exp.rep_id(e), Slicer.Ana),
                   Slicer.wrap_entry(
                     ctx,
                     expected,
                     slot,
                     TypGap.without_value,
                   ),
                 ),
               ],
             },
           ]
         );
    | _ => []
    };
  let rec clashes_in = (joined: Typ.t, e: Exp.t): list(nested_clash) => {
    let parts = LabeledTupleStaticsHelpers.value_positions(e);
    let within = (joined, parts) =>
      List.concat_map(parts, ~f=clashes_in(joined));
    switch (Exp.term_of(e)) {
    | If(_)
    | Match(_) when is_untyped(e) =>
      clash(joined, e, parts) @ within(joined, parts)
    | ListLit((elements, _)) =>
      let element = Slicer.part(joined, 0);
      clash(element, e, elements) @ within(element, elements);
    | Tuple(entries) =>
      List.concat_mapi(entries, ~f=(i, entry) =>
        clashes_in(entry_part(joined, i, entry), TupleEntry.value(entry))
      )
    | Fun(_, body, _, _) => clashes_in(Slicer.part(joined, 1), body)
    | TypFun(_, body, _) => clashes_in(Slicer.part(joined, 0), body)
    | Module(_) =>
      List.concat_map(
        member_values(e),
        ~f=((name, value)) => {
          let part =
            TypGap.named_value(TypGap.unparen(joined), name)
            |> Option.value(~default=TypGap.gap);
          signed_clash(e, name, value, part) @ clashes_in(part, value);
        },
      )
    | _ => within(joined, parts)
    };
  };
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term, _ })) => clashes_in(joined, user_term)
  | _ => []
  };
};

let value_leaves_of = (map: Statics.Map.t, id: Id.t): list(Exp.t) =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term, _ })) =>
    LabeledTupleStaticsHelpers.value_leaves(user_term)
  | _ => []
  };

let shown = (e: Exp.t, ~kept: Id.Set.t): bool => {
  let inner = Exp.strip_wrappers(e);
  switch (Exp.term_of(inner)) {
  | EmptyHole => false
  | _ => Id.Set.mem(kept, Exp.rep_id(inner))
  };
};

let rec type_shown = (map: Statics.Map.t, e: Exp.t, ~kept: Id.Set.t): Typ.t => {
  let inner = Exp.strip_wrappers(e);
  switch (Id.Map.find(map, Exp.rep_id(inner)), Exp.term_of(inner)) {
  | (Some(InfoExp({ elab_syn_ty, _ })), Tuple(entries)) =>
    let ty = TypGap.unparen(elab_syn_ty);
    List.length(TypGap.entries(ty)) == List.length(entries)
      ? TypGap.rebuild_entries(ty, (i, part) =>
          TypGap.with_value(
            part,
            type_shown(
              map,
              TupleEntry.value(List.nth_exn(entries, i)),
              ~kept,
            ),
          )
        )
        |> TypGap.or_gap
      : TypGap.gap;
  | (Some(InfoExp({ elab_syn_ty, _ })), Atom(_)) when shown(inner, ~kept) =>
    TypGap.known(elab_syn_ty)
  | _ => TypGap.gap
  };
};

let label_names = (map: Statics.Map.t, kept: Id.Set.t): list(string) =>
  Id.Set.to_list(kept)
  |> List.filter_map(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoLabel({ user_term, _ })) => Label.name(user_term)
       | _ => None
       }
     );

let member_names = (map: Statics.Map.t, kept: Id.Set.t): list(string) =>
  Id.Set.to_list(kept)
  |> List.concat_map(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoExp({ user_term: { term: Module(items), _ }, _ })) =>
         ModuleHelpers.value_exports(items)
         |> List.filter(~f=(e: ModuleHelpers.value_export) =>
              Id.Set.mem(kept, Pat.rep_id(e.name_pat))
            )
         |> List.map(~f=(e: ModuleHelpers.value_export) => e.name)
       | _ => []
       }
     );

let gives_value = (map: Statics.Map.t, ~host: Id.t, id: Id.t): bool =>
  switch (Id.Map.find(map, host)) {
  | Some(InfoExp({ user_term, _ })) =>
    LabeledTupleStaticsHelpers.value_positions(user_term)
    |> List.exists(~f=e => Id.equal(Exp.rep_id(e), id))
  | _ => false
  };

let labels_of_kept_entries =
    (map: Statics.Map.t, ~arm: Id.t, ~asked: Typ.t, kept: Id.Set.t): Id.Set.t => {
  let rec of_exp = (asked: Typ.t, e: Exp.t): list(Id.t) => {
    let asked_of = (i, entry) => {
      let parts = TypGap.entries(asked);
      switch (TupleEntry.known_label_name(entry)) {
      | Some(name) =>
        List.find(parts, ~f=part =>
          Option.exists(TypGap.entry_name(part), ~f=String.equal(name))
        )
      | None => List.nth(parts, i)
      };
    };
    LabeledTupleStaticsHelpers.value_leaves(e)
    |> List.concat_map(~f=(leaf: Exp.t) =>
         switch (Exp.term_of(leaf)) {
         | Tuple(entries) when Id.Set.mem(kept, Exp.rep_id(leaf)) =>
           List.concat_mapi(
             TupleEntry.without_repeated_labels(entries),
             ~f=(i, entry) => {
               let value = TupleEntry.value(entry);
               let part = asked_of(i, entry);
               Id.Set.mem(kept, Exp.rep_id(value))
                 ? Slicer.label_marks(entry)
                   @ of_exp(
                       Option.value_map(
                         part,
                         ~default=TypGap.gap,
                         ~f=TupleEntry.value,
                       ),
                       value,
                     )
                 : [];
             },
           )
         | _ => []
         }
       );
  };
  switch (Id.Map.find(map, arm)) {
  | Some(InfoExp({ user_term, _ })) =>
    Id.Set.of_list(of_exp(asked, user_term))
  | _ => Id.Set.empty
  };
};

let labels_of_shaped_entries =
    (map: Statics.Map.t, ~asked: list(string), kept: Id.Set.t): Id.Set.t => {
  let annotated = (p: Pat.t) => {
    let found = ref(false);
    let _ =
      Pat.map_term(
        ~f_typ=
          (_, t) => {
            if (Id.Set.mem(kept, Typ.rep_id(t))) {
              found := true;
            };
            t;
          },
        p,
      );
    found^;
  };
  let shaped = (p: Pat.t) => {
    let inner = Pat.strip_wrappers(p);
    switch (Pat.term_of(inner)) {
    | Var(_)
    | Wild
    | EmptyHole => false
    | _ => Id.Set.mem(kept, Pat.rep_id(inner))
    };
  };
  Id.Set.to_list(kept)
  |> List.concat_map(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoExp({ user_term: { term: Tuple(entries), _ } as e, _ }))
           when Id.equal(Exp.rep_id(e), id) =>
         List.concat_map(
           TupleEntry.without_repeated_labels(entries), ~f=entry =>
           shown(TupleEntry.value(entry), ~kept)
           && Option.exists(
                TupleEntry.known_label_name(entry),
                ~f=List.mem(asked, _, ~equal=String.equal),
              )
             ? Slicer.label_marks(entry) : []
         )
       | Some(InfoPat({ user_term: { term: Tuple(entries), _ } as p, _ }))
           when Id.equal(Pat.rep_id(p), id) =>
         List.concat_map(
           TupleEntry.without_repeated_labels(entries), ~f=entry =>
           (
             annotated(TupleEntry.value(entry))
             || shaped(TupleEntry.value(entry))
           )
           && Option.exists(
                TupleEntry.known_label_name(entry),
                ~f=List.mem(asked, _, ~equal=String.equal),
              )
             ? Slicer.label_marks(entry) : []
         )
       | _ => []
       }
     )
  |> Id.Set.of_list;
};

let names_around_type = (map: Statics.Map.t, id: Id.t): Id.Set.t =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoTyp(_) as info) =>
    let rec go = (child, hosts) =>
      switch (hosts) {
      | [] => []
      | [host, ...rest] =>
        let names =
          switch (Id.Map.find(map, host)) {
          | Some(InfoTyp({ user_term: { term: Prod(entries), _ }, _ })) =>
            List.find(entries, ~f=entry =>
              Id.equal(Typ.rep_id(TupleEntry.value(entry)), child)
            )
            |> Option.value_map(~default=[], ~f=Slicer.label_marks)
          | Some(InfoSig({ user_term: { term: SigLet(p), _ }, _ })) =>
            List.map(Pat.bindings(p), ~f=(b: Binding.t) => b.id)
          | _ => []
          };
        names @ go(host, rest);
      };
    hosts_of(map, info)
    |> List.filter(~f=a => !Id.equal(a, id))
    |> go(id)
    |> Id.Set.of_list;
  | _ => Id.Set.empty
  };

type shared_arity = {
  applied: (~asked: list(Id.t), Id.Set.t) => bool,
  shells: Id.Set.t,
};

let shared_arities = (map: Statics.Map.t): list(shared_arity) => {
  let applications =
    Id.Map.fold(map, ~init=[], ~f=(~key, ~data, acc) =>
      switch (data) {
      | Info.InfoExp({ user_term: { term: Ap(_, f, arg), _ } as e, _ })
          when Id.equal(key, Exp.rep_id(e)) =>
        switch (Exp.term_of(arg)) {
        | Tuple(es) => [
            (Exp.rep_id(f), Exp.rep_id(arg), List.length(es)),
            ...acc,
          ]
        | _ => acc
        }
      | _ => acc
      }
    );
  Id.Map.fold(map, ~init=[], ~f=(~key, ~data, acc) =>
    switch (data) {
    | Info.InfoExp({ user_term: { term: TypAp(f, arg), _ } as e, _ })
        when Id.equal(key, Exp.rep_id(e)) =>
      switch (Exp.term_of(Exp.strip_wrappers(f))) {
      | TypFun(tp, _, _) =>
        let binders = Slicer.binder_shape(tp);
        let arguments =
          Option.is_some(TypDeferral.group(arg)) ? [Typ.rep_id(arg)] : [];
        List.is_empty(binders) || List.is_empty(arguments)
          ? acc
          : [
            {
              applied: (~asked, _) => List.mem(asked, key, ~equal=Id.equal),
              shells: Id.Set.of_list(binders @ arguments),
            },
            ...acc,
          ];
      | _ => acc
      }
    | Info.InfoExp({ user_term: { term: DeferredAp(_, args), _ } as e, _ })
        when Id.equal(key, Exp.rep_id(e)) =>
      switch (
        List.map(args, ~f=TupleEntry.value)
        |> List.filter(~f=Exp.is_deferral)
      ) {
      | [_, _, ..._] as deferrals =>
        let applied = (~asked, kept) =>
          Id.Set.mem(kept, key)
          && List.exists(applications, ~f=((f, argument, arity)) =>
               arity == List.length(deferrals)
               && Id.Set.mem(kept, f)
               && List.mem(asked, argument, ~equal=Id.equal)
             );
        [
          {
            applied,
            shells: Id.Set.of_list(List.map(deferrals, ~f=Exp.rep_id)),
          },
          ...acc,
        ];
      | _ => acc
      }
    | _ => acc
    }
  );
};

let with_shared_arities =
    (arities: list(shared_arity), ~asked: list(Id.t), kept: Id.Set.t)
    : Id.Set.t =>
  List.filter(arities, ~f=a =>
    a.applied(~asked, kept)
    && !Id.Set.is_empty(Id.Set.inter(a.shells, kept))
  )
  |> List.map(~f=a => a.shells)
  |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);

let unlike_kept_parts =
    (map: Statics.Map.t, ~arms: list(Id.t), kept: Id.Set.t): Id.Set.t => {
  let typed = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ elab_syn_ty, ctx, _ })) => Some((elab_syn_ty, ctx))
    | _ => None
    };
  let parent = id =>
    Id.Map.find(map, id)
    |> Option.bind(~f=info =>
         Info.ancestors_of(info) |> List.find(~f=a => !Id.equal(a, id))
       );
  let in_parens = id =>
    switch (parent(id) |> Option.bind(~f=Id.Map.find(map))) {
    | Some(InfoExp({ user_term: { term: Parens(_), _ }, _ })) => true
    | _ => false
    };
  let rec up_to_arm = id =>
    if (List.mem(arms, id, ~equal=Id.equal)) {
      [id];
    } else {
      switch (parent(id)) {
      | Some(outer) when in_parens(id) =>
        switch (up_to_arm(outer)) {
        | [] => []
        | path => [id, ...path]
        }
      | _ => []
      };
    };
  Id.Set.to_list(kept)
  |> List.concat_map(~f=id =>
       switch (parent(id), typed(id)) {
       | (Some(host), Some((part, _))) when !in_parens(id) =>
         switch (typed(host), up_to_arm(host)) {
         | (Some((whole, ctx)), [_, ..._] as path)
             when !Typ.is_consistent(ctx, part, whole) => path
         | _ => []
         }
       | _ => []
       }
     )
  |> Id.Set.of_list;
};

let unknown_once_sliced = (map: Statics.Map.t, id: Id.t): bool => {
  let rec unknown = (ctx, e: Exp.t) =>
    switch (e.term) {
    | Parens(e) => unknown(ctx, e)
    | Constructor(name, _) => Option.is_some(Ctx.lookup_var(ctx, name))
    | Var(_)
    | Ap(_)
    | TypAp(_)
    | DeferredAp(_)
    | Dot(_)
    | Let(_)
    | TyAlias(_)
    | Use(_)
    | ModuleExp(_)
    | If(_)
    | Match(_)
    | EmptyHole => true
    | _ => false
    };
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term, ctx, _ })) => unknown(ctx, user_term)
  | _ => false
  };
};

let label_decided = (map: Statics.Map.t, hosts: list(Id.t)): list(Id.t) => {
  let arms = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term, _ })) =>
      switch (Exp.term_of(user_term)) {
      | If(_, a, b) => List.map([a, b], ~f=Exp.rep_id)
      | Match(_, rules) => List.map(rules, ~f=((_, e)) => Exp.rep_id(e))
      | _ => []
      }
    | _ => []
    };
  let mixed =
    List.map(hosts, ~f=arms)
    |> List.filter(~f=List.exists(~f=given_label(map)));
  let leaves = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoExp({ user_term, _ })) when given_label(map, id) =>
      LabeledTupleStaticsHelpers.value_leaves(user_term)
      |> List.map(~f=Exp.rep_id)
    | _ => []
    };
  List.filter(hosts, ~f=h =>
    given_label(map, h)
    || List.exists(mixed, ~f=List.mem(_, h, ~equal=Id.equal))
  )
  @ List.concat_map(hosts, ~f=leaves)
  |> List.dedup_and_sort(~compare=Id.compare);
};

let annotated_module = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(
      InfoExp({
        user_term: { term: Module(_), _ },
        ctx,
        ana,
        elab_syn_ty,
        _,
      }),
    ) =>
    Slicer.members_annotated(ctx, MatchedTyp.head(ctx, ana), elab_syn_ty)
  | _ => false
  };

let module_of_items = (map: Statics.Map.t, id: Id.t): option(Id.t) =>
  Id.Map.find(map, id)
  |> Option.value_map(~default=[], ~f=Info.ancestors_of)
  |> List.cons(id)
  |> List.find(~f=a => !item(map, a));

let without_own_parts =
    (map: Statics.Map.t, ~probe: Id.t, kept: Id.Set.t): Id.Set.t =>
  switch (Id.Map.find(map, probe)) {
  | Some(InfoExp({ user_term, _ })) =>
    switch (Exp.term_of(user_term)) {
    | Constructor(_) => kept
    | _ =>
      let within = id =>
        Id.Map.find(map, id)
        |> Option.exists(~f=info =>
             List.mem(Info.ancestors_of(info), probe, ~equal=Id.equal)
           );
      Id.Set.diff(kept, present_ids(user_term))
      |> Id.Set.filter(~f=id => !within(id));
    }
  | _ => kept
  };

type signing = {
  signed: Id.t,
  items: list(Id.t),
  names: list(string),
  collapses: bool,
  untyped: list(string),
  named_by: Id.Set.t,
  carried_by: Id.Set.t,
  signature: list(Id.Set.t),
};

let extended = (ana: Typ.t): bool =>
  switch (Typ.term_of(TypGap.unparen(ana))) {
  | ProdExtension(_) => true
  | _ => false
  };

let common = (parts: list(Id.Set.t)): Id.Set.t =>
  List.reduce(parts, ~f=Id.Set.inter) |> Option.value(~default=Id.Set.empty);

let entry_type = (whole: Typ.t, name: string): Typ.t =>
  TypGap.named_value(whole, name) |> Option.value(~default=TypGap.gap);

let signings =
    (map: Statics.Map.t, ~asking: (node, Typ.t) => Id.Set.t): list(signing) => {
  let in_signature = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoSig(_)) => true
    | _ => false
    };
  let binder = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoPat(_)) => true
    | _ => false
    };
  let labelled_values = ids =>
    Id.Set.to_list(ids)
    |> List.filter_map(~f=marked_entry(map))
    |> List.map(~f=entry => entry.value);
  let names_entry = id => Option.is_some(marked_entry(map, id));
  let carriers = ids =>
    Id.Set.to_list(ids)
    |> List.concat_map(~f=id =>
         switch (Id.Map.find(map, id)) {
         | Some(InfoExp({ user_term: { term: Var(_), _ } as e, _ }))
             when Id.equal(id, Exp.rep_id(e)) => [
             id,
           ]
         | Some(
             InfoExp({ user_term: { term: Dot(_, member), _ } as e, _ }),
           )
             when Id.equal(id, Exp.rep_id(e)) => [
             id,
             Label.rep_id(member),
           ]
         | _ => []
         }
       )
    |> Id.Set.of_list;
  let with_path = (asked, named) =>
    Id.Set.inter(asked, ancestors_closed(map, named));
  Id.Map.fold(map, ~init=[], ~f=(~key, ~data, acc) =>
    switch (data) {
    | InfoExp({ user_term, ana, ctx, elab_syn_ty, _ })
        when Id.equal(key, Exp.rep_id(user_term)) && !extended(ana) =>
      let whole = MatchedTyp.head(ctx, ana);
      let items =
        switch (user_term.term) {
        | Module(items) => Some(List.map(items, ~f=IdTagged.rep_id))
        | _ => None
        };
      switch (Typ.term_of(whole), Slicer.labels(whole), items) {
      | (Prod(_), [_, _, ..._] as names, Some(items)) =>
        let signature =
          List.map(names, ~f=name =>
            asking((key, Slicer.Ana), labelled_part(whole, name))
          );
        [
          {
            signed: key,
            items,
            names,
            named_by: Id.Set.empty,
            carried_by: Id.Set.empty,
            untyped:
              List.filter(names, ~f=name =>
                TypGap.is_gap(TypGap.known(entry_type(whole, name)))
              ),
            collapses:
              List.exists(signature, ~f=ids =>
                Id.Set.exists(
                  Id.Set.diff(ids, common(signature)),
                  ~f=in_signature,
                )
              ),
            signature,
          },
          ...acc,
        ];
      | (Prod(_), [name], Some(items)) =>
        let asked = asking((key, Slicer.Syn), labelled_part(whole, name));
        [
          {
            signed: key,
            items: [key, ...items],
            names: [],
            untyped: [],
            named_by: asking((key, Slicer.Ana), labelled_part(whole, name)),
            carried_by: Id.Set.empty,
            collapses: false,
            signature: [with_path(asked, Id.Set.filter(asked, ~f=binder))],
          },
          ...acc,
        ];
      | (Prod([_]), [name], None)
          when
            List.mem(
              Slicer.labels(MatchedTyp.head(ctx, elab_syn_ty)),
              name,
              ~equal=String.equal,
            ) =>
        let asked = asking((key, Slicer.Syn), labelled_part(whole, name));
        [
          {
            signed: key,
            items:
              labelled_values(asked)
              |> List.filter(~f=value =>
                   !Id.equal(value, key) && within(map, ~outer=key, value)
                 ),
            names: [],
            untyped: [],
            named_by: asking((key, Slicer.Ana), labelled_part(whole, name)),
            carried_by: carriers(asked),
            collapses: false,
            signature: [
              with_path(asked, Id.Set.filter(asked, ~f=names_entry)),
            ],
          },
          ...acc,
        ];
      | _ => acc
      };
    | _ => acc
    }
  );
};

let lone_names =
    (
      signings: list(signing),
      ~written: Id.Set.t,
      ~expected: Id.t => bool,
      kept: Id.Set.t,
    )
    : Id.Set.t =>
  List.filter(signings, ~f=s =>
    List.is_empty(s.names)
    && Id.Set.is_subset(Id.Set.inter(s.carried_by, written), ~of_=kept)
    && List.exists(s.items, ~f=Id.Set.mem(kept))
    && expected(s.signed)
  )
  |> List.concat_map(~f=s => s.signature)
  |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);

let signature_kept =
    (map: Statics.Map.t, lines: Id.Set.t, kept: Id.Set.t): bool =>
  Id.Set.exists(lines, ~f=id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoSig(_) as line) =>
      Id.Set.mem(kept, id)
      || Info.ancestors_of(line)
      |> List.find(~f=a => !Id.equal(a, id))
      |> Option.exists(~f=Id.Set.mem(kept))
    | _ => false
    }
  );

let lone_signature_names =
    (
      map: Statics.Map.t,
      signings: list(signing),
      ~asked: Id.t => bool,
      kept: Id.Set.t,
    )
    : Id.Set.t =>
  List.filter(signings, ~f=s =>
    asked(s.signed) && signature_kept(map, s.named_by, kept)
  )
  |> List.map(~f=s => s.named_by)
  |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);

let shell = (s: signing): Id.Set.t => common(s.signature);

let signs = (s: signing, kept: Id.Set.t): bool => {
  let shell = shell(s);
  List.exists(s.signature, ~f=ids =>
    !Id.Set.is_empty(Id.Set.inter(Id.Set.diff(ids, shell), kept))
  );
};

let named_entries =
    (
      map: Statics.Map.t,
      signings: list(signing),
      ~named: signing => list(string),
      kept: Id.Set.t,
    )
    : Id.Set.t =>
  List.filter(signings, ~f=s =>
    s.collapses
    && (
      signs(s, kept)
      || signature_kept(map, Id.Set.union_list(s.signature), kept)
    )
  )
  |> List.fold(
       ~init=Id.Set.empty,
       ~f=(acc, s) => {
         let named = named(s);
         List.zip_exn(s.names, s.signature)
         |> List.filter(~f=((name, _)) =>
              List.mem(named, name, ~equal=String.equal)
            )
         |> List.fold(~init=acc, ~f=(acc, (_, ids)) =>
              Id.Set.union(acc, ids)
            );
       },
     );

let arm_parent = (map: Statics.Map.t, info: Info.t): bool => {
  let is_parens = (host: Info.t) =>
    switch (host) {
    | InfoPat({ user_term, _ }) =>
      switch (Pat.term_of(user_term)) {
      | Parens(_) => true
      | _ => false
      }
    | _ => false
    };
  let host =
    Info.ancestors_of(info)
    |> List.filter(~f=a => !Id.equal(a, Info.id_of(info)))
    |> List.filter_map(~f=Id.Map.find(map))
    |> List.find(~f=host => !is_parens(host));
  switch (host) {
  | Some(InfoExp(_)) => true
  | _ => false
  };
};

let omitted_of = (map: Statics.Map.t, kept: Id.Set.t): Id.Set.t => {
  let further_tiles = (info: Info.t) =>
    switch (info) {
    | InfoExp({ user_term, _ }) => IdTagged.ids(user_term)
    | InfoPat({ user_term, _ }) => IdTagged.ids(user_term)
    | InfoTyp({ user_term, _ }) => IdTagged.ids(user_term)
    | _ => []
    };
  Id.Map.fold(
    map,
    ~init=Id.Set.empty,
    ~f=(~key, ~data, acc) => {
      let owner = Info.id_of(data);
      let node =
        !Id.equal(key, owner)
        && List.mem(further_tiles(data), key, ~equal=Id.equal)
          ? owner : key;
      Id.Set.mem(kept, node) ? acc : Id.Set.add(acc, key);
    },
  );
};

let module_sources =
    (map: Statics.Map.t, ~annotated: bool, ~expected: bool=true, ())
    : (Typ.t => bool) => {
  let sources = TypSource.nodes(map);
  let sources_of = ty =>
    sources(Typ.valid_ids(IdTagged.ids(ty)))
    |> List.filter_map(~f=id =>
         Id.Map.find(map, id) |> Option.map(~f=info => (id, info))
       );
  let signature = ((_, info: Info.t)) =>
    switch (info) {
    | InfoTyp({ user_term: { term: Sig(_), _ }, _ }) => true
    | _ => false
    };
  let signed = (ctx, ana) =>
    List.exists([ana, MatchedTyp.head(ctx, ana)], ~f=t =>
      List.exists(sources_of(TypGap.unparen(t)), ~f=signature)
    );
  ty =>
    List.exists(sources_of(ty), ~f=((id, info: Info.t) as source) =>
      switch (info) {
      | InfoExp({ user_term: { term: Module(_), _ }, ctx, ana, _ }) =>
        signed(ctx, ana)
        || (annotated || !annotated_module(map, id))
        && (expected || List.is_empty(labels(MatchedTyp.head(ctx, ana))))
      | _ => signature(source)
      }
    );
};

let rec naming_entries =
        (~is_module: Typ.t => bool, ty: Typ.t, q: Typ.t): Typ.t => {
  let whole = TypGap.unparen(ty);
  let asked = TypGap.unparen(q);
  switch (TypGap.entries(whole), TypGap.entries(asked)) {
  | _ when Slicer.is_gap(q) => q
  | ([_, ..._] as parts, [_, ..._] as entries)
      when List.length(parts) == List.length(entries) =>
    let named =
      List.exists(entries, ~f=TypGap.is_gap_entry) && is_module(whole);
    TypGap.rebuild_entries(
      asked,
      (i, sub) => {
        let part = List.nth_exn(parts, i);
        named && TypGap.is_gap_entry(sub)
          ? TypGap.without_value(part)
          : TypGap.with_value(
              sub,
              naming_entries(
                ~is_module,
                TupleEntry.value(part),
                TupleEntry.value(sub),
              ),
            );
      },
    );
  | _ =>
    let parts = TypGap.children(whole);
    List.is_empty(parts)
    || List.length(parts) != List.length(TypGap.children(asked))
      ? q
      : TypGap.rebuild(asked, (i, sub) =>
          naming_entries(~is_module, List.nth_exn(parts, i), sub)
        );
  };
};

let rec only_names = (~is_module: Typ.t => bool, ty: Typ.t, q: Typ.t): Typ.t => {
  let whole = TypGap.unparen(ty);
  let asked = TypGap.unparen(q);
  let shows = is_module(whole);
  switch (TypGap.entries(whole), TypGap.entries(asked)) {
  | _ when Slicer.is_gap(q) => TypGap.gap
  | ([_, ..._] as parts, [_, ..._] as entries)
      when List.length(parts) == List.length(entries) =>
    TypGap.rebuild_entries(
      whole,
      (i, part) => {
        let value =
          only_names(
            ~is_module,
            TupleEntry.value(part),
            TupleEntry.value(List.nth_exn(entries, i)),
          );
        shows || !Slicer.is_gap(value)
          ? TypGap.with_value(TypGap.without_value(part), value)
          : TypGap.gap_entry;
      },
    )
    |> TypGap.or_gap
  | _ =>
    let parts = TypGap.children(whole);
    let asked = TypGap.children(asked);
    List.is_empty(parts) || List.length(parts) != List.length(asked)
      ? TypGap.gap
      : TypGap.rebuild(whole, (i, part) =>
          only_names(~is_module, part, List.nth_exn(asked, i))
        )
        |> TypGap.or_gap;
  };
};

let untyped_items = (r: t): list((Id.t, Id.Set.t)) => {
  let found = ref([]);
  let _ =
    Exp.map_term(
      ~f_mod=
        (continue, m) => {
          let id = IdTagged.rep_id(m);
          switch (m.term) {
          | ModExp(e) when !Id.Map.mem(r.map, id) =>
            found := [(id, present_ids(e)), ...found^]
          | _ => ()
          };
          continue(m);
        },
      r.term,
    );
  found^;
};

type claim = {
  claims_slot: int,
  own_marks: Id.Set.t,
  expected_label: Id.Set.t,
  expected_by: Lazy.t(Id.Set.t),
  names_slot: bool,
};

type placement =
  | In_its_type
  | Checked_there;

type shifted = {
  tuple: Id.t,
  value: Id.t,
  at: int,
  slot: int,
  own_claim: option(claim),
  expected: list(TypGap.entry),
  expected_labels: list(Id.Set.t),
  slot_types: list(Id.Set.t),
  written: list(Slicer.written_entry),
  claims: list(option(claim)),
};

let shifted_entries =
    (map: Statics.Map.t, ~asking: (node, Typ.t) => Id.Set.t): list(shifted) => {
  let is_label = id =>
    switch (Id.Map.find(map, id)) {
    | Some(InfoLabel(_)) => true
    | _ => false
    };
  let of_tuple =
      (
        ~expecting: Typ.t => (node, Typ.t),
        me,
        ctx,
        ana,
        written: list(Slicer.written_entry),
      ) => {
    let asking_part = part => {
      let (node, q) = expecting(part);
      asking(node, q);
    };
    let whole = Slicer.shaped(ctx, ana);
    let expected = TypGap.entries(whole);
    let label_at = slot =>
      switch (List.nth(expected, slot)) {
      | None => []
      | Some(entry) =>
        let marks = Slicer.label_marks(entry);
        switch (
          List.filter(marks, ~f=Id.Map.mem(map)),
          TypGap.entry_name(entry),
        ) {
        | ([], Some(name)) =>
          asking_part(labelled_part(whole, name))
          |> Id.Set.filter(~f=is_label)
          |> Id.Set.to_list
        | (found, _) => found
        };
      };
    let order = Slicer.slots(ctx, ana, written);
    let slot_of = at =>
      List.findi(order, ~f=(_, k) => k == at)
      |> Option.value_map(~default=at, ~f=fst);
    let placed = List.mapi(written, ~f=(at, entry) => (slot_of(at), entry));
    let slot_types =
      List.mapi(placed, ~f=(slot, _) =>
        List.nth(expected, slot)
        |> Option.value_map(~default=Id.Set.empty, ~f=e =>
             type_nodes(map, TupleEntry.value(e))
           )
      );
    let expected_labels =
      List.mapi(expected, ~f=(slot, _) => Id.Set.of_list(label_at(slot)));
    let claims =
      List.map(placed, ~f=((slot, entry)) =>
        Option.some_if(
          Option.is_some(TupleEntry.known_label_name(entry))
          || TupleEntry.is_explicit_nonlabel(entry),
          {
            claims_slot: slot,
            own_marks: Id.Set.of_list(Slicer.label_marks(entry)),
            expected_label:
              TupleEntry.is_explicit_nonlabel(entry)
                ? List.fold(
                    expected_labels,
                    ~init=Id.Set.empty,
                    ~f=Id.Set.union,
                  )
                : List.nth(expected_labels, slot)
                  |> Option.value(~default=Id.Set.empty),
            expected_by:
              lazy(
                List.nth(expected, slot)
                |> Option.bind(~f=TypGap.entry_name)
                |> Option.value_map(~default=Id.Set.empty, ~f=name =>
                     asking_part(labelled_part(whole, name))
                   )
              ),
            names_slot: !TupleEntry.is_explicit_nonlabel(entry),
          },
        )
      );
    List.existsi(placed, ~f=(at, (slot, _)) => at != slot)
      ? List.mapi(placed, ~f=(at, (slot, entry)) =>
          {
            tuple: me,
            value: TupleEntry.value(entry),
            at,
            slot,
            own_claim: List.nth_exn(claims, at),
            expected,
            expected_labels,
            slot_types,
            written,
            claims,
          }
        )
      : [];
  };
  Id.Map.to_alist(map)
  |> List.filter(~f=((id, info)) => Id.equal(id, Info.id_of(info)))
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoExp({ user_term: { term: Tuple(es), _ }, ana, ctx, _ }) =>
         of_tuple(
           ~expecting=part => ((id, Slicer.Ana), part),
           id,
           ctx,
           ana,
           List.map(es, ~f=Slicer.exp_entry),
         )
       | InfoExp({ user_term: { term: DeferredAp(fn, args), _ }, ctx, _ }) =>
         let fn = Exp.rep_id(fn);
         switch (Id.Map.find(map, fn)) {
         | Some(InfoExp({ elab_syn_ty, _ })) =>
           of_tuple(
             ~expecting=
               part =>
                 ((fn, Slicer.Syn), Arrow(part, TypGap.gap) |> Typ.temp),
             id,
             ctx,
             fst(MatchedTyp.arrow_tolerant(ctx, elab_syn_ty)),
             List.map(args, ~f=Slicer.exp_entry),
           )
         | _ => []
         };
       | InfoPat({ user_term: { term: Tuple(ps), _ }, ana, ctx, _ }) =>
         of_tuple(
           ~expecting=part => ((id, Slicer.Ana), part),
           id,
           ctx,
           ana,
           List.map(ps, ~f=Slicer.pat_entry),
         )
       | _ => []
       }
     );
};

let claim_ids = (placement: placement, claim: claim): Id.Set.t =>
  switch (placement) {
  | In_its_type => claim.own_marks
  | Checked_there => Id.Set.union(claim.own_marks, claim.expected_label)
  };

let applies = (placement: placement, claim: claim): bool =>
  claim.names_slot
  || (
    switch (placement) {
    | In_its_type => false
    | Checked_there => true
    }
  );

let lands_where_checked = (s: shifted, kept: Id.Set.t): int => {
  let part = (entry, ~label) =>
    label ? entry : Grammar.Unlabeled(TupleEntry.value(entry));
  let places =
    List.map3_exn(
      s.expected,
      s.expected_labels,
      s.slot_types,
      ~f=(entry, label, types) => {
        let label =
          Slicer.labelled(entry) && Id.Set.is_subset(label, ~of_=kept);
        label || !Id.Set.is_empty(Id.Set.inter(types, kept))
          ? part(entry, ~label) : TypGap.gap_entry;
      },
    );
  let entries =
    List.mapi(s.written, ~f=(at, entry) =>
      part(
        entry,
        ~label=List.for_all(Slicer.label_marks(entry), ~f=Id.Set.mem(kept)),
      )
      |> TupleEntry.map(_ => at)
    );
  TupleEntry.arrange(
    ~place=Typ.label_claim,
    ~entry=TupleEntry.term_claim,
    places,
    entries,
  )
  |> List.findi(~f=(_, entry) => TupleEntry.value(entry) == s.at)
  |> Option.value_map(~default=s.slot, ~f=fst);
};

let lands_in_its_type = (s: shifted, kept: Id.Set.t): int => {
  let placement = In_its_type;
  let holds = claim =>
    applies(placement, claim)
    && Id.Set.is_subset(claim_ids(placement, claim), ~of_=kept);
  let claimed =
    List.map(
      s.claims,
      ~f=
        Option.bind(~f=claim =>
          holds(claim) ? Some(claim.claims_slot) : None
        ),
    );
  switch (List.nth_exn(claimed, s.at)) {
  | Some(slot) => slot
  | None
      when
        Option.exists(s.own_claim, ~f=applies(placement)) && s.at != s.slot =>
    s.at
  | None =>
    let taken = List.filter_opt(claimed);
    let before = List.count(List.take(claimed, s.at), ~f=Option.is_none);
    List.range(0, List.length(s.slot_types))
    |> List.filter(~f=slot => !List.mem(taken, slot, ~equal=Int.equal))
    |> List.nth(_, before)
    |> Option.value(~default=s.slot);
  };
};

let landing = (placement: placement): ((shifted, Id.Set.t) => int) =>
  switch (placement) {
  | In_its_type => lands_in_its_type
  | Checked_there => lands_where_checked
  };

let rec placing_labels =
        (
          entries: list(shifted),
          ~asks_slot: (~named: bool, Id.t, int) => bool,
          ~expects: Id.t => bool,
          kept: Id.Set.t,
        )
        : Id.Set.t => {
  let types = (s, slot) =>
    List.nth(s.slot_types, slot) |> Option.value(~default=Id.Set.empty);
  let asks_its_slot = s =>
    asks_slot(
      ~named=Option.exists(s.own_claim, ~f=claim => claim.names_slot),
      s.tuple,
      s.slot,
    );
  let shows_expected = (s, kept) =>
    List.exists(s.expected_labels @ s.slot_types, ~f=ids =>
      !Id.Set.is_empty(Id.Set.inter(ids, kept))
    );
  let matters = (placement, s, lands, kept) =>
    switch (placement) {
    | In_its_type => asks_its_slot(s)
    | Checked_there =>
      expects(s.value)
      || asks_its_slot(s)
      && shows_expected(s, kept)
      || Id.Set.mem(kept, s.value)
      && Id.Set.exists(
           Id.Set.diff(types(s, lands), types(s, s.slot)),
           ~f=Id.Set.mem(kept),
         )
    };
  let next_label = (placement, s, lands, kept) => {
    let missing = ids => !Id.Set.is_subset(ids, ~of_=kept);
    let own =
      Option.filter(s.own_claim, ~f=applies(placement))
      |> Option.map(~f=claim_ids(placement));
    switch (own) {
    | Some(ids) when missing(ids) => Some(ids)
    | Some(_)
    | None =>
      let rightwards = lands < s.slot;
      let nearest_the_end = (a: claim, b: claim) =>
        rightwards
          ? Int.compare(a.claims_slot, b.claims_slot)
          : Int.compare(b.claims_slot, a.claims_slot);
      List.filter_mapi(s.claims, ~f=(at, claim) =>
        Option.filter(claim, ~f=claim =>
          applies(placement, claim)
          && (
            rightwards
              ? at > s.at && claim.claims_slot < s.slot
              : at < s.at && claim.claims_slot > s.slot
          )
        )
      )
      |> List.sort(~compare=nearest_the_end)
      |> List.map(~f=claim_ids(placement))
      |> List.find(~f=missing);
    };
  };
  let rec place = (placement, s, kept) => {
    let lands = landing(placement, s, kept);
    switch (
      lands != s.slot && matters(placement, s, lands, kept)
        ? next_label(placement, s, lands, kept) : None
    ) {
    | Some(label) =>
      Id.Set.union(label, place(placement, s, Id.Set.union(kept, label)))
    | None => Id.Set.empty
    };
  };
  let place_whatever_is_named = (placement, s) => {
    let labels =
      List.filter_opt(s.claims)
      |> List.map(~f=claim_ids(placement))
      |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);
    let first = place(placement, s, Id.Set.diff(kept, labels));
    Id.Set.union(first, place(placement, s, Id.Set.union(kept, first)));
  };
  let added =
    List.filter(entries, ~f=s =>
      Option.is_some(s.own_claim)
      || Id.Set.mem(kept, s.value)
      || expects(s.value)
    )
    |> List.concat_map(~f=s =>
         List.map([In_its_type, Checked_there], ~f=placement =>
           place_whatever_is_named(placement, s)
         )
       )
    |> List.fold(~init=Id.Set.empty, ~f=Id.Set.union);
  Id.Set.is_subset(added, ~of_=kept)
    ? added
    : Id.Set.union(
        added,
        placing_labels(
          entries,
          ~asks_slot,
          ~expects,
          Id.Set.union(kept, added),
        ),
      );
};

let labels_settling_order =
    (
      map: Statics.Map.t,
      entries: list(shifted),
      ~meets: list(list(Id.t)),
      kept: Id.Set.t,
    )
    : Id.Set.t => {
  let shifted_in = tuple =>
    List.filter(entries, ~f=s => Id.equal(s.tuple, tuple));
  let shows = marks =>
    List.for_all(marks, ~f=id =>
      !Id.Map.mem(map, id) || Id.Set.mem(kept, id)
    );
  let placed = (name, entry, ~known, place) =>
    switch (Option.filter(name, ~f=_ => shows(Slicer.label_marks(entry)))) {
    | Some(name) => Some((Some(name), place))
    | None => Option.some_if(known, (None, place))
    };
  let known_and_kept = e => {
    let id = Exp.rep_id(e);
    Id.Set.mem(kept, id)
    && (
      switch (Id.Map.find(map, id)) {
      | Some(InfoExp({ elab_syn_ty, _ })) => !Typ.is_unknown(elab_syn_ty)
      | _ => false
      }
    );
  };
  let rec of_type = (ctx, path, ty) =>
    switch (path) {
    | [] =>
      TypGap.entries(Slicer.shaped(ctx, ty))
      |> List.filter_mapi(~f=(slot, entry) =>
           placed(
             TypGap.entry_name(entry),
             entry,
             ~known=!Typ.is_unknown(TupleEntry.value(entry)),
             `At(slot),
           )
         )
    | [i, ...rest] =>
      let whole = Slicer.shaped(ctx, ty);
      let parts =
        switch (TypGap.entries(whole)) {
        | [] => TypGap.children(whole)
        | entries => List.map(entries, ~f=TupleEntry.value)
        };
      List.nth(parts, i)
      |> Option.value_map(~default=[], ~f=of_type(ctx, rest));
    };
  let parts_of = (e: Exp.t) =>
    switch (Exp.term_of(e)) {
    | Tuple(es) =>
      let moved = shifted_in(Exp.rep_id(e));
      List.mapi(
        es,
        ~f=(at, entry) => {
          let slot =
            List.nth(moved, at)
            |> Option.value_map(~default=at, ~f=s => s.slot);
          (slot, TupleEntry.value(entry));
        },
      );
    | ListLit((es, _)) => List.map(es, ~f=e => (0, e))
    | Fun(_, body, _, _) => [(1, body)]
    | TypFun(_, body, _) => [(0, body)]
    | _ => []
    };
  let leaves = e =>
    LabeledTupleStaticsHelpers.value_leaves(e)
    |> List.filter(~f=leaf => Id.Set.mem(kept, Exp.rep_id(leaf)));
  let rec moved_paths = (e: Exp.t): list(list(int)) =>
    List.concat_map(leaves(e), ~f=leaf =>
      (List.is_empty(shifted_in(Exp.rep_id(leaf))) ? [] : [[]])
      @ List.concat_map(parts_of(leaf), ~f=((i, part)) =>
          List.map(moved_paths(part), ~f=path => [i, ...path])
        )
    );
  let rec names_at_path = (path, e: Exp.t) =>
    List.concat_map(leaves(e), ~f=leaf =>
      switch (path, Exp.term_of(leaf), parts_of(leaf)) {
      | ([], Tuple(es), _) =>
        let moved = shifted_in(Exp.rep_id(leaf));
        List.filter_mapi(es, ~f=(at, entry) =>
          placed(
            TupleEntry.known_label_name(entry),
            entry,
            ~known=known_and_kept(TupleEntry.value(entry)),
            List.nth(moved, at)
            |> Option.value_map(~default=`At(at), ~f=s => `Of(s)),
          )
        );
      | ([i, ...rest], _, [_, ..._] as parts) =>
        List.filter(parts, ~f=((j, _)) => j == i)
        |> List.concat_map(~f=((_, part)) => names_at_path(rest, part))
      | _ =>
        switch (Id.Map.find(map, Exp.rep_id(leaf))) {
        | Some(InfoExp({ elab_syn_ty, ctx, _ })) =>
          of_type(ctx, path, elab_syn_ty)
        | _ => []
        }
      }
    );
  let term_of = arm =>
    switch (Id.Map.find(map, arm)) {
    | Some(InfoExp({ user_term, _ })) => Some(user_term)
    | _ => None
    };
  let expected_labels =
    List.concat_map(entries, ~f=s => s.expected_labels) |> Id.Set.union_list;
  let expected_types =
    List.concat_map(entries, ~f=s => s.slot_types) |> Id.Set.union_list;
  let unexpected =
    Id.Set.diff(kept, Id.Set.union(expected_labels, expected_types));
  let settle = (added, placed) => {
    let now = added =>
      Id.Set.union(Id.Set.diff(kept, expected_labels), added);
    let slot_in = (shown, place) =>
      switch (place) {
      | `At(slot) => slot
      | `Of(s) => lands_where_checked(s, shown)
      };
    let (by_name, unnamed) =
      List.fold(
        placed,
        ~init=(String.Map.empty, []),
        ~f=((by_name, unnamed), (name, place)) =>
        switch (name) {
        | Some(name) => (
            Map.add_multi(by_name, ~key=name, ~data=place),
            unnamed,
          )
        | None => (by_name, [place, ...unnamed])
        }
      );
    let disagree = (shown, name, places) => {
      let others = Map.remove(by_name, name) |> Map.data |> List.concat;
      let slots =
        List.map(places, ~f=slot_in(shown))
        |> List.dedup_and_sort(~compare=Int.compare);
      List.length(slots) > 1
      || List.exists(unnamed @ others, ~f=place =>
           List.mem(slots, slot_in(shown, place), ~equal=Int.equal)
         );
    };
    let evidence = (shown, name, places) =>
      disagree(shown, name, places)
        ? List.map(places, ~f=place =>
            switch (place) {
            | `Of({ own_claim: Some(claim), slot, _ } as s)
                when lands_where_checked(s, shown) != slot =>
              Id.Set.union(
                claim.expected_label,
                Lazy.force(claim.expected_by),
              )
            | _ => Id.Set.empty
            }
          )
          |> Id.Set.union_list
        : Id.Set.empty;
    let shown_slots =
      List.concat_map(placed, ~f=((_, place)) =>
        switch (place) {
        | `Of(s) =>
          List.map2_exn(s.expected_labels, s.slot_types, ~f=Id.Set.union)
          |> List.map(~f=Id.Set.inter(kept))
        | `At(_) => []
        }
      )
      |> List.filter(~f=slot => !Id.Set.is_empty(slot))
      |> List.dedup_and_sort(~compare=Id.Set.compare);
    let given = shown =>
      Map.to_alist(by_name)
      |> List.map(~f=((name, places)) => evidence(shown, name, places))
      |> Id.Set.union_list;
    let each_alone =
      [unexpected, ...List.map(shown_slots, ~f=Id.Set.union(unexpected))]
      |> List.map(~f=given)
      |> Id.Set.union_list;
    let settled = (shown, added) =>
      Map.fold(
        by_name, ~init=added, ~f=(~key as name, ~data as places, added) =>
        Id.Set.union(added, evidence(shown(added), name, places))
      );
    Id.Set.union(added, each_alone)
    |> settled(now)
    |> settled(Id.Set.union(kept));
  };
  List.fold(
    meets,
    ~init=Id.Set.empty,
    ~f=(added, arms) => {
      let arms = List.filter_map(arms, ~f=term_of);
      List.concat_map(arms, ~f=moved_paths)
      |> List.dedup_and_sort(~compare=List.compare(Int.compare))
      |> List.fold(~init=added, ~f=(added, path) =>
           settle(added, List.concat_map(arms, ~f=names_at_path(path)))
         );
    },
  );
};

type checked_label = {
  checked: Id.t,
  label: Id.Set.t,
  other_type: Id.Set.t,
  other_label: Id.Set.t,
};

let checked_labels = (map: Statics.Map.t): list(checked_label) => {
  let rec own_type = (p: Pat.t): Id.Set.t =>
    switch (Pat.term_of(p)) {
    | Parens(p)
    | Projector(_, p) => own_type(p)
    | Asc(_, ty) => type_nodes(map, ty)
    | Var(_)
    | Wild
    | EmptyHole
    | Invalid(_)
    | MultiHole(_) => Id.Set.empty
    | _ => Id.Set.singleton(Pat.rep_id(p))
    };
  let place = (entries, ~name, at, entry) =>
    switch (name(entry)) {
    | Some(label) =>
      List.findi(entries, ~f=(_, e) =>
        Option.exists(TypGap.entry_name(e), ~f=String.equal(label))
      )
      |> Option.map(~f=snd)
    | None => List.nth(entries, at)
    };
  let rec against_type = (ctx, leaf, p, ty) =>
    switch (
      Pat.term_of(Pat.strip_wrappers(p)),
      TypGap.entries(Slicer.shaped(ctx, ty)),
    ) {
    | (Tuple(ps), entries) when List.length(ps) == List.length(entries) =>
      List.concat_mapi(
        ps,
        ~f=(at, entry) => {
          let value = TupleEntry.value(entry);
          let marks = Slicer.label_marks(entry);
          place(entries, ~name=TupleEntry.known_label_name, at, entry)
          |> Option.value_map(
               ~default=[],
               ~f=expected => {
                 let ty = TupleEntry.value(expected);
                 let shown =
                   Id.Set.filter(type_nodes(map, ty), ~f=Id.Map.mem(map));
                 let expected_marks =
                   List.filter(
                     Slicer.label_marks(expected),
                     ~f=Id.Map.mem(map),
                   );
                 (
                   List.is_empty(marks) || !Slicer.labelled(expected)
                     ? []
                     : {
                       let marks = Id.Set.of_list(marks);
                       let expected_marks = Id.Set.of_list(expected_marks);
                       [
                         {
                           checked: leaf,
                           label: expected_marks,
                           other_type: own_type(value),
                           other_label: marks,
                         },
                         {
                           checked: leaf,
                           label: marks,
                           other_type: shown,
                           other_label: expected_marks,
                         },
                       ];
                     }
                 )
                 @ against_type(ctx, leaf, value, ty);
               },
             );
        },
      )
    | _ => []
    };
  let rec against = (p, def) =>
    LabeledTupleStaticsHelpers.value_leaves(def)
    |> List.concat_map(~f=leaf =>
         switch (Pat.term_of(Pat.strip_wrappers(p)), Exp.term_of(leaf)) {
         | (Tuple(ps), Tuple(es)) when List.length(ps) == List.length(es) =>
           List.map2_exn(ps, es, ~f=(p, e) =>
             against(TupleEntry.value(p), TupleEntry.value(e))
           )
           |> List.concat
         | _ =>
           let id = Exp.rep_id(leaf);
           switch (Id.Map.find(map, id)) {
           | Some(InfoExp({ ctx, elab_syn_ty, _ })) =>
             against_type(ctx, id, p, elab_syn_ty)
           | _ => []
           };
         }
       );
  let rec elements = (p: Pat.t) =>
    switch (Pat.term_of(Pat.strip_wrappers(p))) {
    | ListLit(items) => items
    | Cons(hd, tl) => [hd, ...elements(tl)]
    | _ => []
    };
  let pattern_nodes = (p: Pat.t) =>
    Id.Set.of_list([Pat.rep_id(p), Pat.rep_id(Pat.strip_wrappers(p))]);
  let rec beside = (ctx, p, other) =>
    switch (
      Pat.term_of(Pat.strip_wrappers(p)),
      Pat.term_of(Pat.strip_wrappers(other)),
    ) {
    | (Tuple(ps), Tuple(others))
        when List.length(ps) == List.length(others) =>
      List.concat_mapi(
        ps,
        ~f=(at, entry) => {
          let name = TupleEntry.known_label_name(entry);
          let facing =
            switch (name) {
            | Some(_) =>
              List.find(others, ~f=e =>
                Option.equal(
                  String.equal,
                  TupleEntry.known_label_name(e),
                  name,
                )
              )
            | None => List.nth(others, at)
            };
          Option.value_map(
            facing,
            ~default=[],
            ~f=facing => {
              let (value, facing_value) = (
                TupleEntry.value(entry),
                TupleEntry.value(facing),
              );
              (
                Option.is_some(name)
                  ? [
                    {
                      checked: Pat.rep_id(Pat.strip_wrappers(p)),
                      label: Id.Set.of_list(Slicer.label_marks(entry)),
                      other_type: pattern_nodes(facing_value),
                      other_label:
                        Id.Set.of_list(Slicer.label_marks(facing)),
                    },
                  ]
                  : []
              )
              @ beside(ctx, value, facing_value);
            },
          );
        },
      )
    | (Asc(_, ty), Tuple(_)) =>
      against_type(ctx, Pat.rep_id(Pat.strip_wrappers(p)), other, ty)
    | (ListLit(_) | Cons(_), ListLit(_) | Cons(_)) =>
      List.cartesian_product(elements(p), elements(other))
      |> List.concat_map(~f=((p, other)) => beside(ctx, p, other))
    | _ => []
    };
  let among = (ctx, items) =>
    List.concat_mapi(items, ~f=(i, p) =>
      List.concat_mapi(items, ~f=(j, other) =>
        i == j ? [] : beside(ctx, p, other)
      )
    );
  Id.Map.to_alist(map)
  |> List.concat_map(~f=((id, info: Info.t)) =>
       switch (info) {
       | InfoPat({
           user_term: { term: ListLit(_) | Cons(_), _ } as p,
           ctx,
           _,
         })
           when Id.equal(id, Pat.rep_id(p)) =>
         among(ctx, elements(p))
       | InfoExp({ user_term: { term: Let(p, def, _), _ } as e, _ })
           when Id.equal(id, Exp.rep_id(e)) =>
         against(p, def)
       | _ => []
       }
     );
};

let labels_agreeing =
    (checked: list(checked_label), kept: Id.Set.t): Id.Set.t =>
  List.filter(checked, ~f=({ checked, label, other_type, _ }) =>
    Id.Set.mem(kept, checked)
    && Id.Set.is_subset(label, ~of_=kept)
    && !Id.Set.is_empty(Id.Set.inter(other_type, kept))
  )
  |> List.map(~f=c => c.other_label)
  |> Id.Set.union_list;

let idle_items = (items: list((Id.t, Id.Set.t)), kept: Id.Set.t): Id.Set.t =>
  List.filter(items, ~f=((_, within)) =>
    Id.Set.is_empty(Id.Set.inter(within, kept))
  )
  |> List.map(~f=fst)
  |> Id.Set.of_list;

let is_label = (info: Info.t): bool =>
  switch (info) {
  | InfoLabel(_) => true
  | _ => false
  };

let with_holders = (map: Statics.Map.t, asked: Id.Set.t): Id.Set.t => {
  let stands_alone = info =>
    switch (info) {
    | Info.InfoExp(_) => true
    | _ => false
    };
  let rec hold = (ancestors, acc) =>
    switch (ancestors) {
    | [] => acc
    | [a, ...rest] =>
      let acc = Id.Set.add(acc, a);
      switch (Id.Map.find(map, a)) {
      | Some(info) when stands_alone(info) && Id.equal(Info.id_of(info), a) => acc
      | _ => hold(rest, acc)
      };
    };
  Id.Set.fold(
    asked,
    ~init=asked,
    ~f=
      Fn.flip((id, acc) =>
        switch (Id.Map.find(map, id)) {
        | Some(info) when !Id.equal(Info.id_of(info), id) =>
          hold([Info.id_of(info)], acc)
        | Some(info) when !stands_alone(info) =>
          hold(
            List.filter(hosts_of(map, info), ~f=a => !Id.equal(a, id)),
            acc,
          )
        | _ => acc
        }
      ),
  );
};

let written_labels = ({ map, term, _ }: t): list((Id.t, Id.t)) => {
  let written = present_ids(term);
  Id.Map.to_alist(map)
  |> List.filter(~f=((id, info)) => Id.equal(id, Info.id_of(info)))
  |> List.concat_map(~f=((_, info: Info.t)) =>
       switch (info) {
       | InfoExp(_)
       | InfoPat(_) => labelled_entries(info)
       | _ => []
       }
     )
  |> List.concat_map(~f=entry =>
       List.map(entry.marks, ~f=mark => (List.hd_exn(entry.marks), mark))
     )
  |> List.filter(~f=((_, mark)) => Id.Set.mem(written, mark));
};

let lone_entry = (map: Statics.Map.t, id: Id.t): bool =>
  switch (Id.Map.find(map, id)) {
  | Some(InfoExp({ user_term: { term: Tuple([_]), _ }, _ }))
  | Some(InfoPat({ user_term: { term: Tuple([_]), _ }, _ })) => true
  | _ => false
  };

let label_holders = (map: Statics.Map.t, id: Id.t): list(Id.t) =>
  switch (marked_entry(map, id)) {
  | Some({ tuple, marks, _ }) => marks @ [tuple]
  | None => []
  };

let recursion_heads = (map: Statics.Map.t, id: Id.t): list(Id.t) => {
  let hosts = id =>
    Id.Map.find(map, id)
    |> Option.value_map(~default=[], ~f=info => hosts_of(map, info));
  switch (binder_used(map, id)) {
  | None => []
  | Some(binder) =>
    let of_use = hosts(id);
    let of_binder = hosts(binder);
    List.concat_map(of_use, ~f=a =>
      switch (Id.Map.find(map, a)) {
      | Some(InfoExp({ user_term: { term: Let(_, def, _), _ }, _ }))
          when
            List.mem(of_binder, a, ~equal=Id.equal)
            && List.mem(of_use, Exp.rep_id(def), ~equal=Id.equal) => [
          Exp.rep_id(def),
          Exp.rep_id(Exp.strip_wrappers(def)),
        ]
      | _ => []
      }
    );
  };
};

let joint_recursions = (map: Statics.Map.t): Id.Map.t(list(Id.t)) => {
  let rec functions = (p: Pat.t, def: Exp.t): list(Id.t) =>
    switch (Pat.term_of(p), Exp.term_of(def)) {
    | (Parens(p) | Projector(_, p) | Asc(p, _), _) => functions(p, def)
    | (_, Parens(def') | Projector(_, def')) =>
      switch (functions(p, def')) {
      | [] => []
      | ids => [Exp.rep_id(def), ...ids]
      }
    | (Tuple(ps), Tuple(defs)) when List.length(ps) == List.length(defs) => [
        Pat.rep_id(p),
        Exp.rep_id(def),
        ...List.concat_map(ps, ~f=e =>
             Option.to_list(named_binder(TupleEntry.value(e)))
           )
           @ List.concat_map(
               defs,
               ~f=e => {
                 let def = TupleEntry.value(e);
                 [Exp.rep_id(def), Exp.rep_id(Exp.strip_wrappers(def))];
               },
             ),
      ]
    | _ => []
    };
  Id.Map.filter_mapi(map, ~f=(~key as id, ~data) =>
    switch (data) {
    | InfoExp({ user_term: { term: Var(_), _ } as e, _ } as info)
        when Id.equal(id, Exp.rep_id(e)) =>
      let hosts = hosts_of(map, InfoExp(info));
      let is_bound_by = p =>
        binder_used(map, id)
        |> Option.exists(~f=List.mem(bound_ids(p), _, ~equal=Id.equal));
      List.find_map(hosts, ~f=a =>
        switch (Id.Map.find(map, a)) {
        | Some(InfoExp({ user_term: { term: Let(p, def, _), _ }, _ }))
            when
              is_bound_by(p)
              && List.mem(hosts, Exp.rep_id(def), ~equal=Id.equal) =>
          Some(functions(p, def))
        | _ => None
        }
      )
      |> Option.filter(~f=ids => !List.is_empty(ids));
    | _ => None
    }
  );
};

let with_joint_recursions =
    (recursions: Id.Map.t(list(Id.t)), kept: Id.Set.t): Id.Set.t =>
  Id.Map.is_empty(recursions)
    ? kept
    : Id.Set.fold(kept, ~init=kept, ~f=(acc, id) =>
        Id.Map.find(recursions, id)
        |> Option.value(~default=[])
        |> List.fold(~init=acc, ~f=Id.Set.add)
      );

let structural =
    (map: Statics.Map.t, ~kept: Id.Set.t, ~asked: Id.Set.t, present: Id.Set.t)
    : Id.Set.t => {
  let asked = with_holders(map, asked);
  Id.Set.filter(present, ~f=id =>
    Id.Set.mem(kept, id) && !Id.Set.mem(asked, id)
  );
};

let reconstruct = (r: t, kept: Id.Set.t): Exp.t =>
  SliceReconstruct.reconstruct(omitted_of(r.map, kept), r.term);

let requantified_fixes =
    (map: Statics.Map.t, kept: Id.Set.t): list((Id.t, Typ.t)) => {
  let rec written = (p: Pat.t) =>
    switch (Pat.term_of(p)) {
    | Parens(p)
    | Projector(_, p) => written(p)
    | Asc(_, t) => Some(t)
    | _ => None
    };
  Id.Set.to_list(kept)
  |> List.filter_map(~f=id =>
       switch (Id.Map.find(map, id)) {
       | Some(InfoExp({ user_term: { term: FixF(p, _, _), _ }, ana, _ })) =>
         written(p)
         |> Option.filter(~f=t => Slicer.both_quantify(t, ana))
         |> Option.map(~f=t =>
              (
                id,
                TypGap.known(
                  SliceReconstruct.reconstruct_typ(omitted_of(map, kept), t),
                ),
              )
            )
       | _ => None
       }
     );
};
