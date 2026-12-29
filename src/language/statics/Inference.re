open Util;

/* A partial application must keep the constructor's own cast until
   its remaining arguments arrive (ascribe_constructor). */
type application =
  | Unapplied
  | TypeArgument(Typ.t)
  | Direct(Typ.t)
  | Deferred(Typ.t);

/* What is known of the unknowns of a definition, and the uses that have been
   refused, by the id of the expression. */
type known = {
  /* An absent argument is still open. A defaulted one is known at `?`. */
  types: Id.Map.t(Typ.t),
  joined: Id.Map.t(option(Typ.t)),
  refused: Id.Map.t(list((Id.t, Mark.missing))),
};
let nothing_known = {
  joined: Id.Map.empty,
  types: Id.Map.empty,
  refused: Id.Map.empty,
};

/* A use whose arguments are not all known. */
type use = {
  site: Id.t,
  ctx: Ctx.t,
  unknowns: list(Id.t),
};

type t = {
  root: Id.t,
  around: option(t),
  known,
  /* Nothing is looked for any more. */
  is_last: bool,
  mutable joined: Id.Map.t(option(Typ.t)),
  /* A failed meet synthesizes [?]. When combined with another
     segment, it is still a disagreement, unlike [] or a written [?]. */
  mutable disagreed: Id.Map.t(list(Typ.source)),
  mutable uses: list(use), /* the latest first */
  mutable facts: list(Solver.fact), /* the latest first */
  /* The definitions that were solved, by their ids, each with what its solution
     depends on: the type expected of it, and those of the variables and modules
     it uses. All that are in one definition share it, however deep they are. Else
     each would be solved again at each walk over each of those around it. */
  solved: ref(Id.Map.t(list(solution))),
  /* The last walk that counted over each, for one that is given the same. */
  walked: ref(Id.Map.t(walked)),
}
and solution = {
  depends_on: list(Typ.t),
  known,
}
and walked = {
  given,
  result: (Info.exp, Exp.t, StaticsBase.Map.t),
  found_facts: list(Solver.fact),
}
and given = {
  term: Exp.t,
  ctx: Ctx.t,
  ana: Typ.t,
  only_type: bool,
  is_in_filter: bool,
  ap_head: application,
  ana_written: bool,
  settling: ModuleHelpers.settling,
  ancestors: Info.ancestors,
  scope: ImplicitQuantification.scope,
};

/* What the binding quantifies the term over follows from these, as it is always
   the same binding. The next walk over an enclosing function rebuilds
   the local context. Reuse its nested definitions when all bindings
   are identical, or each enclosing walk repeats every inner probe. */
let is_same = (given1: given, given2: given): bool =>
  phys_equal(given1.term, given2.term)
  && Ctx.same(given1.ctx, given2.ctx)
  && Bool.equal(given1.only_type, given2.only_type)
  && Bool.equal(given1.is_in_filter, given2.is_in_filter)
  && Poly.equal(given1.ap_head, given2.ap_head)
  && Bool.equal(given1.ana_written, given2.ana_written)
  && ModuleHelpers.is_same_settling(given1.settling, given2.settling)
  && List.equal(Id.equal, given1.ancestors, given2.ancestors)
  && ImplicitQuantification.is_same_scope(given1.scope, given2.scope)
  && Typ.equal_with_annotations(given1.ana, given2.ana);

type place =
  | Within(t)
  | Alone(option(t));

type instance =
  | At(list(list(Typ.t)))
  | NotFound(Mark.type_arguments);

/* Around a `let` that is a definition itself, nothing is looked for in it but
   what its own definition and scope look for. */
let around = (t: t, e: Exp.t): option(t) =>
  Id.equal(t.root, Exp.rep_id(e)) ? t.around : Some(t);
let definition = (t, e) => Alone(around(t, e));
let scope = (t, e) =>
  Id.equal(t.root, Exp.rep_id(e)) ? Alone(t.around) : Within(t);

/* Reset the contributions of a check that will be repeated with
   another expectation. The lists are persistent. Keep the answers
   and both caches shared across the checks. */
let checkpoint = place =>
  switch (place) {
  | Alone(None) => (() => ())
  | Within(t)
  | Alone(Some(t)) =>
    let { uses, facts, joined, disagreed, _ } = t;
    (
      () => {
        t.uses = uses;
        t.facts = facts;
        t.joined = joined;
        t.disagreed = disagreed;
      }
    );
  };

let rec is_looking = (t: t): bool =>
  !List.is_empty(t.uses) || Option.exists(t.around, ~f=is_looking);

/* A literal cannot decide the field order of another literal. */
let source = (e: Exp.t): Solver.source =>
  switch (e.term) {
  | Tuple(_) => Literal
  | ListLit(_)
  | Cons(_)
  | ListConcat(_)
  | If(_)
  | Match(_) => Together
  | Parens(_)
  | Projector(_)
  | Let(_)
  | Theorem(_)
  | TyAlias(_)
  | Use(_)
  | Seq(_)
  | Filter(_)
  | ModuleExp(_)
  | Invalid(_)
  | EmptyHole
  | MultiHole(_)
  | DynamicErrorHole(_)
  | Deferral(_)
  | Undefined
  | Atom(_)
  | DrvQuote(_)
  | Constructor(_)
  | Fun(_)
  | TypFun(_)
  | LabelLit(_)
  | Dot(_)
  | LivelitName(_)
  | Var(_)
  | ProofObject(_)
  | Forall(_)
  | FixF(_)
  | Ap(_)
  | TypAp(_)
  | DeferredAp(_)
  | Test(_)
  | HintedTest(_)
  | Closure(_)
  | UnOp(_)
  | BinOp(_)
  | BuiltinFun(_)
  | TupleExtension(_)
  | Asc(_)
  | Module(_) => Value
  };

let fits = (t, ctx, e: Exp.t, ~expected, ~given) =>
  /* A deferred slot supplies no value. It can receive its argument
     later, so it must not count as an argument of type ?. */
  if (is_looking(t)
      && !Exp.is_deferral(e)
      && (Typ.is_open(expected) || Typ.is_open(given))) {
    /* A wrapper and what gives it its value have the same expectation. */
    switch (LabeledTupleStaticsHelpers.value_positions(e)) {
    | [_] when Typ.is_open(expected) => ()
    | []
    | [_]
    | [_, _, ..._] =>
      t.facts = [
        Fits({
          source: source(e),
          ctx,
          expected,
          given,
        }),
        ...t.facts,
      ]
    };
  };

let alike = (t, ctx, sites, tys) =>
  if (is_looking(t) && List.exists(tys, ~f=Typ.is_open)) {
    let entries =
      List.map2_exn(sites, tys, ~f=(e: Info.exp, ty) =>
        (source(Exp.strip_wrappers(e.user_term)), ty)
      );
    switch (entries) {
    | []
    | [_] => ()
    | [_, _, ..._] => t.facts = [Alike(ctx, entries), ...t.facts]
    };
  };

/* The types of the variables and modules that [e] uses. Each enclosing
   callback can ask again with different types. Only the names depend
   on the expression alone. */
let names: PhysMemo.t(Exp.t, list(Var.t)) = PhysMemo.create();
let types_used = (ctx: Ctx.t, e: Exp.t): list(Typ.t) => {
  let used = PhysMemo.find_or_add(names, e, ~compute=() => Exp.free_names(e));
  List.filter_map(used, ~f=x =>
    Ctx.lookup_var(ctx, x)
    |> Option.map(~f=({ typ, _ }: Ctx.var_entry) => typ)
  );
};
let is_needed = (t, ctx, ~ana, e) =>
  is_looking(t)
  && (Typ.is_open(ana) || List.exists(types_used(ctx, e), ~f=Typ.is_open));

let unknown_id = (site: Id.t, i: int): Id.t =>
  Id.derive(~salt="type-argument-" ++ Int.to_string(i), site);

/* Every walk but the last finds an argument, refuses a use or defaults
   the remaining arguments to `?`. This terminates for finitely many uses,
   which statics cannot promise here: a type argument can
   be a `poly`, and so a use again. So the walk after this many refuses every use
   without its arguments. */
let max_walks = 50;

/* What the next walk knows more than [t] did. */
let next = (t: t): known => {
  let uses = List.rev(t.uses);
  let ask = (~settle) => {
    let unknowns =
      List.concat_map(uses, ~f=({ unknowns, ctx, _ }) =>
        List.map(unknowns, ~f=(id): Solver.unknown =>
          {
            id,
            ctx,
          }
        )
      );
    Solver.solve(~settle, unknowns, List.rev(t.facts))
    |> List.zip_exn(
         List.map(unknowns, ~f=({ id, _ }: Solver.unknown) => id),
       );
  };
  let rec learn = (~settle) => {
    let answers = ask(~settle);
    let types =
      List.fold(answers, ~init=t.known.types, ~f=(types, (id, answer)) =>
        switch (answer) {
        | Found(ty) => Id.Map.set(types, ~key=id, ~data=ty)
        | Waits
        | Nothing
        | Clash(_)
        | Endless
        | OutOfScope(_) => types
        }
      );
    /* A found argument can give a tuple its expected type on the next
       walk, even where its literals disagree on this one. */
    if (Id.Map.length(types) > Id.Map.length(t.known.types)) {
      {
        ...t.known,
        types,
      };
    } else if (!settle
               && List.exists(answers, ~f=((_, a)) => Poly.equal(a, Waits))) {
      /* A waiting call can still give its type to a surrounding one
         and resolve what looks like a conflict there. */
      learn(
        ~settle=true,
      );
    } else {
      /* Refuse conflicts before defaulting. A use waiting for a refused one can
         then take its type from the program with that error in it. */
      let failures =
        List.filter_map(answers, ~f=((id, answer)) =>
          switch (answer) {
          | Clash(ty1, ty2) => Some((id, Mark.SaidTwice(ty1, ty2)))
          | Endless => Some((id, Mark.InItself))
          | OutOfScope(ty) => Some((id, Mark.OutOfScope(ty)))
          | Found(_)
          | Waits
          | Nothing => None
          }
        )
        /* A definition that calls itself is walked more than once for its
           type, so one use can be listed twice. */
        |> Id.Map.of_alist_reduce(~f=(why, _) => why);
      if (!Id.Map.is_empty(failures)) {
        let refused =
          List.fold(uses, ~init=t.known.refused, ~f=(refused, use) =>
            switch (
              List.filter_map(use.unknowns, ~f=id =>
                Option.map(Id.Map.find(failures, id), ~f=why => (id, why))
              )
            ) {
            | [] => refused
            | [_, ..._] as missing =>
              Id.Map.set(refused, ~key=use.site, ~data=missing)
            }
          );
        {
          ...t.known,
          types,
          refused,
        };
      } else {
        /* Nothing more can be learned. */
        let types =
          List.fold(answers, ~init=types, ~f=(types, (id, _)) =>
            Id.Map.set(types, ~key=id, ~data=Typ.temp(Unknown(Internal)))
          );
        {
          ...t.known,
          types,
        };
      };
    };
  };
  learn(~settle=false);
};

let solve_anew = (~around, { term, ctx, ana, _ }: given, walk) => {
  let root = Exp.rep_id(term);
  let depends_on = lazy([ana, ...types_used(ctx, term)]);
  let (solved, walked) =
    switch (around) {
    | Some({ solved, walked, _ }) => (solved, walked)
    | None => (ref(Id.Map.empty), ref(Id.Map.empty))
    };
  let before =
    Id.Map.find(solved^, root)
    |> Option.bind(
         ~f=
           List.find(~f=solution =>
             List.equal(
               Equality.syntactic.typ,
               solution.depends_on,
               Lazy.force(depends_on),
             )
           ),
       );
  let rec go = (walks, known) => {
    let t = {
      root: Exp.rep_id(Exp.strip_wrappers(term)),
      joined: known.joined,
      disagreed: Id.Map.empty,
      around,
      known,
      is_last: walks > max_walks,
      uses: [],
      facts: [],
      solved,
      walked,
    };
    let result = walk(t);
    switch (t.uses) {
    /* The failed meet gave a provisional ? to the surrounding
       expression. Discard it before solving, e.g. id([id, fun (x : Int) -> x]). */
    | _ when !phys_equal(known.joined, t.joined) =>
      go(
        walks + 1,
        {
          ...known,
          joined: t.joined,
        },
      )
    | [] =>
      /* Also where a walk began with what one for the type alone found, which
         leaves out parts with uses of their own. Before that one in the list,
         it is what is found next. */
      if (walks > 1) {
        solved :=
          Id.Map.add_multi(
            solved^,
            ~key=root,
            ~data={
              depends_on: Lazy.force(depends_on),
              known,
            },
          );
      };
      (result, t.facts);
    | [_, ..._] => go(walks + 1, next(t))
    };
  };
  go(
    1,
    Option.value_map(before, ~default=nothing_known, ~f=({ known, _ }) =>
      known
    ),
  );
};

let solve = (~around, given, m, walk) =>
  switch (around) {
  | None => fst(solve_anew(~around, given, walk(m)))
  | Some(t) =>
    let root = Exp.rep_id(given.term);
    let ((info, elab, own), found_facts) =
      switch (Id.Map.find(t.walked^, root)) {
      | Some({ given: before, result, found_facts })
          when is_same(before, given) => (
          result,
          found_facts,
        )
      | Some(_)
      | None =>
        /* From an empty map, so that what comes is all its own. */
        let (result, found_facts) =
          solve_anew(~around, given, walk(Id.Map.empty));
        t.walked :=
          Id.Map.set(
            t.walked^,
            ~key=root,
            ~data={
              given,
              result,
              found_facts,
            },
          );
        (result, found_facts);
      };
    t.facts = found_facts @ t.facts;
    let m =
      Id.Map.merge_skewed(m, own, ~combine=(~key as _, _, info) => info);
    (info, elab, m);
  };

let at = (ctx, ty, groups) => {
  let args = List.concat(groups);
  snd(
    MatchedTyp.instantiate_polys(
      ctx,
      ty,
      ~stop=(i, _) => i >= List.length(args),
      ~args_of=
        (i, binders) =>
          List.mapi(binders, ~f=(j, _) =>
            List.nth(args, i + j)
            |> Option.value(~default=Unknown(Internal) |> Typ.temp)
          ),
    ),
  );
};

let is_poly = (ctx, ty) =>
  ConstructorStaticsHelpers.is_poly(MatchedTyp.head(ctx, ty));

/* A bare constructor is an instance even without an expectation,
   unless it is the whole definition. A polymorphic sum can also
   come through a name, as in let n = None in [n]. */
let nested_use = (t, ctx, e: Exp.t, syn: Typ.t) =>
  switch (syn.term) {
  | Poly(_, body) when !Id.equal(t.root, Exp.rep_id(Exp.strip_wrappers(e))) =>
    switch (e.term) {
    | Constructor(_, None) => true
    /* A reference to a nullary value need not be a constructor token. */
    | _ => Option.is_some(Typ.get_sum_constructors(ctx, body))
    }
  /* A monomorphic value needs no instance. */
  | _ => false
  };

let instantiate = (t, ctx, e: Exp.t, ~ana, ~syn) =>
  if (!is_poly(ctx, syn)) {
    None;
  } else {
    let site = Exp.rep_id(e);
    let unknowns = ref([]);
    let (groups, ty) = {
      /* A use can still be polymorphic. For example
         poly a -> poly b -> (a,b) -> a at poly c -> (Int,c) -> Int
         asks only for @<Int>. A written @<...> itself expects a
         polymorphic value with any binders and always gets it first. */
      let remaining = is_poly(ctx, ana);
      let stop = (_, ty) => remaining && Typ.is_consistent(ctx, ana, ty);
      MatchedTyp.instantiate_polys(ctx, syn, ~stop, ~args_of=(i, binders) =>
        List.mapi(
          binders,
          ~f=(j, binder) => {
            let id = unknown_id(site, i + j);
            let found = Id.Map.find(t.known.types, id);
            unknowns := [(id, binder, found), ...unknowns^];
            Option.value_or_thunk(found, ~default=() =>
              Unknown(Open(id, [])) |> Typ.temp
            );
          },
        )
      );
    };
    let unknowns = List.rev(unknowns^);
    if (List.is_empty(groups) || is_poly(ctx, ana) && !is_poly(ctx, ty)) {
      None;
    } else {
      let not_found = missing => {
        let argument = ((id, binder, found)): Mark.type_argument => {
          name:
            switch (TPat.tyvars_of(binder)) {
            | [name] => TyVar.written(name)
            /* A binder has one name, or none where it is a hole. */
            | _ => "?"
            },
          found,
          missing: List.Assoc.find(missing, id, ~equal=Id.equal),
        };
        let (_, arguments) =
          List.fold_map(
            groups,
            ~init=unknowns,
            ~f=(unknowns, group) => {
              let (these, rest) =
                List.split_n(unknowns, List.length(group));
              (rest, List.map(these, ~f=argument));
            },
          );
        Some((
          NotFound({
            ana,
            syn,
            arguments,
          }),
          syn,
        ));
      };
      switch (Id.Map.find(t.known.refused, site)) {
      | Some(missing) => not_found(missing)
      | None =>
        /* A nested use needs an instance even on a mismatch. For
           example None + 1 reports the type of the option value. */
        if (!Typ.is_consistent(ctx, ana, ty) && !nested_use(t, ctx, e, syn)) {
          None;
        } else {
          let looked_for =
            List.filter_map(unknowns, ~f=((id, _, found)) =>
              Option.is_none(found) ? Some(id) : None
            );
          if (List.is_empty(looked_for)) {
            Some((At(groups), ty));
          } else if (t.is_last) {
            not_found(List.map(looked_for, ~f=id => (id, Mark.NotReached)));
          } else {
            t.uses = [
              {
                site,
                ctx,
                unknowns: looked_for,
              },
              ...t.uses,
            ];
            Some((At(groups), ty));
          };
        }
      };
    };
  };

/* In id(id)(1) the argument must remain polymorphic until the
   surrounding call asks for its instance, whereas Some(None) needs
   an option value on the first walk. Instantiating every nested
   function would lose that polymorphic argument, so only a failed
   join asks for an instance of a function that already fits. */
let rec at_join = (t, ctx, m, sites, tys) => {
  let poly = is_poly(ctx);
  if (List.exists(tys, ~f=poly)) {
    let neighbors =
      List.filter(tys, ~f=ty => !poly(ty) && !Typ.is_unknown(ty));
    switch (Typ.meet_all(~empty=Typ.unsettled, ctx, neighbors)) {
    | Some(ana) when !Typ.is_unknown(ana) =>
      List.iter2_exn(
        sites,
        tys,
        ~f=(e: Info.exp, syn) => {
          let id = Exp.rep_id(e.user_term);
          if (!Id.Map.mem(t.joined, id)) {
            switch (instantiate(t, e.typ_ctx, e.user_term, ~ana, ~syn)) {
            | Some((At(_), _)) =>
              let expected = Typ.is_open(ana) ? None : Some(ana);
              t.joined = Id.Map.set(t.joined, ~key=id, ~data=expected);
            | Some((NotFound(_), _))
            | None => ()
            };
          };
        },
      )
    | Some(_)
    | None => ()
    };
  } else {
    /* A list value such as z : [poly p -> ?] needs an element of
       [7] to be a type abstraction in z :: [[7]]. The value cannot
       itself be instantiated at this site. Recheck the literal at
       the common list type in either order. */
    let list_literal = (e: Exp.t) =>
      switch (Exp.strip_wrappers(e).term) {
      | ListLit(_)
      | Cons(_)
      | ListConcat(_) => true
      /* Other values have no elements here to recheck. */
      | _ => false
      };
    let (literals, values) =
      List.partition_tf(List.zip_exn(sites, tys), ~f=((e: Info.exp, _)) =>
        list_literal(e.user_term)
      );
    if (!List.is_empty(literals) && !List.is_empty(values)) {
      let rec needs_poly = (ty, e: Exp.t) =>
        switch (Exp.strip_wrappers(e).term) {
        | ListLit((es, _)) =>
          let elem = MatchedTyp.list_tolerant(ctx, ty);
          poly(elem) || List.exists(es, ~f=needs_poly(elem));
        | Cons(hd, tl, _) =>
          let elem = MatchedTyp.list_tolerant(ctx, ty);
          poly(elem) || needs_poly(elem, hd) || needs_poly(ty, tl);
        | ListConcat(l, r, _) => needs_poly(ty, l) || needs_poly(ty, r)
        | _ => false
        };
      switch (
        Typ.meet_all(~empty=Typ.unsettled, ctx, List.map(values, ~f=snd))
      ) {
      | Some(ana) when !Typ.is_open(ana) =>
        List.iter(
          literals,
          ~f=((e, _)) => {
            let id = Exp.rep_id(e.user_term);
            if (!Id.Map.mem(t.joined, id) && needs_poly(ana, e.user_term)) {
              t.joined = Id.Map.set(t.joined, ~key=id, ~data=Some(ana));
            };
          },
        )
      | Some(_)
      | None => ()
      };
    };
    /* The same join inside tuple literals, in the field order that
       statics recorded. Only fields already lined up may agree. */
    let entries = (e: Info.exp, ty: Typ.t) => {
      let id = Exp.rep_id(Exp.strip_wrappers(e.user_term));
      let e = Option.value(StaticsBase.Map.lookup_exp(id, m), ~default=e);
      switch (e.label_inference, ty.term) {
      | (Some(MultiLabelInference({ matched, _ })), Prod(fields))
          when List.length(matched) == List.length(fields) =>
        List.map2_exn(matched, fields, ~f=(id, field) =>
          Option.map(StaticsBase.Map.lookup_exp(id, m), ~f=info =>
            (info, field)
          )
        )
        |> Option.all
      /* Only aligned tuple literals supply sites for a fieldwise join. */
      | _ => None
      };
    };
    switch (
      List.map2_exn(sites, tys, ~f=entries)
      |> Option.all
      |> Option.bind(~f=List.transpose)
    ) {
    | None => ()
    | Some(columns) =>
      List.iter(
        columns,
        ~f=column => {
          let (es, fields) = List.unzip(column);
          let same = TupleEntry.labels_agree(List.hd_exn(fields));
          if (List.for_all(fields, ~f=f => Poly.equal(same(f), Some(true)))) {
            at_join(t, ctx, m, es, List.map(fields, ~f=TupleEntry.value));
          };
        },
      )
    };
  };
};

/* An inferred instance can supply a type, but where its neighbours
   already say that type, keep their spelling. */
let meet_named = (~sites=[], ~empty, ctx, tys) => {
  /* Follow a list made entirely of inferred instances, so the name
     of x in [x] @ [None] counts just as it does in [x, None]. */
  let rec inferred = e =>
    switch (Exp.strip_wrappers(e)) {
    | { term: Ap(_, fn, _), _ } =>
      ImplicitQuantification.is_implicit_typap(Exp.strip_wrappers(fn))
    | { term: ListLit((elements, _)), _ } =>
      List.for_all(elements, ~f=inferred)
    | { term: Cons(a, b, _) | ListConcat(a, b, _), _ } =>
      inferred(a) && inferred(b)
    | e => ImplicitQuantification.is_implicit_typap(e)
    };
  let inferred = (e: Info.exp) => inferred(e.program.program_term);
  let met = Typ.meet_all(~empty, ctx, tys);
  switch (met) {
  | Some(ty) when List.exists(sites, ~f=inferred) =>
    let others =
      List.filter_map(List.zip_exn(sites, tys), ~f=((e, t)) =>
        inferred(e) ? None : Some(t)
      );
    switch (Typ.meet_all(~empty, ctx, others)) {
    | Some(name) when Typ.equal_up_to_aliases(ctx, name, ty) => Some(name)
    | Some(_)
    | None => met
    };
  | Some(_)
  | None => met
  };
};

let compare_at_join = (t, ctx, m, sites, tys, met) => {
  alike(t, ctx, sites, tys);
  if (!t.is_last && Option.is_none(met)) {
    at_join(t, ctx, m, sites, tys);
  };
};

let meet_all = (~segment=false, t, ctx, m, ~empty, sites, tys) => {
  let met = meet_named(~sites, ~empty, ctx, tys);
  if (!segment) {
    compare_at_join(t, ctx, m, sites, tys, met);
  };
  met;
};

let list_conflict = (t, e) =>
  Id.Map.find(t.disagreed, Exp.rep_id(Exp.strip_wrappers(e)));

let record_list = (t, e, ty, ~conflict) => {
  let key = Exp.rep_id(e);
  switch (ty) {
  | Some(_) => t.disagreed = Id.Map.remove(t.disagreed, key)
  | None =>
    t.disagreed = Id.Map.set(t.disagreed, ~key, ~data=Lazy.force(conflict))
  };
};

/* Each :: and @ carries its own type and casts. Compare the elements
   for inference just once, at the outer join. Otherwise in
   [None,Some(1)] @ [Some(true)] the first two elements alone get to
   decide the instance of None. Stop at a variable or annotation, whose
   elements already have a type. A polymorphic element of such a list
   has no site here at which to instantiate it. */
let meet_elements =
    (
      ~segment,
      ~cons,
      ~failed,
      t,
      ctx,
      m,
      (a: Info.exp, x),
      (b: Info.exp, y),
    ) => {
  let met =
    failed
      ? None
      : meet_named(
          ~sites=[a, b],
          ~empty=Typ.temp(Unknown(Internal)),
          ctx,
          [x, y],
        );
  if (!segment && !t.is_last && (Option.is_none(met) || is_looking(t))) {
    let info = e => StaticsBase.Map.lookup_exp(Exp.rep_id(e), m);
    let entry = (acc, e) =>
      switch (info(e)) {
      | None => acc
      | Some(el) => [(el, el.elab_syn_ty), ...acc]
      };
    let rec elements = (acc, e: Info.exp) =>
      switch (Exp.strip_wrappers(e.user_term).term) {
      | ListLit((es, _)) => List.fold(es, ~init=acc, ~f=entry)
      | Cons(h, tl, _) => operand(entry(acc, h), tl)
      | ListConcat(l, r, _) => operand(operand(acc, l), r)
      /* A list already checked at a type contributes its element type. */
      | _ =>
        let ty = MatchedTyp.list_tolerant(ctx, e.elab_syn_ty);
        is_poly(ctx, ty) ? acc : [(e, ty), ...acc];
      }
    and operand = (acc, e) =>
      Option.value_map(info(e), ~default=acc, ~f=elements(acc));
    let first = cons ? [(a, x)] : elements([], a);
    let (sites, tys) = List.unzip(List.rev(elements(first, b)));
    compare_at_join(t, ctx, m, sites, tys, met);
  };
  met;
};

let requested = (t: t, e) =>
  Id.Map.is_empty(t.known.joined)
    ? None : Id.Map.find(t.known.joined, Exp.rep_id(e));

/* The outermost application has the id of the expression, so that a probe there
   sees the instance. What is inserted has an implicit id at its type arguments,
   which substitution goes under and does not replace, as it does a variable
   that they are applied to (ImplicitQuantification.is_implicit_typap). A
   constructor is given its own by this, too. */
let apply = (~user_term: Exp.t, e: Exp.t, groups) => {
  let site = Exp.rep_id(user_term);
  let count = List.length(groups);
  let inner = i =>
    IdTagged.mk_internal([
      Id.derive_implicit(~salt="instance-" ++ Int.to_string(i), site),
    ]);
  List.foldi(
    groups,
    ~init=inner(0, e.term),
    ~f=(i, fn, args) => {
      let args: Typ.t =
        IdTagged.mk_internal(
          [
            Id.derive_implicit(
              ~salt="type-arguments-" ++ Int.to_string(i),
              site,
            ),
          ],
          TypTuple(args): Typ.term,
        );
      let applied: Exp.term = TypAp(fn, args);
      i + 1 == count
        ? {
          ...e,
          term: applied,
        }
        : inner(i + 1, applied);
    },
  );
};
