open Util;

/* What is known of the unknowns of a definition, and the uses that have been
   refused, by the id of the expression. */
type known = {
  prior: StaticsBase.Map.t,
  gradual: bool,
  computed: bool,
  /* Only when arguments default, the previous walk can still say which
     parts of a type came from the same question. */
  display: option((StaticsBase.Map.t, Id.Map.t(Typ.t))),
  variables: list(ImplicitQuantification.variable),
  /* A solved argument with no evidence (None) stays distinct from
     one given a ? (Some(?)), also across walks. Both run at ?. */
  types: Id.Map.t(option(Typ.t)),
  joined: Id.Map.t(option(Typ.t)),
  refused: Id.Map.t(list((Id.t, Mark.missing))),
};
let nothing_known = {
  prior: Id.Map.empty,
  gradual: false,
  computed: false,
  display: None,
  variables: [],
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
  generalize: bool,
  infer_parameters: bool,
  mutable inferred_use: bool,
  mutable parameters: list(Id.t),
  root: Id.t,
  /* Wrappers matter for scope, but a parenthesized constructor is
     still the entire definition. */
  unwrapped_root: Id.t,
  around: option(t),
  known,
  /* Nothing is looked for any more. */
  is_last: bool,
  mutable joined: Id.Map.t(option(Typ.t)),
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
  quantified: bool,
  depends_on: list(Typ.t),
  known,
}
and walked = {
  given,
  result: (Info.exp, Exp.t, StaticsBase.Map.t),
  found_facts: list(Solver.fact),
}
and given = {
  generalize: bool,
  term: Exp.t,
  ctx: Ctx.t,
  ana: Typ.t,
  only_type: bool,
  is_in_filter: bool,
  is_ap_head: bool,
  ana_written: bool,
  settling: ModuleHelpers.settling,
  ancestors: Info.ancestors,
  scope: ImplicitQuantification.scope,
};

/* What the binding quantifies the term over follows from these, as it is always
   the same binding. The ctxs are compared as objects: that takes no time, and they
   are one where nothing around has changed. */
let is_same = (given1: given, given2: given): bool =>
  Bool.equal(given1.generalize, given2.generalize)
  && phys_equal(given1.term, given2.term)
  && phys_equal(given1.ctx, given2.ctx)
  && Bool.equal(given1.only_type, given2.only_type)
  && Bool.equal(given1.is_in_filter, given2.is_in_filter)
  && Bool.equal(given1.is_ap_head, given2.is_ap_head)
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

/* At settlement an unknown can stand for a whole type, e.g. the
   argument of pair(f,f) is an arrow with a free domain. The solver
   has already expanded it and chosen representatives for its leaves. */
let expand = (classes, ty) =>
  Solver.replace_opens(
    (id, path) => List.is_empty(path) ? Id.Map.find(classes, id) : None,
    ty,
  );

let classes_in = (classes, ty) =>
  Solver.opens(ty)
  |> List.filter_map(~f=((id, path)) =>
       List.is_empty(path) && Id.Map.mem(classes, id) ? Some(id) : None
     )
  |> ListUtil.dedup_f(Id.equal);

let name_opens = (classes, variables, ty) =>
  Solver.replace_opens(
    (id, path) =>
      if (!Id.Map.mem(classes, id)) {
        None;
      } else {
        Some(
          switch (
            List.find(variables, ~f=((_, place)) =>
              List.is_empty(path) && Id.equal(id, place)
            )
          ) {
          | Some((name, _)) => Typ.temp(Var(name))
          | None => Typ.temp(Unknown(Internal))
          },
        );
      },
    ty,
  );

let displayed = (t: t, ctx, site) => {
  open OptUtil.Syntax;
  let* (before, classes) = t.known.display;
  let* info = StaticsBase.Map.lookup_exp(site, before);
  let ty = expand(classes, info.syn_ty);
  switch (classes_in(classes, ty)) {
  | [] => None
  | ids =>
    Some(
      name_opens(classes, ImplicitQuantification.names_for(ctx, ids), ty),
    )
  };
};

let computed = (t: t) => t.known.computed;
let variables = (t: t) => t.known.variables;

/* Try a parameter at an open type only where nothing says its type.
   A constraint closes it back to the original gradual parameter. Making
   that constraint a requirement on callers would reject old programs. */
let rec parameter = (t: t, ctx, p: Pat.t, ana) =>
  switch (Pat.strip_wrappers(p).term) {
  | Tuple(entries) when t.infer_parameters && Typ.is_syn_switch(ana) =>
    let tys =
      List.map(entries, ~f=TupleEntry.map(p => parameter(t, ctx, p, ana)));
    List.for_all(tys, ~f=entry => Typ.is_syn_switch(TupleEntry.value(entry)))
      ? ana : Typ.temp(Prod(tys));
  | Wild
  | Var(_) when t.infer_parameters && Typ.is_syn_switch(ana) =>
    let id = Pat.rep_id(p);
    switch (Id.Map.find(t.known.types, id)) {
    | Some(Some(ty)) => Typ.resolve_vars(ctx, ty)
    | Some(None) => ana
    | None when !t.is_last =>
      t.parameters = [id, ...t.parameters];
      t.uses = [
        {
          site: id,
          ctx,
          unknowns: [id],
        },
        ...t.uses,
      ];
      Typ.temp(Unknown(Open(id, [])));
    | None => ana
    };
  | _ => ana
  };

let discarded = (t: t) => !List.is_empty(t.uses);
let rec is_looking = (t: t): bool =>
  !List.is_empty(t.uses) || Option.exists(t.around, ~f=is_looking);

let fits = (t, ctx, e: Exp.t, ~expected, ~given) =>
  /* Neither a deferred argument nor a result still to be synthesized
     (for example the recursive call in the first pass over x :: f(x))
     supplies a dynamic value. An actual ? still supplies evidence. */
  if (is_looking(t)
      && !Typ.is_syn_switch(given)
      && Option.is_none(Exp.deferral_number(e))
      && (Typ.is_open(expected) || Typ.is_open(given))) {
    let source: Solver.source =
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
    /* A wrapper and what gives it its value have the same expectation. */
    switch (LabeledTupleStaticsHelpers.value_positions(e)) {
    | [_] when Typ.is_open(expected) => ()
    | []
    | [_]
    | [_, _, ..._] =>
      t.facts = [
        Fits({
          source,
          ctx,
          expected,
          given,
        }),
        ...t.facts,
      ]
    };
  };

let alike = (t, ctx, tys) =>
  if (is_looking(t) && List.exists(tys, ~f=Typ.is_open)) {
    /* Start with the settled types, so a meet of two open types
       cannot hide which of them still needs labels from a third. */
    let (open_, closed) = List.partition_tf(tys, ~f=Typ.is_open);
    switch (closed @ open_) {
    | [] => ()
    | [ty, ...tys] =>
      let _: Typ.t =
        List.fold(
          tys,
          ~init=ty,
          ~f=(before, ty) => {
            t.facts = [Alike(ctx, before, ty), ...t.facts];
            Typ.meet(ctx, before, ty) |> Option.value(~default=before);
          },
        );
      ();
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

/* Every walk but the last finds an argument or refuses a use. That ends if there
   are finitely many uses, which statics cannot promise here: a type argument can
   be a `poly`, and so a use again. So the walk after this many refuses every use
   without its arguments. */
let max_walks = 50;

/* What the next walk knows more than [t] did. */
let next = (t: t, ctx, result, map): known => {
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
    /* Syntax with temporary ids can ask for an argument more than
       once. The solver has one cell per id, so record one answer. */
    let by_id = entries =>
      List.fold(entries, ~init=Id.Map.empty, ~f=(map, (id, data)) =>
        Id.Map.set(map, ~key=id, ~data)
      );
    let parameter = id => List.mem(t.parameters, id, ~equal=Id.equal);
    let types =
      List.fold(answers, ~init=t.known.types, ~f=(types, (id, answer)) =>
        switch (answer) {
        | Found(_)
        | Partial(_)
        | Clash(_)
        | Endless
        | OutOfScope(_) when parameter(id) =>
          Id.Map.set(types, ~key=id, ~data=Some(StaticsBase.syn))
        | Found(ty)
        | Partial(ty) when Typ.has_label_hole(ty) =>
          /* The label is missing even when another part still has
             an open argument, e.g. id((?=7, known=None)). A cast
             to this shape would block projection of known. */
          Id.Map.set(
            types,
            ~key=id,
            ~data=Some(Typ.temp(Unknown(Internal))),
          )
        | Found(ty) => Id.Map.set(types, ~key=id, ~data=Some(ty))
        | Waits
        | Partial(_)
        | Nothing(_)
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
          | Partial(_)
          | Nothing(_) => None
          }
        )
        |> by_id;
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
            Id.Map.set(types, ~key=id, ~data=None)
          );
        /* Only classes visible in the result of this binding escape.
           Equality comes from the solver, order from the result type. */
        let classes =
          List.filter_map(answers, ~f=((id, answer)) =>
            switch (answer) {
            | Nothing(root) =>
              Some((id, Typ.temp(Unknown(Open(root, [])))))
            | Partial(ty) => Some((id, ty))
            | _ => None
            }
          )
          |> by_id;
        let free =
          t.generalize ? classes_in(classes, expand(classes, result)) : [];
        /* Do not capture the implicit annotation of an inner binding. */
        let avoid =
          List.is_empty(free)
            ? []
            : Id.Map.fold(
                map, ~init=[], ~f=(~key as _, ~data as info: Info.t, names) =>
                switch (info) {
                | InfoTyp({ user_term: { term: Var(v), _ }, _ }) => [
                    TyVar.written(v),
                    ...names,
                  ]
                | _ => names
                }
              );
        let variables = ImplicitQuantification.names_for(~avoid, ctx, free);
        let types =
          Id.Map.fold(
            classes,
            ~init=types,
            ~f=(~key as id, ~data as ty, types) => {
              let answer = name_opens(classes, variables, ty);
              Typ.is_unknown(answer) && !Typ.is_open(answer)
                ? types : Id.Map.set(types, ~key=id, ~data=Some(answer));
            },
          );
        /* Unlike an annotation's name, an inferred one has no written
           place. A bare reference to such a binding still denotes an
           ordinary value, even in a synthesizing position. */
        let variables =
          List.map(variables, ~f=((name, id)) =>
            (name, Id.derive_implicit(~salt="inferred-place", id))
          );
        let display =
          List.is_empty(variables) && !Id.Map.is_empty(classes)
            ? Some((map, classes)) : None;
        {
          ...t.known,
          types,
          variables,
          display,
        };
      };
    };
  };
  learn(~settle=false);
};

let is_poly = (ctx, ty) =>
  ConstructorStaticsHelpers.is_poly(Typ.weak_head_normalize(ctx, ty));

let new_marks = (~before, after) =>
  Id.Map.existsi(after, ~f=(~key, ~data) =>
    Info.is_error(data)
    && !Option.exists(Id.Map.find(before, key), ~f=Info.is_error)
  );

let solve_anew = (~around, { generalize, term, ctx, ana, _ }: given, walk) => {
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
             Bool.equal(solution.quantified, generalize)
             && List.equal(
                  Equality.syntactic.typ,
                  solution.depends_on,
                  Lazy.force(depends_on),
                )
           ),
       );
  /* A function on its own has no binding to quantify. Its open
     parameter can still be shown by the cursor like any open argument. */
  let standalone =
    !generalize
    && Typ.is_syn_switch(ana)
    && (
      switch (Exp.strip_wrappers(term).term) {
      | Fun(_) => true
      | _ => false
      }
    );
  let rec go = (generalize, walks, known) => {
    let t = {
      generalize,
      infer_parameters: generalize || standalone,
      inferred_use: false,
      parameters: [],
      root,
      unwrapped_root: Exp.rep_id(Exp.strip_wrappers(term)),
      joined: known.joined,
      around,
      known,
      is_last: walks > max_walks,
      uses: [],
      facts: [],
      solved,
      walked,
    };
    let (info: Info.exp, _, map) as result = walk(t);
    /* Compare sites with the walk before solving. An unbound name, for
       example, was already marked with the arguments still open. Retrying
       that error at every enclosing function both loses their types and
       multiplies the walks. Include subpatterns and labels, whose marks
       need not reach the enclosing expression. */
    let introduced =
      !discarded(t)
      && (!List.is_empty(known.variables) || t.inferred_use)
      && new_marks(~before=known.prior, map);
    /* A type-only probe skips some operands. Their errors may first
       appear in a full walk, even when independent of inference. */
    let retry = (generalize, known) => {
      let ((_, _, retried), _) as alternative = go(generalize, 1, known);
      new_marks(~before=retried, map) && !new_marks(~before=map, retried)
        ? alternative : (result, t.facts);
    };
    switch (t.uses) {
    /* The failed meet gave a provisional ? to the surrounding
       expression. Discard it before solving, e.g. id([id, fun (x : Int) -> x]). */
    | _ when !phys_equal(known.joined, t.joined) =>
      go(
        generalize,
        walks + 1,
        {
          ...known,
          joined: t.joined,
        },
      )
    | _ when introduced && !List.is_empty(known.variables) =>
      /* A use such as x.a can require a dynamic type without giving a
         type to x. Check it as before instead of introducing a mark. */
      retry(false, nothing_known)
    | [] when introduced && t.inferred_use && !known.gradual =>
      /* Even one successful inference can introduce an error at a
         join. In "if true then 0 else id(false)" the old id returned
         ?. Use that instance when the sharper one fails. */
      retry(
        generalize,
        {
          ...nothing_known,
          computed: known.computed,
          gradual: true,
        },
      )
    | []
        when
          !known.computed
          && Option.is_some(ImplicitQuantification.split_implicit_poly(ana))
          && Id.Map.exists(
               map,
               ~f=
                 fun
                 | InfoExp({ marks: [_, ..._], ana, syn_ty, typ_ctx, _ }) =>
                   is_poly(typ_ctx, ana) && !is_poly(typ_ctx, syn_ty)
                 | _ => false,
             ) =>
      /* First try the computation as already producing a poly. A failed
         check may mark a branch or a nested binding rather than the root.
         Try the same scheme around the entire computation. */
      retry(
        false,
        {
          ...nothing_known,
          computed: true,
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
              quantified: generalize,
              depends_on: Lazy.force(depends_on),
              known,
            },
          );
      };
      (result, t.facts);
    | [_, ..._] =>
      go(
        generalize,
        walks + 1,
        {
          ...next(t, ctx, info.elab_syn_ty, map),
          prior: map,
        },
      )
    };
  };
  go(
    generalize,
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
    MatchedTyp.instantiate_polys(ctx, ty, ~args_of=(i, binders) =>
      List.mapi(binders, ~f=(j, _) =>
        List.nth(args, i + j)
        |> Option.value(~default=Unknown(Internal) |> Typ.temp)
      )
    ),
  );
};

/* A bare constructor is an instance even without an expectation,
   unless it is the whole definition. A polymorphic sum can also
   come through a name, as in let n = None in [n]. */
let nested_use = (t, ctx, e: Exp.t, syn: Typ.t) =>
  switch (syn.term) {
  | Poly(_, body)
      when !Id.equal(t.unwrapped_root, Exp.rep_id(Exp.strip_wrappers(e))) =>
    switch (e.term) {
    | Constructor(_, None) => true
    /* A reference to a nullary value need not be a constructor token. */
    | _ => Option.is_some(Typ.get_sum_constructors(ctx, body))
    }
  /* A monomorphic value needs no instance. */
  | _ => false
  };

let instantiate = (t, ctx, e: Exp.t, ~ana, ~syn) =>
  if (!is_poly(ctx, syn) || is_poly(ctx, ana)) {
    None;
  } else {
    let site = Exp.rep_id(e);
    let unknowns = ref([]);
    let (groups, ty) =
      MatchedTyp.instantiate_polys(ctx, syn, ~args_of=(i, binders) =>
        List.mapi(
          binders,
          ~f=(j, binder) => {
            let id = unknown_id(site, i + j);
            /* In its own body an inferred function has just the instance
               bound by its enclosing type abstraction. The name includes
               the binding site, so an unrelated "a" cannot match. */
            let inferred = Id.is_implicit(IdTagged.place(binder));
            if (inferred) {
              t.inferred_use = true;
            };
            let found =
              switch (TPat.tyvars_of(binder)) {
              | [name]
                  when inferred && Option.is_some(Ctx.lookup_tvar(ctx, name)) =>
                Some(Typ.temp(Var(name)))
              | _ when inferred && t.known.gradual =>
                Some(Typ.temp(Unknown(Internal)))
              | _ =>
                Id.Map.find(t.known.types, id)
                |> Option.map(~f=ty =>
                     Option.value_or_thunk(ty, ~default=() =>
                       Typ.temp(Unknown(Internal))
                     )
                     |> (
                       ty =>
                         List.is_empty(t.known.variables)
                           ? ty : Typ.resolve_vars(ctx, ty)
                     )
                   )
              };
            unknowns := [(id, binder, found), ...unknowns^];
            Option.value_or_thunk(found, ~default=() =>
              Unknown(Open(id, [])) |> Typ.temp
            );
          },
        )
      );
    let unknowns = List.rev(unknowns^);
    if (List.is_empty(groups)) {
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
        /* No arguments make it fit. */
        if (!Typ.is_consistent(ctx, ana, ty)) {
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

/* A polymorphic function can stand alone. In [id, fun (x : Int) -> x]
   only the join asks for its instance. Constructors are already uses
   on the first walk, even in a chain of branches. */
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
  let inferred = (e: Info.exp) =>
    switch (Exp.strip_wrappers(e.program.program_term)) {
    | { term: Ap(_, fn, _), _ } =>
      ImplicitQuantification.is_implicit_typap(Exp.strip_wrappers(fn))
    | e => ImplicitQuantification.is_implicit_typap(e)
    };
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

let meet_all = (t, ctx, m, ~empty, sites, tys) => {
  let met = meet_named(~sites, ~empty, ctx, tys);
  alike(t, ctx, tys);
  if (!t.is_last && Option.is_none(met)) {
    at_join(t, ctx, m, sites, tys);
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
