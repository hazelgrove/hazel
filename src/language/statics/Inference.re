open Util;

/* What is known of the unknowns of a definition, and the uses that have been
   refused, by the id of the expression. */
type known = {
  /* Polymorphic values for which a join needs an instance. Keep
     the other side as an expectation only when it is already known. */
  joined: Id.Map.t(option(Typ.t)),
  types: Id.Map.t(Typ.t),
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
  mutable uses: list(use), /* the latest first */
  mutable facts: list(Solver.fact), /* the latest first */
  solved,
}
/* The definitions inside that were solved, by their ids, each with what its
   solution depends on: the type expected of it, and those of the variables and
   modules it uses. Else a definition in others would be solved again at each walk over
   each of them. */
and solved = ref(Id.Map.t(list(solution)))
and solution = {
  depends_on: list(Typ.t),
  known,
  inside: solved,
};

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

let rec is_looking = (t: t): bool =>
  !List.is_empty(t.uses) || Option.exists(t.around, ~f=is_looking);

let fits = (t, ctx, e: Exp.t, ~expected, ~given) =>
  if (is_looking(t) && (Typ.is_open(expected) || Typ.is_open(given))) {
    let source: Solver.source =
      switch (e.term) {
      | Tuple(_) => Literal(Exp.rep_id(e))
      | ListLit(([_, ..._], _))
      | If(_)
      | Match(_) => Together
      | _ => Value
      };
    /* A wrapper and what gives it its value have the same expectation. */
    switch (LabeledTupleStaticsHelpers.value_positions(e)) {
    | [_] when Typ.is_open(expected) => ()
    | _ =>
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

/* A list need not have a meet yet. Even inside an entry a type can
   settle a literal: in [((1,2),3),(p,4)] the first entries have p's
   type. Meet the outer tuples in place as usual, leaving out what the
   inner literals alone say. Nothing is arranged here. */
let nested_entries = (t, ctx, ~expected, elements) =>
  if (is_looking(t)
      && Typ.is_open(expected)
      && Typ.is_unknown(MatchedTyp.list_tolerant(ctx, expected))) {
    let unknown = Typ.temp(Unknown(Internal));
    let omitted = ref(false);
    let outer = (e: Info.exp) =>
      switch (
        Exp.strip_wrappers(e.user_term).term,
        Typ.strip_wrappers(e.elab_syn_ty).term,
      ) {
      | (Tuple(entries), Prod(fields))
          when List.length(entries) == List.length(fields) =>
        let fields =
          List.map2_exn(entries, fields, ~f=(entry, field) =>
            switch (Exp.strip_wrappers(TupleEntry.value(entry)).term) {
            | Tuple(_) =>
              omitted := true;
              TupleEntry.map(_ => unknown, field);
            | _ => field
            }
          );
        Some(Typ.temp(Prod(fields)));
      | _ => None
      };
    switch (List.map(elements, ~f=outer) |> Option.all) {
    | Some(tys) when omitted^ =>
      switch (Typ.meet_all(~empty=unknown, ctx, tys)) {
      | Some(ty) when !Typ.has_unknown(ty) =>
        t.facts = [
          Fits({
            ctx,
            expected,
            given: Typ.temp(List(ty)),
            source: Together,
          }),
          ...t.facts,
        ]
      | _ => ()
      }
    | _ => ()
    };
  };

let relate = (t, ctx, tys) =>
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

/* The types of the variables and modules that [e] uses. */
let types_used = (ctx: Ctx.t, e: Exp.t): list(Typ.t) =>
  List.filter_map(Exp.free_names(e), ~f=x =>
    Ctx.lookup_var(ctx, x)
    |> Option.map(~f=({ typ, _ }: Ctx.var_entry) => typ)
  );

let is_needed = (t, ctx, ~ana, e) =>
  is_looking(t)
  && (Typ.is_open(ana) || List.exists(types_used(ctx, e), ~f=Typ.is_open));

let unknown_id = (site: Id.t, i: int): Id.t =>
  Id.derive(~salt="type-argument-" ++ Int.to_string(i), site);

/* Every walk but the last finds an argument or refuses a use. That ends if there
   are finitely many uses, which statics cannot promise here: a type argument can
   be a `poly`, and so a use again. So the walk after this many refuses every use
   without its arguments. */
let max_walks = 100;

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
  /* [refuses]: whether a use is refused for an answer that is no error yet. */
  let learn = (~refuses: Solver.answer => bool, answers): known => {
    let types =
      List.fold(answers, ~init=t.known.types, ~f=(types, (id, answer)) =>
        switch ((answer: Solver.answer)) {
        | Found(ty) => Id.Map.set(types, ~key=id, ~data=ty)
        | Waits
        | Nothing
        | Clash(_)
        | Endless
        | OutOfScope(_) => types
        }
      );
    let missing = id =>
      switch (
        (List.Assoc.find_exn(answers, id, ~equal=Id.equal): Solver.answer)
      ) {
      | Found(_) => None
      | (Waits | Nothing) as answer =>
        refuses(answer) ? Some((id, Mark.Unsaid)) : None
      | Clash(ty1, ty2) => Some((id, Mark.SaidTwice(ty1, ty2)))
      | Endless => Some((id, Mark.InItself))
      | OutOfScope(ty) => Some((id, Mark.OutOfScope(ty)))
      };
    let refused =
      List.fold(uses, ~init=t.known.refused, ~f=(refused, use) =>
        switch (List.filter_map(use.unknowns, ~f=missing)) {
        | [] => refused
        | missing => Id.Map.set(refused, ~key=use.site, ~data=missing)
        }
      );
    {
      joined: t.known.joined,
      types,
      refused,
    };
  };
  let is_news = (known: known) =>
    Id.Map.length(known.types) > Id.Map.length(t.known.types)
    || Id.Map.length(known.refused) > Id.Map.length(t.known.refused);
  let is_nothing = (answer: Solver.answer) =>
    switch (answer) {
    | Nothing => true
    | Found(_)
    | Waits
    | Clash(_)
    | Endless
    | OutOfScope(_) => false
    };
  let answers = ask(~settle=false);
  let known = learn(~refuses=_ => false, answers);
  if (is_news(known)) {
    known;
  } else if (List.exists(answers, ~f=((_, answer)) => is_nothing(answer))) {
    /* What waits may wait for one of these. */
    learn(
      ~refuses=is_nothing,
      answers,
    );
  } else {
    learn(~refuses=_ => true, ask(~settle=true));
  };
};

let solve = (~around, ~ctx, ~ana, e, walk) => {
  let root = Exp.rep_id(e);
  let depends_on = lazy([ana, ...types_used(ctx, e)]);
  let before =
    Option.bind(around, ~f=(t: t) =>
      Id.Map.find(t.solved^, root)
      |> Option.bind(
           ~f=
             List.find(~f=solution =>
               List.equal(
                 Equality.syntactic.typ,
                 solution.depends_on,
                 Lazy.force(depends_on),
               )
             ),
         )
    );
  let (known, solved) =
    switch (before) {
    | Some({ known, inside, _ }) => (known, inside)
    | None => (nothing_known, ref(Id.Map.empty))
    };
  let rec go = (walks, known) => {
    let t = {
      root: Exp.rep_id(Exp.strip_wrappers(e)),
      around,
      known,
      is_last: walks > max_walks,
      joined: known.joined,
      uses: [],
      facts: [],
      solved,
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
      Option.iter(
        around,
        ~f=(around: t) => {
          around.facts = t.facts @ around.facts;
          /* Also where a walk began with what one for the type alone found, which
             leaves out parts with uses of their own. Before that one in the list,
             it is what is found next. */
          if (walks > 1) {
            around.solved :=
              Id.Map.add_multi(
                around.solved^,
                ~key=root,
                ~data={
                  depends_on: Lazy.force(depends_on),
                  known,
                  inside: solved,
                },
              );
          };
        },
      );
      result;
    | [_, ..._] => go(walks + 1, next(t))
    };
  };
  go(1, known);
};

/* The outermost `poly`s of [ty], each instantiated by [args_of], which is given
   its binders and the number of those before. */
let instantiate_polys =
    (ctx: Ctx.t, ty: Typ.t, ~args_of: (int, list(TPat.t)) => list(Typ.t))
    : (list(list(Typ.t)), Typ.t) => {
  let rec go = (i, groups, ty) =>
    switch (Typ.weak_head_normalize(ctx, ty).term) {
    /* It has no variables to find an argument for. */
    | Poly(tp, _) when TPat.binds_any_number(tp) => (List.rev(groups), ty)
    | Poly(tp, body) =>
      let binders = TPat.binders_of(tp);
      let args = args_of(i, binders);
      go(
        i + List.length(binders),
        [args, ...groups],
        Typ.subst_many(args, binders, body),
      );
    /* Only a `poly` takes type arguments. */
    | _ => (List.rev(groups), ty)
    };
  go(0, [], ty);
};

let at = (ctx, ty, groups) => {
  let args = List.concat(groups);
  snd(
    instantiate_polys(ctx, ty, ~args_of=(i, binders) =>
      List.mapi(binders, ~f=(j, _) =>
        List.nth(args, i + j)
        |> Option.value(~default=Unknown(Internal) |> Typ.temp)
      )
    ),
  );
};

let is_poly = (ctx, ty) =>
  switch (Typ.weak_head_normalize(ctx, ty).term) {
  | Poly(_) => true
  /* Only a `poly` takes type arguments. */
  | _ => false
  };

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
  if (!is_poly(ctx, syn) || is_poly(ctx, ana)) {
    None;
  } else {
    let site = Exp.rep_id(e);
    let unknowns = ref([]);
    let (groups, ty) =
      instantiate_polys(ctx, syn, ~args_of=(i, binders) =>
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
            | _ => ()
            };
          };
        },
      )
    | _ => ()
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
    | _ => met
    };
  | _ => met
  };
};

let meet_all = (t, ctx, m, ~empty, sites, tys) => {
  let met = meet_named(~sites, ~empty, ctx, tys);
  relate(t, ctx, tys);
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
